// The Users tool: who's here, and the rooms. Built in, wherever there are logins.
//
// Everyone sees the people, and goes between their own room and the rooms
// they were added to (/people, PUT /room: NoodleOS.Server.People). An admin
// also manages users and what each may do, makes the rooms, says what each
// grants, and adds people to them (/admin/...: NoodleOS.Server.Admin).
// What the page shows an admin is only a convenience: the server refuses
// those requests from anyone else.
(() => {
  // The tool's text, in the person's language where there's a translation.
  const T = window.noodleos.t;
  const h = (tag, attrs = {}, ...kids) => {
    const el = document.createElement(tag);
    for (const [k, v] of Object.entries(attrs)) {
      if (k === 'style') el.style.cssText = v;
      else if (k.startsWith('on')) el.addEventListener(k.slice(2), v);
      else if (v === true) el.setAttribute(k, '');
      else if (v !== false && v != null) el.setAttribute(k, v);
    }
    el.append(...kids.filter(k => k != null));
    return el;
  };

  const icon = name => h('i', { class: 'bx ' + name });
  const RIGHT_HELP = {
    list: T('See what is in the folder'),
    read: T('Open and download files'),
    write: T('Upload, create, rename, move in (adding files, not replacing them)'),
    delete: T('Delete, move out, and with write: save over or replace a file'),
    share: T('Make share links'),
  };

  // A colour of their own, from the name (as on the Profile tab).
  const hueOf = name => [...name].reduce((sum, c) => (sum * 31 + c.charCodeAt(0)) >>> 0, 0) % 360;

  // A checkbox that looks like what it is: a switch, or a pill that's on or off.
  const toggle = (cls, checked, label, title, onChange) => {
    const box = h('input', { type: 'checkbox', checked });
    box.onchange = () => onChange(box.checked);
    return h('label', { class: cls, title }, box, h('span', {}, label));
  };

  // `at`: the tab to open on ('people' or 'rooms').
  function open(ui, at) {
    const win = ui.window({ title: T('Users'), width: 680, height: 560 });
    win.body.classList.add('users-tool');
    // `here`: what everyone sees. `state`: what an admin manages (empty for anyone else).
    let here = { me: '', admin: false, people: [], rooms: [] };
    let state = { users: [], providers: [], authPlugins: [], targets: [], rights: [], rooms: [] };
    let tab = at === 'rooms' ? 'rooms' : 'people';
    // Something typed here isn't saved yet: don't draw over it (see `poll`).
    let editing = false;

    const send = async (method, path, body) => {
      const r = await ui.fetch(path, {
        method,
        headers: body ? { 'Content-Type': 'application/json' } : {},
        body: body ? JSON.stringify(body) : undefined,
      });
      if (!r.ok) throw new Error((await r.text()) || `Request failed (${r.status})`);
      return r.json();
    };
    const load = async () => {
      here = await send('GET', '/people');
      if (here.admin) state = await send('GET', '/admin/state');
    };
    // Do something, then show how things stand now.
    const act = async (fn) => {
      try { await fn(); await load(); editing = false; render(); }
      catch (e) { ui.notify(e.message, 'error'); }
    };
    // Their picture if they uploaded one, else their initial on a colour of their own.
    const avatar = name => {
      const picture = here.people.find(p => p.name === name)?.avatar;
      return h('span', { class: 'users-avatar' + (picture ? ' has-picture' : ''), title: name,
                         style: `--avatar-hue:${hueOf(name)}` + (picture ? `;background-image:url("${picture}")` : '') },
        name.trim().slice(0, 1).toUpperCase());
    };
    const byName = (a, b) => a.name.localeCompare(b.name);
    const personOf = id => here.people.find(p => p.id === id);
    const section = (iconName, title, ...kids) =>
      h('section', { class: 'users-section' }, h('h3', { class: 'settings-section-title' }, icon(iconName), title), ...kids);

    // --- One grant: a target, a folder of it, the rights there -------------
    const grantRow = (grant, onChange, onRemove) => {
      // A grant outlives its target (it applies again if the target is added
      // back): shown as what it is, not as a grant on some other target.
      const gone = !state.targets.some(t => t.id === grant.target);
      const target = h('select', { class: 'form-control users-grant-target' },
        ...state.targets.map(t => h('option', { value: t.id, selected: t.id === grant.target, title: t.location }, t.name)),
        gone ? h('option', { value: grant.target, selected: true, title: T('This storage is no longer in noodleOS') }, T('(removed storage)')) : null);
      target.onchange = () => { grant.target = target.value; onChange(); };
      const path = h('input', { class: 'form-control users-grant-path', value: grant.path, placeholder: T('folder (empty: all of it)') });
      path.oninput = () => { grant.path = path.value.replace(/^\/+/, ''); onChange(); };
      const rights = state.rights.map(r => toggle('users-right', grant.rights.includes(r), r, RIGHT_HELP[r] || r, on => {
        grant.rights = on ? [...new Set([...grant.rights, r])] : grant.rights.filter(x => x !== r);
        onChange();
      }));
      return h('div', { class: 'users-grant' },
        target, path,
        h('div', { class: 'users-rights' }, ...rights),
        h('button', { class: 'btn btn-icon btn-xs', title: T('Remove this access'), 'aria-label': T('Remove this access'), onclick: onRemove }, icon('bx-x')));
    };

    // --- One user -----------------------------------------------------------
    const userCard = (user) => {
      const draft = JSON.parse(JSON.stringify(user));
      // Another admin is root's to change; root stays an admin (the server says the same).
      const mine = user.id === here.me;
      const locked = user.admin && !mine && !state.users.find(u => u.id === here.me)?.root;
      const save = h('button', { class: 'btn btn-accent btn-sm', disabled: true }, T('Save'));
      const dirty = () => { save.disabled = false; editing = true; };
      const grants = h('div', { class: 'users-grants' });
      const addGrant = h('button', { class: 'btn btn-secondary btn-sm', disabled: state.targets.length === 0 }, icon('bx-plus'), T('Add access'));
      const drawGrants = () => {
        addGrant.hidden = draft.admin;
        grants.replaceChildren(
          ...(draft.admin ? [h('p', { class: 'users-note' }, T('An admin may do everything, everywhere.'))]
            : draft.grants.length === 0 ? [h('p', { class: 'users-note' }, T('No access yet.'))]
            : draft.grants.map((g, n) => grantRow(g, dirty, () => { draft.grants.splice(n, 1); dirty(); drawGrants(); }))));
      };
      drawGrants();
      const adminSwitch = () => {
        const t = toggle('users-switch', draft.admin, T('Admin'), locked ? T('Only root changes another admin') : T('An admin may do everything, and manages everyone else'),
          on => { draft.admin = on; dirty(); drawGrants(); });
        t.querySelector('input').disabled = locked;
        return t;
      };
      const admin = user.root ? h('span', { class: 'users-tag', title: T('The first admin: always one, and the only one who changes other admins') }, T('Root'))
        : adminSwitch();
      // Their password is kept here only if noodleOS checks it itself: not for
      // someone who signs in through OIDC, or whose password an auth plugin checks.
      const password = locked || draft.email || draft.provider ? null
        : h('input', { class: 'form-control users-password', type: 'password', placeholder: T('New password'), autocomplete: 'new-password' });
      if (password) password.oninput = dirty;
      save.onclick = () => act(() => send('PUT', '/admin/users',
        { id: draft.id, name: draft.name, admin: draft.admin, grants: draft.grants, password: password?.value || undefined }));
      addGrant.onclick = () => {
        draft.grants.push({ target: state.targets[0].id, path: '', rights: ['list', 'read'] });
        dirty(); drawGrants();
      };
      // Where they're signed in right now, and a way to end that.
      const sessions = draft.sessions ?? [];
      const signedIn = sessions.length === 0 ? null
        : h('div', { class: 'users-sessions' },
            icon('bx-devices'),
            h('span', { class: 'users-sessions-list' }, sessions.map(s =>
              [s.browser, s.address, s.lastSeen].filter(Boolean).join(' · ') + (s.current ? ' (' + T('this browser') + ')' : '')).join('; ')),
            h('button', { class: 'btn btn-sm', onclick: () => {
              if (confirm(T('Log {name} out everywhere?', { name: draft.name }))) act(() => send('POST', `/admin/users/${draft.id}/logout`));
            } }, T('Log out everywhere')));
      const remove = locked || (user.root && mine) ? null : h('button', { class: 'btn btn-sm btn-urgent' }, T('Remove'));
      if (remove) remove.onclick = () => {
        if (confirm(T('Remove {name}? They are logged out everywhere.', { name: draft.name }))) act(() => send('DELETE', '/admin/users/' + draft.id));
      };
      return h('div', { class: 'users-card', 'data-search': [draft.name, draft.email, draft.provider].filter(Boolean).join(' ') },
        h('div', { class: 'users-card-head' },
          avatar(draft.name),
          h('div', { class: 'users-who' },
            h('div', { class: 'users-name', title: draft.name }, draft.name),
            h('div', { class: 'users-login' }, ...(draft.email
              ? [icon('bx-log-in-circle'), draft.email + (draft.provider ? ` · ${draft.provider}` : '')]
              : draft.provider
                ? [icon('bx-id-card'), T('Password, checked by {who}', { who: state.authPlugins.find(p => p.name === draft.provider)?.label ?? T('{name} (not running)', { name: draft.provider }) })]
                : [icon('bx-key'), T('Password login')]))),
          admin),
        grants,
        signedIn,
        h('div', { class: 'users-card-foot' }, addGrant, password, h('span', { class: 'users-spacer' }), remove, locked ? null : save));
    };

    // --- A new user ---------------------------------------------------------
    // How they sign in: a password noodleOS keeps, a password an auth plugin
    // checks (then only their name is needed here), or an email through OIDC.
    const newUserForm = () => {
      const name = h('input', { class: 'form-control', placeholder: T('Name'), 'aria-label': T('Name') });
      const how = h('select', { class: 'form-control', 'aria-label': T('How they sign in') },
        h('option', { value: 'password' }, T('Password')),
        ...state.authPlugins.map(p => h('option', { value: 'plugin:' + p.name }, p.label)),
        state.providers.length > 0 ? h('option', { value: 'email' }, T('Single sign-on (email)')) : null);
      const secret = h('input', { class: 'form-control', type: 'password', placeholder: T('Password'), autocomplete: 'new-password' });
      // Which provider an OIDC user signs in through: one of them, so the
      // same email at another provider isn't them. (With one provider, that one.)
      const provider = h('select', { class: 'form-control', hidden: true, title: T('The provider they sign in through') },
        ...state.providers.map(p => h('option', { value: p }, p)),
        state.providers.length > 1 ? h('option', { value: '' }, 'any provider') : null);
      const plugin = () => how.value.startsWith('plugin:') ? how.value.slice('plugin:'.length) : null;
      how.onchange = () => {
        secret.hidden = plugin() !== null;   // the plugin has their password
        secret.type = how.value === 'email' ? 'email' : 'password';
        secret.placeholder = how.value === 'email' ? 'email@example.com' : T('Password');
        secret.value = '';
        provider.hidden = !(how.value === 'email' && state.providers.length > 1);
      };
      const add = h('button', { class: 'btn btn-accent' }, icon('bx-user-plus'), T('Add'));
      add.onclick = () => act(() => send('PUT', '/admin/users', {
        name: name.value,
        password: how.value === 'password' ? secret.value : undefined,
        email: how.value === 'email' ? secret.value : undefined,
        provider: plugin() ?? (how.value === 'email' ? provider.value || undefined : undefined),
        admin: false,
        grants: [],
      }));
      return h('div', { class: 'users-new' }, name, how, secret, provider, add);
    };

    // --- Someone, as everyone sees them --------------------------------------
    const personRow = (person) =>
      h('div', { class: 'users-person', 'data-search': [person.name, person.room].filter(Boolean).join(' ') },
        avatar(person.name),
        h('span', { class: 'users-name', title: person.name }, person.name + (person.id === here.me ? ' (you)' : '')),
        person.admin ? h('span', { class: 'users-tag' }, person.root ? T('Root') : T('Admin')) : null,
        person.room ? h('span', { class: 'users-tag', title: T('The room their desktop is set to') }, icon('bx-door-open'), person.room) : null,
        h('span', { class: 'users-online' + (person.online ? ' is-online' : ''), title: person.online ? T('Signed in now') : T('Not signed in') }));

    const peopleTab = () => {
      const people = [...here.people].sort(byName);
      if (!here.admin) return [section('bx-group', `People (${people.length})`, ...people.map(personRow))];
      const online = new Set(people.filter(p => p.online).map(p => p.id));
      return [
        section('bx-user-plus', T('Add someone'),
          h('p', { class: 'settings-hint' }, T('A new user can do nothing until given access.')),
          newUserForm()),
        section('bx-group', `People (${state.users.length}, ${online.size} signed in)`,
          ...[...state.users].sort(byName).map(userCard)),
      ];
    };

    // --- Rooms ----------------------------------------------------------------
    // Everyone has a room of their own. Those in a shared room have the same
    // windows, Home and workspaces, see where the others are, and may do what
    // the room grants. Admins make the rooms and add people; whoever was added
    // goes in and out as they like.
    const myRoom = () => personOf(here.me)?.room ?? null;
    const goTo = room => act(() => send('PUT', '/room', { room }));
    const member = (method, name, id) =>
      act(() => send(method, `/admin/rooms/${encodeURIComponent(name)}/members/${id}`));

    // What the room grants, for an admin to change.
    const roomAccess = (name) => {
      const draft = JSON.parse(JSON.stringify(state.rooms.find(r => r.name === name)?.grants ?? []));
      const save = h('button', { class: 'btn btn-accent btn-sm', disabled: true }, T('Save'));
      const dirty = () => { save.disabled = false; editing = true; };
      const grants = h('div', { class: 'users-grants' });
      const draw = () => grants.replaceChildren(...(draft.length === 0
        ? [h('p', { class: 'users-note' }, T('Grants nothing yet: those in it see only what they may see anyway.'))]
        : draft.map((g, n) => grantRow(g, dirty, () => { draft.splice(n, 1); dirty(); draw(); }))));
      draw();
      const add = h('button', { class: 'btn btn-secondary btn-sm', disabled: state.targets.length === 0 }, icon('bx-plus'), T('Add access'));
      add.onclick = () => { draft.push({ target: state.targets[0].id, path: '', rights: ['list', 'read'] }); dirty(); draw(); };
      save.onclick = () => act(() => send('PUT', '/admin/rooms', { name, grants: draft }));
      const remove = h('button', { class: 'btn btn-sm btn-urgent' }, T('Remove room'));
      remove.onclick = () => {
        if (confirm(T('Remove the room "{name}"? What is on its desktop goes with it, and everyone in it is back in their own.', { name })))
          act(() => send('DELETE', '/admin/rooms/' + encodeURIComponent(name)));
      };
      return [grants, h('div', { class: 'users-card-foot' }, add, h('span', { class: 'users-spacer' }), remove, save)];
    };

    // People, as a line of chips under a heading.
    const chips = (title, people, empty, extra, more) => h('div', { class: 'users-room-group' },
      h('div', { class: 'users-room-label' }, title),
      h('div', { class: 'users-members' },
        ...(people.length === 0 ? [h('span', { class: 'users-note' }, empty)]
          : people.map(p => h('span', { class: 'users-member', title: p.name }, avatar(p.name), p.name, extra?.(p)))),
        more));

    // One's own room: nobody else's, and always there to go back to.
    const ownRoomCard = () => {
      const mine = myRoom() === null;
      return h('div', { class: 'users-card users-room' + (mine ? ' is-mine' : ''), 'data-search': 'my room' },
        h('div', { class: 'users-card-head' },
          h('span', { class: 'users-room-icon' }, icon('bx-home-alt')),
          h('div', { class: 'users-who' },
            h('div', { class: 'users-name' }, T('My room')),
            h('div', { class: 'users-login' }, T('Only yours') + (mine ? ' · ' + T('you are here') : ''))),
          mine ? null : h('button', { class: 'btn btn-accent btn-sm', onclick: () => goTo(null) }, T('Go back'))));
    };

    const roomCard = (room) => {
      const name = room.name;
      const people = ids => ids.map(personOf).filter(Boolean).sort(byName);
      // `inside`: who has the room open right now, not who last went there.
      const inside = people(room.inside);
      const added = people(room.members);
      const mine = name === myRoom();
      const takeOut = person => h('button',
        { class: 'btn btn-icon btn-xs', title: `Take ${person.name} out of this room`, 'aria-label': `Take ${person.name} out of this room`,
          onclick: () => member('DELETE', name, person.id) }, icon('bx-x'));
      // Admins go anywhere: there's no adding them.
      const others = here.people.filter(p => !p.admin && !room.members.includes(p.id)).sort(byName);
      const addOne = !here.admin || others.length === 0 ? null
        : h('select', { class: 'form-control users-room-put', 'aria-label': T('Add someone to this room') },
            h('option', { value: '' }, T('Add someone…')),
            ...others.map(p => h('option', { value: p.id }, p.name)));
      if (addOne) addOne.onchange = () => addOne.value && member('PUT', name, addOne.value);
      return h('div', { class: 'users-card users-room' + (mine ? ' is-mine' : ''),
                        'data-search': [name, ...inside.map(p => p.name), ...added.map(p => p.name)].join(' ') },
        h('div', { class: 'users-card-head' },
          h('span', { class: 'users-room-icon' }, icon('bx-door-open')),
          h('div', { class: 'users-who' },
            h('div', { class: 'users-name', title: name }, name),
            h('div', { class: 'users-login' }, `${inside.length} in it now` + (mine ? ' · you are here' : ''))),
          mine ? null : h('button', { class: 'btn btn-accent btn-sm', onclick: () => goTo(name) }, T('Enter'))),
        chips(T('In the room now'), inside, T('Nobody.')),
        chips(T('Added: may come and go'), added, T('Nobody yet.'), here.admin ? takeOut : null, addOne),
        ...(here.admin ? roomAccess(name) : []));
    };

    const newRoomForm = () => {
      const name = h('input', { class: 'form-control', placeholder: T('Name of a new room'), 'aria-label': T('Name of a new room'), maxlength: 64 });
      const make = h('button', { class: 'btn btn-accent' }, icon('bx-plus'), T('Make a room'));
      make.onclick = () => name.value.trim() && act(() => send('PUT', '/admin/rooms', { name: name.value.trim(), grants: [] }));
      name.onkeydown = e => { if (e.key === 'Enter') make.click(); };
      return h('div', { class: 'users-new' }, name, make);
    };

    const roomsTab = () => {
      const rooms = [...here.rooms].sort((a, b) => (b.name === myRoom()) - (a.name === myRoom()) || a.name.localeCompare(b.name));
      return [
        section('bx-door-open', T('Rooms'),
          h('p', { class: 'settings-hint' },
            T('Your own room is yours alone. People in a shared room have the same windows, Home and workspaces, see where each other is, and may see and do what the room allows.')
            + ' ' + (here.admin ? T('You make the rooms, say what each grants, and add people to them.')
                                : T('An admin adds you to a room: then you go in and out as you like.'))),
          here.admin ? newRoomForm() : null,
          ownRoomCard(),
          ...rooms.map(roomCard)),
      ];
    };

    // --- The window: tabs, a search, and the tab's content ----------------------
    const search = h('input', { class: 'form-control users-search', type: 'search', placeholder: T('Search'), 'aria-label': T('Search') });
    const tabs = h('div', { class: 'users-tabs', role: 'tablist' });
    const content = h('div', { class: 'users-content' });
    const none = h('p', { class: 'users-note', hidden: true }, T('Nothing matches.'));
    win.body.append(h('div', { class: 'users-bar' }, tabs, search), content);
    content.addEventListener('input', () => { editing = true; });

    // Hide what the search doesn't match (the cards stay, with what was typed in them).
    const filter = () => {
      const words = search.value.toLowerCase().split(/\s+/).filter(Boolean);
      const items = [...content.querySelectorAll('[data-search]')];
      for (const el of items) el.hidden = !words.every(w => el.dataset.search.toLowerCase().includes(w));
      none.hidden = words.length === 0 || items.some(el => !el.hidden);
    };
    search.oninput = filter;

    const render = () => {
      const tabBtn = (id, iconName, label) => h('button',
        { class: 'users-tab' + (tab === id ? ' is-active' : ''), role: 'tab', 'aria-selected': String(tab === id),
          onclick: () => { tab = id; render(); } },
        icon(iconName), label);
      tabs.replaceChildren(tabBtn('people', 'bx-group', T('People')), tabBtn('rooms', 'bx-door-open', T('Rooms')));
      content.replaceChildren(...(tab === 'people' ? peopleTab() : roomsTab()), none);
      filter();
    };

    // Things change under you (someone comes in, someone leaves): look again now
    // and then, unless that would draw over something being typed.
    const poll = setInterval(async () => {
      if (editing || content.contains(document.activeElement)) return;
      try { await load(); render(); } catch { /* next time */ }
    }, 5000);
    const closed = win.onClose;
    win.onClose = () => { clearInterval(poll); closed?.(); };
    win.onLaunch = at => { if (at === 'rooms' || at === 'people') { tab = at; render(); } };

    win.show();
    act(() => {});
  }

  window.noodleos.registerPlugin({
    name: 'Users',
    description: T('Who is here, and rooms to share a desktop in. For admins: add users, and say what each may do.'),
    desktop: { label: T('Users'), icon: 'bx-group', run: open },
  });
})();
