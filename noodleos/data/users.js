// The Users tool: who's here, and the rooms. Built in, wherever there are logins.
//
// Everyone sees the people and the rooms, and can ask to join a room or leave
// theirs (/people, PUT /room: NoodleOS.Server.People). An admin also manages
// users and what each may do, makes the rooms, says what each grants, and
// lets people in (/admin/...: NoodleOS.Server.Admin).
// What the page shows an admin is only a convenience: the server refuses
// those requests from anyone else.
(() => {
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
    list: 'See what is in the folder',
    read: 'Open and download files',
    write: 'Upload, create, rename, move in (adding files, not replacing them)',
    delete: 'Delete, move out, and with write: save over or replace a file',
    share: 'Make share links',
  };

  // A colour of their own, from the name (as on the Profile tab).
  const hueOf = name => [...name].reduce((sum, c) => (sum * 31 + c.charCodeAt(0)) >>> 0, 0) % 360;

  // A checkbox that looks like what it is: a switch, or a pill that's on or off.
  const toggle = (cls, checked, label, title, onChange) => {
    const box = h('input', { type: 'checkbox', checked });
    box.onchange = () => onChange(box.checked);
    return h('label', { class: cls, title }, box, h('span', {}, label));
  };

  function open(ui) {
    const win = ui.window({ title: 'Users', width: 680, height: 560 });
    win.body.classList.add('users-tool');
    // `here`: what everyone sees. `state`: what an admin manages (empty for anyone else).
    let here = { me: '', admin: false, people: [], rooms: [], requests: [] };
    let state = { users: [], providers: [], authPlugins: [], targets: [], rights: [], rooms: [] };
    let tab = 'people';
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
        gone ? h('option', { value: grant.target, selected: true, title: 'This target is no longer in noodleOS' }, '(removed target)') : null);
      target.onchange = () => { grant.target = target.value; onChange(); };
      const path = h('input', { class: 'form-control users-grant-path', value: grant.path, placeholder: 'folder (empty: all of it)' });
      path.oninput = () => { grant.path = path.value.replace(/^\/+/, ''); onChange(); };
      const rights = state.rights.map(r => toggle('users-right', grant.rights.includes(r), r, RIGHT_HELP[r] || r, on => {
        grant.rights = on ? [...new Set([...grant.rights, r])] : grant.rights.filter(x => x !== r);
        onChange();
      }));
      return h('div', { class: 'users-grant' },
        target, path,
        h('div', { class: 'users-rights' }, ...rights),
        h('button', { class: 'btn btn-icon btn-xs', title: 'Remove this access', 'aria-label': 'Remove this access', onclick: onRemove }, icon('bx-x')));
    };

    // --- One user -----------------------------------------------------------
    const userCard = (user) => {
      const draft = JSON.parse(JSON.stringify(user));
      const save = h('button', { class: 'btn btn-accent btn-sm', disabled: true }, 'Save');
      const dirty = () => { save.disabled = false; editing = true; };
      const grants = h('div', { class: 'users-grants' });
      const addGrant = h('button', { class: 'btn btn-secondary btn-sm', disabled: state.targets.length === 0 }, icon('bx-plus'), 'Add access');
      const drawGrants = () => {
        addGrant.hidden = draft.admin;
        grants.replaceChildren(
          ...(draft.admin ? [h('p', { class: 'users-note' }, 'An admin may do everything, everywhere.')]
            : draft.grants.length === 0 ? [h('p', { class: 'users-note' }, 'No access yet.')]
            : draft.grants.map((g, n) => grantRow(g, dirty, () => { draft.grants.splice(n, 1); dirty(); drawGrants(); }))));
      };
      drawGrants();
      const admin = toggle('users-switch', draft.admin, 'Admin', 'An admin may do everything, and manages everyone else',
        on => { draft.admin = on; dirty(); drawGrants(); });
      // Their password is kept here only if noodleOS checks it itself: not for
      // someone who signs in through OIDC, or whose password an auth plugin checks.
      const password = draft.email || draft.provider ? null
        : h('input', { class: 'form-control users-password', type: 'password', placeholder: 'New password', autocomplete: 'new-password' });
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
              [s.browser, s.address, s.lastSeen].filter(Boolean).join(' · ') + (s.current ? ' (this browser)' : '')).join('; ')),
            h('button', { class: 'btn btn-sm', onclick: () => {
              if (confirm(`Log ${draft.name} out everywhere?`)) act(() => send('POST', `/admin/users/${draft.id}/logout`));
            } }, 'Log out everywhere'));
      const remove = h('button', { class: 'btn btn-sm btn-urgent' }, 'Remove');
      remove.onclick = () => {
        if (confirm(`Remove ${draft.name}? They are logged out everywhere.`)) act(() => send('DELETE', '/admin/users/' + draft.id));
      };
      return h('div', { class: 'users-card', 'data-search': [draft.name, draft.email, draft.provider].filter(Boolean).join(' ') },
        h('div', { class: 'users-card-head' },
          avatar(draft.name),
          h('div', { class: 'users-who' },
            h('div', { class: 'users-name', title: draft.name }, draft.name),
            h('div', { class: 'users-login' }, ...(draft.email
              ? [icon('bx-log-in-circle'), draft.email + (draft.provider ? ` · ${draft.provider}` : '')]
              : draft.provider
                ? [icon('bx-id-card'), 'Password, checked by ' + (state.authPlugins.find(p => p.name === draft.provider)?.label ?? `${draft.provider} (not running)`)]
                : [icon('bx-key'), 'Password login']))),
          admin),
        grants,
        signedIn,
        h('div', { class: 'users-card-foot' }, addGrant, password, h('span', { class: 'users-spacer' }), remove, save));
    };

    // --- A new user ---------------------------------------------------------
    // How they sign in: a password noodleOS keeps, a password an auth plugin
    // checks (then only their name is needed here), or an email through OIDC.
    const newUserForm = () => {
      const name = h('input', { class: 'form-control', placeholder: 'Name', 'aria-label': 'Name' });
      const how = h('select', { class: 'form-control', 'aria-label': 'How they sign in' },
        h('option', { value: 'password' }, 'Password'),
        ...state.authPlugins.map(p => h('option', { value: 'plugin:' + p.name }, p.label)),
        state.providers.length > 0 ? h('option', { value: 'email' }, 'Single sign-on (email)') : null);
      const secret = h('input', { class: 'form-control', type: 'password', placeholder: 'Password', autocomplete: 'new-password' });
      // Which provider an OIDC user signs in through: one of them, so the
      // same email at another provider isn't them. (With one provider, that one.)
      const provider = h('select', { class: 'form-control', hidden: true, title: 'The provider they sign in through' },
        ...state.providers.map(p => h('option', { value: p }, p)),
        state.providers.length > 1 ? h('option', { value: '' }, 'any provider') : null);
      const plugin = () => how.value.startsWith('plugin:') ? how.value.slice('plugin:'.length) : null;
      how.onchange = () => {
        secret.hidden = plugin() !== null;   // the plugin has their password
        secret.type = how.value === 'email' ? 'email' : 'password';
        secret.placeholder = how.value === 'email' ? 'email@example.com' : 'Password';
        secret.value = '';
        provider.hidden = !(how.value === 'email' && state.providers.length > 1);
      };
      const add = h('button', { class: 'btn btn-accent' }, icon('bx-user-plus'), 'Add');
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
        person.admin ? h('span', { class: 'users-tag' }, 'Admin') : null,
        person.room ? h('span', { class: 'users-tag', title: 'The room they are in' }, icon('bx-door-open'), person.room) : null,
        h('span', { class: 'users-online' + (person.online ? ' is-online' : ''), title: person.online ? 'Signed in now' : 'Not signed in' }));

    const peopleTab = () => {
      const people = [...here.people].sort(byName);
      if (!here.admin) return [section('bx-group', `People (${people.length})`, ...people.map(personRow))];
      const online = new Set(people.filter(p => p.online).map(p => p.id));
      return [
        section('bx-user-plus', 'Add someone',
          h('p', { class: 'settings-hint' }, 'A new user can do nothing until given access.'),
          newUserForm()),
        section('bx-group', `People (${state.users.length}, ${online.size} signed in)`,
          ...[...state.users].sort(byName).map(userCard)),
      ];
    };

    // --- Rooms ----------------------------------------------------------------
    // Everyone in a room has the same windows, Home and workspaces, sees where
    // the others are, and may do what the room grants. Admins make the rooms
    // and let people in; anyone else asks.
    const myRoom = () => personOf(here.me)?.room ?? null;
    const goTo = room => act(() => send('PUT', '/room', { room }));
    const put = (id, room) => act(() => send('PUT', '/admin/room', { id, room }));

    // What the room grants, for an admin to change.
    const roomAccess = (name) => {
      const draft = JSON.parse(JSON.stringify(state.rooms.find(r => r.name === name)?.grants ?? []));
      const save = h('button', { class: 'btn btn-accent btn-sm', disabled: true }, 'Save');
      const dirty = () => { save.disabled = false; editing = true; };
      const grants = h('div', { class: 'users-grants' });
      const draw = () => grants.replaceChildren(...(draft.length === 0
        ? [h('p', { class: 'users-note' }, 'Grants nothing yet: those in it see only what they may see anyway.')]
        : draft.map((g, n) => grantRow(g, dirty, () => { draft.splice(n, 1); dirty(); draw(); }))));
      draw();
      const add = h('button', { class: 'btn btn-secondary btn-sm', disabled: state.targets.length === 0 }, icon('bx-plus'), 'Add access');
      add.onclick = () => { draft.push({ target: state.targets[0].id, path: '', rights: ['list', 'read'] }); dirty(); draw(); };
      save.onclick = () => act(() => send('PUT', '/admin/rooms', { name, grants: draft }));
      const remove = h('button', { class: 'btn btn-sm btn-urgent' }, 'Remove room');
      remove.onclick = () => {
        if (confirm(`Remove the room "${name}"? What is on its desktop goes with it, and everyone in it is back on their own.`))
          act(() => send('DELETE', '/admin/rooms/' + encodeURIComponent(name)));
      };
      return [grants, h('div', { class: 'users-card-foot' }, add, h('span', { class: 'users-spacer' }), remove, save)];
    };

    const roomCard = (name) => {
      const members = here.people.filter(p => p.room === name).sort(byName);
      const mine = name === myRoom();
      const asking = here.requests.filter(r => r.room === name);
      const member = (person) => h('span', { class: 'users-member', title: person.name },
        avatar(person.name), person.name,
        here.admin && person.id !== here.me
          ? h('button', { class: 'btn btn-icon btn-xs', title: `Take ${person.name} out of this room`, 'aria-label': `Take ${person.name} out of this room`,
              onclick: () => put(person.id, null) }, icon('bx-x'))
          : null);
      const outside = here.people.filter(p => p.room !== name).sort(byName);
      const putIn = !here.admin || outside.length === 0 ? null
        : h('select', { class: 'form-control users-room-put', 'aria-label': 'Put someone in this room' },
            h('option', { value: '' }, 'Put someone in…'),
            ...outside.map(p => h('option', { value: p.id }, p.name)));
      if (putIn) putIn.onchange = () => putIn.value && put(putIn.value, name);
      return h('div', { class: 'users-card users-room' + (mine ? ' is-mine' : ''), 'data-search': [name, ...members.map(m => m.name)].join(' ') },
        h('div', { class: 'users-card-head' },
          h('span', { class: 'users-room-icon' }, icon('bx-door-open')),
          h('div', { class: 'users-who' },
            h('div', { class: 'users-name', title: name }, name),
            h('div', { class: 'users-login' }, `${members.length} ${members.length === 1 ? 'person' : 'people'}` + (mine ? ' · you are here' : ''))),
          mine ? h('button', { class: 'btn btn-sm', onclick: () => goTo(null) }, 'Leave')
            : here.admin ? h('button', { class: 'btn btn-accent btn-sm', onclick: () => goTo(name) }, 'Enter')
            : asking.some(r => r.id === here.me)
              ? h('button', { class: 'btn btn-sm', title: 'Waiting for an admin to let you in', onclick: () => goTo(myRoom()) }, 'Asked · cancel')
              : h('button', { class: 'btn btn-accent btn-sm', onclick: () => goTo(name) }, 'Ask to join')),
        h('div', { class: 'users-members' }, ...members.map(member), putIn),
        // An admin answers who's asking.
        ...(here.admin ? asking.filter(r => personOf(r.id)).map(r =>
          h('div', { class: 'users-request' },
            avatar(personOf(r.id).name),
            h('span', { class: 'users-request-text' }, `${personOf(r.id).name} asks to join`),
            h('button', { class: 'btn btn-sm', onclick: () => act(() => send('DELETE', '/admin/room/requests/' + r.id)) }, 'Turn away'),
            h('button', { class: 'btn btn-accent btn-sm', onclick: () => put(r.id, name) }, 'Let in'))) : []),
        ...(here.admin ? roomAccess(name) : []));
    };

    const newRoomForm = () => {
      const name = h('input', { class: 'form-control', placeholder: 'Name of a new room', 'aria-label': 'Name of a new room', maxlength: 64 });
      const make = h('button', { class: 'btn btn-accent' }, icon('bx-plus'), 'Make a room');
      make.onclick = () => name.value.trim() && act(() => send('PUT', '/admin/rooms', { name: name.value.trim(), grants: [] }));
      name.onkeydown = e => { if (e.key === 'Enter') make.click(); };
      return h('div', { class: 'users-new' }, name, make);
    };

    const roomsTab = () => {
      const names = [...here.rooms].sort((a, b) => (b === myRoom()) - (a === myRoom()) || a.localeCompare(b));
      return [
        section('bx-door-open', `Rooms (${names.length})`,
          h('p', { class: 'settings-hint' },
            'People in a room have the same windows, Home and workspaces, and see where each other is. '
            + 'A room also grants access: whoever is in it may see and do what the room allows. '
            + (here.admin ? 'You make the rooms, say what each grants, and let people in.' : 'Ask to join one, and an admin lets you in.')),
          here.admin ? newRoomForm() : null,
          ...(names.length === 0 ? [h('p', { class: 'users-note' }, 'No rooms yet.')] : names.map(roomCard))),
      ];
    };

    // --- The window: tabs, a search, and the tab's content ----------------------
    const search = h('input', { class: 'form-control users-search', type: 'search', placeholder: 'Search', 'aria-label': 'Search' });
    const tabs = h('div', { class: 'users-tabs', role: 'tablist' });
    const content = h('div', { class: 'users-content' });
    const none = h('p', { class: 'users-note', hidden: true }, 'Nothing matches.');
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
      const asking = here.admin ? here.requests.length : 0;
      const tabBtn = (id, iconName, label, count) => h('button',
        { class: 'users-tab' + (tab === id ? ' is-active' : ''), role: 'tab', 'aria-selected': String(tab === id),
          onclick: () => { tab = id; render(); } },
        icon(iconName), label, count ? h('span', { class: 'users-count', title: `${count} asking to join` }, String(count)) : null);
      tabs.replaceChildren(tabBtn('people', 'bx-group', 'People'), tabBtn('rooms', 'bx-door-open', 'Rooms', asking));
      content.replaceChildren(...(tab === 'people' ? peopleTab() : roomsTab()), none);
      filter();
    };

    // Things change under you (someone asks, someone leaves): look again now
    // and then, unless that would draw over something being typed.
    const poll = setInterval(async () => {
      if (editing || content.contains(document.activeElement)) return;
      try { await load(); render(); } catch { /* next time */ }
    }, 5000);
    const closed = win.onClose;
    win.onClose = () => { clearInterval(poll); closed?.(); };

    win.show();
    act(() => {});
  }

  window.noodleos.registerPlugin({
    name: 'Users',
    description: 'Who is here, and rooms to share a desktop in. For admins: add users, and say what each may do.',
    desktop: { label: 'Users', icon: 'bx-group', run: open },
  });
})();
