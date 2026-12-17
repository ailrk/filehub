// Users and what they may do: noodleOS's admin plugin. Built in, and sent
// only to admins (the server refuses its requests from anyone else anyway).
// It talks to /admin/state, PUT /admin/users, DELETE /admin/users/<id>,
// POST /admin/users/<id>/logout and PUT /admin/desktop (NoodleOS.Server.Admin).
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
    let state = { users: [], people: [], providers: [], authPlugins: [], targets: [], rights: [] };

    const send = async (method, path, body) => {
      const r = await ui.fetch(path, {
        method,
        headers: body ? { 'Content-Type': 'application/json' } : {},
        body: body ? JSON.stringify(body) : undefined,
      });
      if (!r.ok) throw new Error((await r.text()) || `Request failed (${r.status})`);
      return r.json();
    };
    const act = async (fn) => {
      try { state = await fn(); render(); }
      catch (e) { ui.notify(e.message, 'error'); }
    };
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
      const dirty = () => { save.disabled = false; };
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
      return h('div', { class: 'users-card' },
        h('div', { class: 'users-card-head' },
          h('span', { class: 'users-avatar', style: `--avatar-hue:${hueOf(draft.name)}` }, draft.name.trim().slice(0, 1).toUpperCase()),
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

    // --- Shared desktops ------------------------------------------------------
    // Everyone on the same shared desktop has the same windows, Home and
    // workspaces, and sees where the others are. A name puts someone on one
    // (the same name for those who share it); no name is their own desktop.
    const desktops = () => {
      const names = [...new Set(state.people.map(p => p.desktop).filter(Boolean))].sort();
      const row = (person) => {
        const field = h('input', { class: 'form-control', value: person.desktop ?? '', placeholder: 'Their own desktop', list: 'noodleos-desktop-names' });
        field.onchange = () => act(() => send('PUT', '/admin/desktop', { id: person.id, desktop: field.value.trim() || null }));
        return h('label', { class: 'users-desktop' }, h('span', { title: person.name }, person.name), field);
      };
      return section('bx-desktop', 'Shared desktops',
        h('p', { class: 'settings-hint' },
          'People on the same shared desktop have the same windows, Home and workspaces, and see where each other is. '
          + 'Give those who share one the same name. What is open on it is open to all of them.'),
        h('datalist', { id: 'noodleos-desktop-names' }, ...names.map(n => h('option', { value: n }))),
        ...[...state.people].sort((a, b) => a.name.localeCompare(b.name)).map(row));
    };

    const render = () => {
      win.body.replaceChildren(
        section('bx-group', `People (${state.users.length})`,
          ...[...state.users].sort((a, b) => a.name.localeCompare(b.name)).map(userCard)),
        section('bx-user-plus', 'Add someone',
          h('p', { class: 'settings-hint' }, 'A new user can do nothing until given access.'),
          newUserForm()),
        ...(state.people.length > 1 ? [desktops()] : []));
    };

    win.show();
    act(() => send('GET', '/admin/state'));
  }

  window.noodleos.registerPlugin({
    name: 'Users',
    description: 'For admins: add users, and say what each may do, in which folders.',
    desktop: { label: 'Users', icon: 'bx-shield-quarter', run: open },
  });
})();
