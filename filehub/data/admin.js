// Users and what they may do: Filehub's admin plugin. Built in, and sent
// only to admins (the server refuses its requests from anyone else anyway).
// It talks to /admin/state, PUT /admin/users, DELETE /admin/users/<id>,
// POST /admin/users/<id>/logout and PUT /admin/desktop (Filehub.Server.Admin).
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

  const input = 'padding:5px 8px;border:1px solid var(--border);border-radius:var(--radius-sm);background:var(--background1);color:var(--frontground);font:inherit;min-width:0';
  const RIGHT_HELP = {
    list: 'See what is in the folder',
    read: 'Open and download files',
    write: 'Upload, create, rename, move in (adding files, not replacing them)',
    delete: 'Delete, move out, and with write: save over or replace a file',
    share: 'Make share links',
  };

  function open(ui) {
    const win = ui.window({ title: 'Users', width: 640, height: 480 });
    win.body.style.cssText += 'display:flex;flex-direction:column;height:100%;box-sizing:border-box;font-size:13px;overflow:auto;padding:12px;gap:12px;';
    let state = { users: [], configAdmins: [], people: [], providers: [], targets: [], rights: [] };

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

    // --- One grant: a target, a folder of it, the rights there -------------
    const grantRow = (grant, onChange, onRemove) => {
      // A grant outlives its target (it applies again if the target is added
      // back): shown as what it is, not as a grant on some other target.
      const gone = !state.targets.some(t => t.id === grant.target);
      const target = h('select', { style: input + ';max-width:150px' },
        ...state.targets.map(t => h('option', { value: t.id, selected: t.id === grant.target, title: t.location }, t.name)),
        gone ? h('option', { value: grant.target, selected: true, title: 'This target is no longer in Filehub' }, '(removed target)') : null);
      target.onchange = () => { grant.target = target.value; onChange(); };
      const path = h('input', { style: input + ';flex:1', value: grant.path, placeholder: 'folder (empty: all of it)' });
      path.oninput = () => { grant.path = path.value.replace(/^\/+/, ''); onChange(); };
      const rights = state.rights.map(r => {
        const box = h('input', { type: 'checkbox', checked: grant.rights.includes(r) });
        box.onchange = () => {
          grant.rights = box.checked ? [...new Set([...grant.rights, r])] : grant.rights.filter(x => x !== r);
          onChange();
        };
        return h('label', { style: 'display:flex;gap:3px;align-items:center;white-space:nowrap', title: RIGHT_HELP[r] || r }, box, r);
      });
      return h('div', { style: 'display:flex;gap:8px;align-items:center;flex-wrap:wrap;padding:4px 0' },
        target, path, ...rights,
        h('button', { class: 'btn', title: 'Remove this grant', onclick: onRemove }, '✕'));
    };

    // --- One user -----------------------------------------------------------
    const userCard = (user) => {
      const draft = JSON.parse(JSON.stringify(user));
      const save = h('button', { class: 'btn btn-accent', disabled: true }, 'Save');
      const dirty = () => { save.disabled = false; };
      const grants = h('div');
      const addGrant = h('button', { class: 'btn', disabled: state.targets.length === 0 }, '+ Grant');
      const drawGrants = () => {
        addGrant.style.display = draft.admin ? 'none' : '';
        grants.replaceChildren(
          ...(draft.admin ? [h('div', { style: 'color:var(--muted)' }, 'An admin may do everything, everywhere.')]
            : draft.grants.length === 0 ? [h('div', { style: 'color:var(--muted)' }, 'No access yet: add a grant.')]
            : draft.grants.map((g, n) => grantRow(g, dirty, () => { draft.grants.splice(n, 1); dirty(); drawGrants(); }))));
      };
      drawGrants();
      const admin = h('input', { type: 'checkbox', checked: draft.admin });
      admin.onchange = () => { draft.admin = admin.checked; dirty(); drawGrants(); };
      const password = draft.email ? null
        : h('input', { style: input + ';width:150px', type: 'password', placeholder: 'new password', autocomplete: 'new-password' });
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
        : h('div', { style: 'display:flex;gap:8px;align-items:center;flex-wrap:wrap;color:var(--muted)' },
            h('span', { style: 'flex:1' }, 'Signed in: ' + sessions.map(s =>
              [s.browser, s.address, s.lastSeen].filter(Boolean).join(' · ') + (s.current ? ' (this browser)' : '')).join('; ')),
            h('button', { class: 'btn', onclick: () => {
              if (confirm(`Log ${draft.name} out everywhere?`)) act(() => send('POST', `/admin/users/${draft.id}/logout`));
            } }, 'Log out everywhere'));
      const remove = h('button', { class: 'btn', style: 'color:var(--danger)' }, 'Remove');
      remove.onclick = () => {
        if (confirm(`Remove ${draft.name}? They are logged out everywhere.`)) act(() => send('DELETE', '/admin/users/' + draft.id));
      };
      return h('div', { style: 'border:1px solid var(--border);border-radius:var(--radius);padding:10px;display:flex;flex-direction:column;gap:6px' },
        draft.shadowed ? h('div', { style: 'color:var(--danger)' },
          `The config file now has a login named "${draft.name}". That login is an admin; this user can no longer sign in with their own password. Remove them.`) : null,
        h('div', { style: 'display:flex;gap:10px;align-items:center;flex-wrap:wrap' },
          h('strong', {}, draft.name),
          h('span', { style: 'color:var(--muted)' }, draft.email
            ? `signs in as ${draft.email}` + (draft.provider ? ` through ${draft.provider}` : '')
            : 'password login'),
          h('span', { style: 'flex:1' }),
          h('label', { style: 'display:flex;gap:4px;align-items:center' }, admin, 'admin')),
        grants,
        signedIn,
        h('div', { style: 'display:flex;gap:8px;align-items:center;flex-wrap:wrap' }, addGrant, password, h('span', { style: 'flex:1' }), remove, save));
    };

    // --- A new user ---------------------------------------------------------
    const newUserForm = () => {
      const name = h('input', { style: input + ';flex:1', placeholder: 'name' });
      const kind = h('select', { style: input },
        h('option', { value: 'password' }, 'password'), h('option', { value: 'email' }, 'signs in with (OIDC email)'));
      const secret = h('input', { style: input + ';flex:1', type: 'password', placeholder: 'password', autocomplete: 'new-password' });
      // Which provider an OIDC user signs in through: one of them, so the
      // same email at another provider isn't them. (With one provider, that one.)
      const provider = h('select', { style: input + ';display:none', title: 'The provider they sign in through' },
        ...state.providers.map(p => h('option', { value: p }, p)),
        state.providers.length > 1 ? h('option', { value: '' }, 'any provider') : null);
      kind.onchange = () => {
        secret.type = kind.value === 'password' ? 'password' : 'email';
        secret.placeholder = kind.value === 'password' ? 'password' : 'email@example.com';
        secret.value = '';
        provider.style.display = kind.value === 'email' && state.providers.length > 1 ? '' : 'none';
      };
      const add = h('button', { class: 'btn btn-accent' }, 'Add user');
      add.onclick = () => act(() => send('PUT', '/admin/users', {
        name: name.value,
        [kind.value]: secret.value,
        provider: kind.value === 'email' ? provider.value || undefined : undefined,
        admin: false,
        grants: [],
      }));
      return h('div', { style: 'display:flex;gap:8px;align-items:center;flex-wrap:wrap' }, name, kind, secret, provider, add);
    };

    // --- Shared desktops ------------------------------------------------------
    // Everyone on the same shared desktop has the same windows, Home and
    // workspaces, and sees where the others are. A name puts someone on one
    // (the same name for those who share it); no name is their own desktop.
    const desktops = () => {
      const names = [...new Set(state.people.map(p => p.desktop).filter(Boolean))].sort();
      const row = (person) => {
        const field = h('input', { style: input + ';flex:1', value: person.desktop ?? '', placeholder: 'their own desktop', list: 'filehub-desktop-names' });
        field.onchange = () => act(() => send('PUT', '/admin/desktop', { id: person.id, desktop: field.value.trim() || null }));
        return h('div', { style: 'display:flex;gap:8px;align-items:center' },
          h('span', { style: 'width:140px;overflow:hidden;text-overflow:ellipsis;white-space:nowrap', title: person.name }, person.name), field);
      };
      return h('div', { style: 'border:1px solid var(--border);border-radius:var(--radius);padding:10px;display:flex;flex-direction:column;gap:6px' },
        h('strong', {}, 'Shared desktops'),
        h('div', { style: 'color:var(--muted)' },
          'People on the same shared desktop have the same windows, Home and workspaces, and see where each other is. '
          + 'Give those who share one the same name. What is open on it is open to all of them.'),
        h('datalist', { id: 'filehub-desktop-names' }, ...names.map(n => h('option', { value: n }))),
        ...[...state.people].sort((a, b) => a.name.localeCompare(b.name)).map(row));
    };

    const render = () => {
      win.body.replaceChildren(
        newUserForm(),
        ...(state.users.length === 0
          ? [h('div', { style: 'color:var(--muted)' }, 'No users yet. A new user can do nothing until granted something.')]
          : [...state.users].sort((a, b) => a.name.localeCompare(b.name)).map(userCard)),
        ...(state.people.length > 1 ? [desktops()] : []),
        h('div', { style: 'color:var(--muted);margin-top:auto' },
          state.configAdmins.length
            ? `Admins from the config file: ${state.configAdmins.join(', ')}. They are changed there, not here.`
            : 'Admins are the logins of the config file.'));
    };

    win.show();
    act(() => send('GET', '/admin/state'));
  }

  window.filehub.registerPlugin({
    name: 'Users',
    description: 'For admins: add users, and say what each may do, in which folders.',
    desktop: { label: 'Users', icon: 'bx-shield-quarter', run: open },
  });
})();
