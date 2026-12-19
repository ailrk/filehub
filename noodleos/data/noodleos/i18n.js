export const defaultI18n = {
    delete: 'Delete', rename: 'Rename', copy: 'Copy', cut: 'Cut', download: 'Download',
    details: 'Details', edit: 'Edit', view: 'View', play: 'Play', open: 'Open',
    cancel: 'Cancel', selected: 'selected',
    confirmDelete1: 'Delete {}?', confirmDeleteLocal: 'Delete {} items?',
    readOnly: false,
    noLogin: false,
    admin: false,
    locale: 'en',
    confirm_logout: 'Log out?',
    workspaceDoc: '',
    room: null,
    modal_file: 'New File',
    modal_folder: 'New Folder',
    modal_create: 'Create',
    modal_confirm: 'Rename',
    modal_readonly: 'Read-only',
    editor_save: 'Save',
    editor_saved: 'Saved',
    editor_unsaved: 'Unsaved changes',
    editor_not_text: "This file isn't text, so it can't be edited here.",
    modal_detail: 'Details',
    detail_filename: 'Filename',
    detail_modified: 'Modified',
    detail_accessed: 'Accessed',
    detail_size: 'Size',
    detail_content_type: 'Type',
    placeholder_newfile: 'filename',
    placeholder_newfoler: 'folder name',
    control_panel_dark: 'Dark',
    control_panel_light: 'Light',
    toggle_sidebar: 'Toggle sidebar',
    new_file: 'New File',
    new_folder: 'New Folder',
    upload: 'Upload',
    paste: 'Paste',
    share: 'Share',
    share_link_indefinite: 'Indefinite',
    share_link_singleuse: 'Single use',
    share_link_expiry: 'Expires after',
    share_passcode: 'Passcode (optional)',
    share_create: 'Create link',
    session_expired_title: 'Session expired',
    session_expired_body: 'You have been logged out. Log in again to continue; your workspace is kept.',
    session_expired_login: 'Log in',
};
export function i18n() {
    return { ...defaultI18n, ...(window.noodleosI18n ?? {}) };
}
/**
 * A piece of the interface's text, in the person's language. The text is
 * written in English where it's used, and looked up by what it says (the
 * server sends the page its language's translations: data/messages); a
 * language that doesn't have it shows the English. What's in braces is
 * filled in: tr('Delete {name}?', { name }).
 */
export function tr(english, fill) {
    let said = window.noodleosMessages?.[english] ?? english;
    for (const [name, value] of Object.entries(fill ?? {}))
        said = said.split(`{${name}}`).join(String(value));
    return said;
}
