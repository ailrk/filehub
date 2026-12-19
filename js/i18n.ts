export interface I18n {
  delete: string;
  rename: string;
  copy: string;
  cut: string;
  download: string;
  details: string;
  edit: string;
  view: string;
  play: string;
  open: string;
  cancel: string;
  selected: string;
  confirmDelete1: string;
  confirmDeleteLocal: string;
  readOnly: boolean;
  /** No login configured: nobody to log out. */
  noLogin: boolean;
  /** This person is an admin: they have the tabs of Settings only an admin has. */
  admin: boolean;
  /** The language the page is in ("en", "zh_cn", …). */
  locale: string;
  confirm_logout: string;
  /** Which workspace document this page is on (see workspace/browser.ts); '' without a login. */
  workspaceDoc: string;
  /** The shared room this page is in; null in one's own. */
  room: string | null;
  modal_file: string;
  modal_folder: string;
  modal_create: string;
  modal_confirm: string;
  modal_readonly: string;
  editor_save: string;
  editor_saved: string;
  editor_unsaved: string;
  editor_not_text: string;
  modal_detail: string;
  detail_filename: string;
  detail_modified: string;
  detail_accessed: string;
  detail_size: string;
  detail_content_type: string;
  placeholder_newfile: string;
  placeholder_newfoler: string;
  control_panel_dark: string;
  control_panel_light: string;
  toggle_sidebar: string;
  new_file: string;
  new_folder: string;
  upload: string;
  paste: string;
  share: string;
  share_link_indefinite: string;
  share_link_singleuse: string;
  share_link_expiry: string;
  share_passcode: string;
  share_create: string;
  session_expired_title: string;
  session_expired_body: string;
  session_expired_login: string;
}

declare global {
  interface Window { noodleosI18n?: Partial<I18n>; noodleosMessages?: Record<string, string>; }
}

export const defaultI18n: I18n = {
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

export function i18n(): I18n {
  return { ...defaultI18n, ...(window.noodleosI18n ?? {}) } as I18n;
}

/**
 * A piece of the interface's text, in the person's language. The text is
 * written in English where it's used, and looked up by what it says (the
 * server sends the page its language's translations: data/messages); a
 * language that doesn't have it shows the English. What's in braces is
 * filled in: tr('Delete {name}?', { name }).
 */
export function tr(english: string, fill?: Record<string, string | number>): string {
  let said = window.noodleosMessages?.[english] ?? english;
  for (const [name, value] of Object.entries(fill ?? {})) said = said.split(`{${name}}`).join(String(value));
  return said;
}
