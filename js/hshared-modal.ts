declare var htmx: any;

import { i18n } from './i18n.js';
import { makeModal, appendModal, esc } from './widget.js';

export function showShareModal(path: string): void {
  const t = i18n();
  const displayName = decodeURIComponent(path).split('/').filter(Boolean).pop() ?? path;
  const modal = makeModal('share-modal');
  const content = modal.querySelector('.modal-content')!;
  content.innerHTML = `
    <div class="modal-title-bar">
      <span>${esc(t.share)}</span>
      <div class="modal-title-bar-control">
        <span class="btn-modal-close" onclick="this.closest('.modal').remove()"><i class="bx bx-x"></i></span>
      </div>
    </div>
    <form id="share-form"
          hx-post="/share"
          hx-target="#index"
          hx-swap="beforeend"
          hx-on::after-request="this.closest('.modal').remove()">
      <input type="hidden" name="file" value="${esc(path)}">
      <div class="share-modal-body">
        <div class="share-modal-filename"><i class="bx bxs-file" style="margin-right:6px"></i>${esc(displayName)}</div>
        <div class="share-modal-section">
          <div class="share-modal-section-label">Link type</div>
          <div class="share-link-type-group">
            <label class="share-radio-label">
              <input type="radio" name="linkType" value="indefinite" checked> ${esc(t.share_link_indefinite)}
            </label>
            <label class="share-radio-label">
              <input type="radio" name="linkType" value="singleuse"> ${esc(t.share_link_singleuse)}
            </label>
            <label class="share-radio-label">
              <input type="radio" name="linkType" value="expiry"> ${esc(t.share_link_expiry)}
              <input class="share-expiry-input" type="number" name="expiryHours"
                     min="1" max="8760" value="24" placeholder="hours">
              <span style="font-size:0.85rem">h</span>
            </label>
          </div>
        </div>
        <div class="share-modal-section">
          <div class="share-modal-section-label">Passcode</div>
          <input class="form-control" type="password" name="passcode" placeholder="${esc(t.share_passcode)}">
        </div>
        <label class="share-radio-label">
          <input type="checkbox" name="readonly" value="true"> ${esc(t.modal_readonly)}
        </label>
        <div class="share-modal-footer">
          <button class="btn btn-accent" type="submit">${esc(t.share_create)}</button>
        </div>
      </div>
    </form>`;
  appendModal(modal);
  htmx.process(modal);
}

export function showNewFileModal(): void {
  const t = i18n();
  const modal = makeModal('new-file-modal');
  const content = modal.querySelector('.modal-content')!;
  content.innerHTML = `
    <div class="modal-title-bar">
      <span class="bold">${esc(t.modal_file)}</span>
      <div class="btn-modal-close" data-close-modal="true"><i class="bx bx-x"></i></div>
    </div>
    <form class="simple-modal-form" hx-post="/files/new" hx-swap="none"
          hx-on::after-request="this.closest('.modal').dispatchEvent(new Event('Close'))">
      <input class="form-control" type="text" name="new-file" placeholder="${esc(t.placeholder_newfile)}">
      <button class="btn btn-accent" type="submit">${esc(t.modal_create)}</button>
    </form>`;
  appendModal(modal);
  htmx.process(modal);
  (modal.querySelector('input') as HTMLInputElement | null)?.focus();
}

export function showNewFolderModal(): void {
  const t = i18n();
  const modal = makeModal('new-folder-modal');
  const content = modal.querySelector('.modal-content')!;
  content.innerHTML = `
    <div class="modal-title-bar">
      <span class="bold">${esc(t.modal_folder)}</span>
      <div class="btn-modal-close" data-close-modal="true"><i class="bx bx-x"></i></div>
    </div>
    <form class="simple-modal-form" hx-post="/folders/new" hx-swap="none"
          hx-on::after-request="this.closest('.modal').dispatchEvent(new Event('Close'))">
      <input class="form-control" type="text" name="new-folder" placeholder="${esc(t.placeholder_newfoler)}">
      <button class="btn btn-accent" type="submit">${esc(t.modal_create)}</button>
    </form>`;
  appendModal(modal);
  htmx.process(modal);
  (modal.querySelector('input') as HTMLInputElement | null)?.focus();
}
