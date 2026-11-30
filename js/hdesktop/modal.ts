import { i18n } from '../i18n.js';
import { makeModal, appendModal, esc, formatDate, toReadableSize } from '../widget.js';

export function showFileDetailModal(
  name: string, mtime: string, atime: string, size: string, mime: string,
): void {
  const t = i18n();
  const modal = makeModal('file-detail-modal');
  const content = modal.querySelector('.modal-content')!;
  const readableSize = toReadableSize(parseInt(size, 10) || 0);
  content.innerHTML = `
    <div class="modal-title-bar">
      <span class="bold">${esc(t.modal_detail)}</span>
      <div class="btn-modal-close" data-close-modal="true"><i class="bx bx-x"></i></div>
    </div>
    <div class="file-detail-body">
      <div class="file-detail-row">
        <span class="file-detail-label">${esc(t.detail_filename)}</span>
        <span class="file-detail-value">${esc(name)}</span>
      </div>
      <div class="file-detail-row">
        <span class="file-detail-label">${esc(t.detail_content_type)}</span>
        <span class="file-detail-value">${esc(mime)}</span>
      </div>
      <div class="file-detail-row">
        <span class="file-detail-label">${esc(t.detail_size)}</span>
        <span class="file-detail-value">${esc(readableSize)}</span>
      </div>
      <div class="file-detail-row">
        <span class="file-detail-label">${esc(t.detail_modified)}</span>
        <span class="file-detail-value">${esc(formatDate(mtime))}</span>
      </div>
      <div class="file-detail-row">
        <span class="file-detail-label">${esc(t.detail_accessed)}</span>
        <span class="file-detail-value">${esc(formatDate(atime))}</span>
      </div>
    </div>`;
  appendModal(modal);
}
