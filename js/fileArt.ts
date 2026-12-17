/*
 * File art: build a file's icon. The markup and how it looks are described
 * once, with the CSS (style.css, "File art"); this is the TypeScript builder,
 * fileArt in noodleos/templates/noodleOS/Template/Common.hs the Haskell one.
 * Keep the two emitting the same markup.
 */

export interface ArtSubject {
  /** The file name (for the extension). */
  name: string;
  mime: string;
  isDir: boolean;
  /**
   * A URL to show the picture itself, for images and videos. Loaded by
   * hdesktop/thumbnails.ts (data-src), so call its scan() once it's in the page.
   * Omit it for a plain page icon (e.g. in a list).
   */
  thumbnail?: string;
}

/** The extension, lower case, or '' (".bashrc" and "Makefile" have none). */
export function extOf(name: string): string {
  const dot = name.lastIndexOf('.');
  return dot > 0 ? name.slice(dot + 1).toLowerCase() : '';
}

export function fileArt(f: ArtSubject): HTMLElement {
  const art = document.createElement('div');
  art.className = 'file-art';
  const group = f.mime.split('/')[0];

  if (f.isDir) {
    art.dataset.art = 'folder';
    art.innerHTML = '<i class="bx bxs-folder"></i>';
  } else if (f.thumbnail && (group === 'image' || group === 'video')) {
    art.dataset.art = 'photo';
    const media = document.createElement(group === 'image' ? 'img' : 'video');
    media.dataset.src = f.thumbnail;
    media.draggable = false;
    if (media instanceof HTMLVideoElement) {
      media.muted = true;
      media.preload = 'metadata';
      media.setAttribute('playsinline', '');
      media.className = 'thumbnail-video';
    }
    art.append(media);
    if (group === 'video') art.insertAdjacentHTML('beforeend', '<i class="bx bx-play file-art-play"></i>');
  } else {
    const ext = extOf(f.name);
    art.dataset.art = 'file';
    art.dataset.ext = ext;
    art.dataset.group = group;
    const page = document.createElement('span');
    page.className = 'file-art-page';
    const label = document.createElement('span');
    label.className = 'file-art-ext';
    label.textContent = ext.slice(0, 4) || 'file';
    page.append(label);
    art.append(page);
  }
  return art;
}

/** A desktop tool's app tile; `icon` is a boxicons class, e.g. "bx-wrench". */
export function toolArt(icon: string): HTMLElement {
  const art = document.createElement('div');
  art.className = 'file-art';
  art.dataset.art = 'app';
  const i = document.createElement('i');
  i.className = `bx ${icon}`;
  art.append(i);
  return art;
}
