/*
 * Where a file or folder is: the one way the server and pages say "this
 * file" (NoodleOS.Location). As text it's "<target's id>/<path from the
 * target's top>"; a target's top is "<id>/".
 */

export interface Location {
  target: string;
  /** From the target's top, no slash at either end; '' is the top. */
  path: string;
}

export function parse(text: string): Location {
  const cut = text.indexOf('/');
  return cut < 0 ? { target: text, path: '' }
                 : { target: text.slice(0, cut), path: text.slice(cut + 1).replace(/^\/+|\/+$/g, '') };
}

export function format(at: Location): string {
  return `${at.target}/${at.path}`;
}

/** The folder it's in; the top's is the top. */
export function parent(at: Location): Location {
  const parts = at.path.split('/').filter(Boolean);
  parts.pop();
  return { target: at.target, path: parts.join('/') };
}

/** The names on the way down to it. */
export function way(at: Location): string[] {
  return at.path.split('/').filter(Boolean);
}

/** The path as the routes that take a target and a path apart want it. */
export function clientPath(at: Location): string {
  return at.path === '' ? '.' : encodeURIComponent(at.path);
}
