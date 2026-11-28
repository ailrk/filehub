export function uid(): string {
  return btoa(String.fromCharCode(...crypto.getRandomValues(new Uint8Array(9))))
    .replace(/\+/g, '-').replace(/\//g, '_').replace(/=/g, '');
}
