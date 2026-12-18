/*
 * One's own picture, chosen on the Profile tab of Settings. The image is cut
 * to a square and made small here, so the server only ever keeps a little
 * JPEG (NoodleOS/Avatar.hs). The server answers with the profile's picture
 * as it is now, which goes in the page.
 */
import * as Client from './client.js';
import { pushBalloon } from './widget.js';
const SIDE = 256;
export function init() {
    document.addEventListener('change', e => {
        const input = e.target;
        if (input.id !== 'avatar-input' || !input.files?.[0])
            return;
        void choose(input.files[0]);
    });
}
async function choose(file) {
    try {
        const res = await Client.noodleosFetch('/avatar', {
            method: 'PUT',
            headers: { 'Content-Type': 'application/octet-stream' },
            body: await square(file),
        });
        if (!res.ok)
            throw new Error(await res.text() || `the server said ${res.status}`);
        const shown = document.getElementById('profile-picture');
        if (shown) {
            shown.outerHTML = await res.text();
            htmx.process(document.getElementById('profile-picture'));
        }
    }
    catch (e) {
        pushBalloon({ kind: 'ErrorMsg', msg: `That picture couldn't be used: ${e.message}`, duration: 5000 });
    }
}
/** The middle of the image, as a SIDE × SIDE JPEG. */
async function square(file) {
    const image = await createImageBitmap(file).catch(() => { throw new Error(`"${file.name}" isn't an image`); });
    const canvas = document.createElement('canvas');
    canvas.width = canvas.height = SIDE;
    const ctx = canvas.getContext('2d');
    // JPEG has no transparency: what shows through is white, not black.
    ctx.fillStyle = '#fff';
    ctx.fillRect(0, 0, SIDE, SIDE);
    const side = Math.min(image.width, image.height);
    ctx.drawImage(image, (image.width - side) / 2, (image.height - side) / 2, side, side, 0, 0, SIDE, SIDE);
    image.close();
    return new Promise((resolve, reject) => canvas.toBlob(blob => blob ? resolve(blob) : reject(new Error("the browser couldn't make a JPEG of it")), 'image/jpeg', 0.85));
}
