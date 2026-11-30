/* Rasterise the result diagram at 300 dpi and hand it to the server for the
   PNG and Word downloads. 900 x 540 drawing units become 7.5 x 4.5 inches. */
(function () {
  'use strict';
  const DPI = 300, WIDTH = 2250, HEIGHT = 1350;
  const table = new Uint32Array(256).map((_, n) => { for (let k = 0; k < 8; k++) n = n & 1 ? 0xEDB88320 ^ (n >>> 1) : n >>> 1; return n >>> 0; });
  const crc = bytes => { let c = 0xFFFFFFFF; for (const b of bytes) c = table[(c ^ b) & 255] ^ (c >>> 8); return (c ^ 0xFFFFFFFF) >>> 0; };
  // Canvas PNGs carry no resolution; add a pHYs chunk so they open at 300 dpi.
  function withResolution(png) {
    const perMetre = Math.round(DPI / 0.0254), chunk = new Uint8Array(21), view = new DataView(chunk.buffer);
    view.setUint32(0, 9); chunk.set([112, 72, 89, 115], 4);
    view.setUint32(8, perMetre); view.setUint32(12, perMetre); chunk[16] = 1;
    view.setUint32(17, crc(chunk.subarray(4, 17)));
    const out = new Uint8Array(png.length + 21), head = 33;   // signature + IHDR
    out.set(png.subarray(0, head)); out.set(chunk, head); out.set(png.subarray(head), head + 21);
    return out;
  }
  function base64(bytes) {
    let text = '';
    for (let i = 0; i < bytes.length; i += 0x8000) text += String.fromCharCode.apply(null, bytes.subarray(i, i + 0x8000));
    return btoa(text);
  }
  function render() {
    const svg = document.querySelector('#results svg.result-diagram');
    if (!svg || !window.Shiny || !Shiny.setInputValue) return;
    const id = svg.closest('[data-diagram-id]')?.dataset.diagramId;
    if (!id) return;
    const copy = svg.cloneNode(true);
    copy.setAttribute('width', WIDTH); copy.setAttribute('height', HEIGHT);
    const url = URL.createObjectURL(new Blob([new XMLSerializer().serializeToString(copy)], {type: 'image/svg+xml;charset=utf-8'}));
    const image = new Image();
    image.onload = () => {
      const canvas = document.createElement('canvas'); canvas.width = WIDTH; canvas.height = HEIGHT;
      const context = canvas.getContext('2d');
      context.fillStyle = '#fff'; context.fillRect(0, 0, WIDTH, HEIGHT); context.drawImage(image, 0, 0, WIDTH, HEIGHT);
      URL.revokeObjectURL(url);
      canvas.toBlob(async blob => {
        if (!blob || !svg.isConnected) return;
        const bytes = withResolution(new Uint8Array(await blob.arrayBuffer()));
        if (svg.isConnected) Shiny.setInputValue('diagram_png', {id,image:'data:image/png;base64,' + base64(bytes)});
      }, 'image/png');
    };
    image.onerror = () => URL.revokeObjectURL(url);
    image.src = url;
  }
  function init() {
    if (!window.jQuery) return;
    window.jQuery(document).on('shiny:value', event => { if (event.target.id === 'results') setTimeout(render, 60); });
  }
  document.addEventListener('DOMContentLoaded', init);
})();
