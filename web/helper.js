// Brings many files at the same time for R, which can only ask for one by one.
// build.R writes it at the start of the service worker of the page.
self.addEventListener("fetch", event => {
  if (event.request.method !== "POST" || !new URL(event.request.url).pathname.endsWith("/maypi-files")) return;
  event.stopImmediatePropagation();
  event.respondWith((async () => {
    const urls = await event.request.json(), found = new Array(urls.length); let at = 0;
    const one = async () => {
      while (at < urls.length) {
        const i = at++;
        try { const r = await fetch(urls[i]); found[i] = [r.status, r.ok ? new Uint8Array(await r.arrayBuffer()) : new Uint8Array(0)]; } catch (e) { found[i] = [0, new Uint8Array(0)]; }
      }
    };
    await Promise.all(Array.from({ length: 12 }, one));
    const head = new TextEncoder().encode(JSON.stringify(found.map(k => [k[0], k[1].length]))), size = new Uint8Array(4);
    new DataView(size.buffer).setUint32(0, head.length);
    return new Response(new Blob([size, head, ...found.map(k => k[1])]), { headers: { "Content-Type": "application/octet-stream", "x-maypi": "1" } });
  })());
});
// The waiting page counts the files that arrive.
self.addEventListener("fetch", event => {
  if (event.request.url.includes("/shinylive/webr/")) self.clients.matchAll({ type: "window" }).then(all => all.forEach(k => k.postMessage({ type: "maypi-file" })));
});
