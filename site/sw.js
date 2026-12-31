const CACHE = "display-v1";
const FILES = [
  "./", "index.html", "about.html", "style.css", "config.js", "app.js", "counties.json", "qr.svg", "data/display.json",
  "fonts/familjen-grotesk-latin-600-normal.woff2",
  "fonts/ibm-plex-sans-latin-400-normal.woff2",
  "fonts/ibm-plex-sans-latin-600-normal.woff2"
];

self.addEventListener("install", (event) => {
  event.waitUntil(caches.open(CACHE).then((cache) => cache.addAll(FILES)).then(() => self.skipWaiting()));
});

self.addEventListener("activate", (event) => {
  event.waitUntil(
    caches.keys()
      .then((names) => Promise.all(names.filter((name) => name !== CACHE && name.startsWith("display-")).map((name) => caches.delete(name))))
      .then(() => self.clients.claim())
  );
});

self.addEventListener("fetch", (event) => {
  const { request } = event;
  if (request.method !== "GET" || new URL(request.url).origin !== location.origin) return;
  event.respondWith((async () => {
    const cache = await caches.open(CACHE);
    try {
      const response = await fetch(request, { signal: AbortSignal.timeout(15000) });
      if (response.ok) {
        cache.put(request.url.split("?")[0], response.clone());
        return response;
      }
      throw new Error(String(response.status));
    } catch (error) {
      const saved = await cache.match(request.url.split("?")[0]);
      if (!saved) return Response.error();
      const headers = new Headers(saved.headers);
      headers.set("x-from-cache", "yes");
      return new Response(saved.body, { status: 200, headers });
    }
  })());
});
