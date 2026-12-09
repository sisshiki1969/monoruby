// The demo's service worker. It does one thing: it adds to every response
// the two headers that make the page cross-origin isolated, which a
// static host such as GitHub Pages cannot be told to send. Isolation is
// what a browser asks for before it hands out shared memory, and shared
// memory is what unkernel needs to run the guest on several CPUs, each in
// a worker (index.html registers this file and reloads once; see
// README.md, "Several CPUs"). Its scope is the directory it is served
// from, so it touches nothing else of the site.
self.addEventListener("install", () => self.skipWaiting());
self.addEventListener("activate", (event) => event.waitUntil(self.clients.claim()));
self.addEventListener("fetch", (event) => {
  const request = event.request;
  // A request the fetch below would refuse (DevTools makes them).
  if (request.cache === "only-if-cached" && request.mode !== "same-origin") return;
  event.respondWith(
    (async () => {
      const response = await fetch(request);
      if (response.status === 0) return response; // opaque: not ours to change
      const headers = new Headers(response.headers);
      headers.set("Cross-Origin-Opener-Policy", "same-origin");
      headers.set("Cross-Origin-Embedder-Policy", "require-corp");
      return new Response(response.body, { status: response.status, statusText: response.statusText, headers });
    })(),
  );
});
