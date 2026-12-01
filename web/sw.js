// Service worker de la web instalable (2026-11-11; 2026-11-17, web sin terceros: solo guarda lo estático).
// - Solo guarda hojas, scripts, fuentes e iconos del propio origen (site_libs/, estilo/, icono/), primero la red y la
//   copia guardada solo sin conexión. Como mucho MAX archivos.
// - Las páginas y los datos no pasan por aquí: van siempre a la red (caché normal del navegador).
// - Nunca toca otros orígenes ni otros puertos, ni el monitor ni los archivos de configuración local.
// Al cambiar lo que se guarda, subir CACHE: al activarse borra las cachés con otro nombre (también realidad-v1).
const CACHE = "realidad-v2";
const MAX = 200;
const ESTATICO = /^(site_libs|estilo|icono)\/.+\.(css|js|mjs|woff2?|ttf|otf|png|svg|ico|webp)$/;  // ruta dentro de la web
const NUNCA = /monitor|_conf\.json$|peticiones|(^|\/)datos(_beta)?\//;

self.addEventListener("install", () => self.skipWaiting());
self.addEventListener("activate", e => e.waitUntil(
  caches.keys().then(ks => Promise.all(ks.filter(k => k !== CACHE).map(k => caches.delete(k)))).then(() => self.clients.claim())));

async function recortar(c) {
  const ks = await c.keys();
  for (let i = 0; i < ks.length - MAX; i++) await c.delete(ks[i]);
}

self.addEventListener("fetch", e => {
  const r = e.request;
  if (r.method !== "GET" || r.mode === "navigate") return;
  const u = new URL(r.url), base = new URL(self.registration.scope);
  if (u.origin !== location.origin || u.search || !u.pathname.startsWith(base.pathname)) return;
  const ruta = u.pathname.slice(base.pathname.length);
  if (NUNCA.test(ruta) || !ESTATICO.test(ruta)) return;
  e.respondWith(fetch(r).then(resp => {
    if (resp.ok && resp.type === "basic") {
      const copia = resp.clone();
      caches.open(CACHE).then(c => c.put(r, copia).then(() => recortar(c))).catch(() => {});
    }
    return resp;
  }).catch(() => caches.match(r).then(m => m || Response.error())));
});
