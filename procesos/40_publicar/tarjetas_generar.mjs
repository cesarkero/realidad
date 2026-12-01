// Tarjetas para redes (og:image / twitter:image), una por página
// (2026-11-24, usuario: «que cuando publique una URL en X salga una
// imagen»). Captura de 1200 × 630 de la propia página servida en local, sin
// la barra de navegación, guardada en web/img/tarjetas/<pagina>.png. Cada
// .qmd la declara con `image: img/tarjetas/<pagina>.png`.
// Lo lanza procesos/40_publicar/tarjetas_generar.sh (abre Chrome sin
// ventana con el puerto de depuración y lo cierra al acabar).
// Uso: node tarjetas_generar.mjs <base_url> <dir_salida> [pagina ...]
import { writeFileSync, mkdirSync } from "fs";

// pagina: sin fotos de personas (derechos de imagen en una tarjeta para
// redes); `antes` = JS que se ejecuta antes de capturar
const PAGINAS = {
    "encuestas": {},
    "nota-06-encuestas": {},
    "metapolitica": {},
};

const [, , BASE, SALIDA, ...pedidas] = process.argv;
const lista = pedidas.length ? pedidas : Object.keys(PAGINAS);
mkdirSync(SALIDA, { recursive: true });

const OCULTAR = `(() => {
    for (const s of ["#quarto-header", "nav.navbar",
                     "footer", ".nav-footer"]) {
        document.querySelectorAll(s).forEach(e => e.style.display = "none");
    }
    document.body.style.paddingTop = "0";
    scrollTo(0, 0);
})()`;

const v = await (await fetch("http://127.0.0.1:9333/json/new?about:blank",
    { method: "PUT" })).json();
const ws = new WebSocket(v.webSocketDebuggerUrl);
let id = 0;
const pend = {};
const send = (method, params = {}) => new Promise(r => {
    const i = ++id;
    pend[i] = r;
    ws.send(JSON.stringify({ id: i, method, params }));
});
ws.onmessage = m => {
    const d = JSON.parse(m.data);
    if (d.id && pend[d.id]) pend[d.id](d.result);
};
await new Promise(r => ws.onopen = r);
await send("Emulation.setDeviceMetricsOverride",
    { width: 1200, height: 630, deviceScaleFactor: 1, mobile: false });
await send("Page.enable");

for (const p of lista) {
    // sin página que responda no hay tarjeta (nunca una página de error)
    const ok = await fetch(`${BASE}/${p}.html`).then(r => r.ok)
        .catch(() => false);
    if (!ok) {
        console.log(`SIN TARJETA: ${p} no responde en ${BASE}`);
        continue;
    }
    await send("Page.navigate", { url: `${BASE}/${p}.html` });
    await new Promise(r => setTimeout(r, 8000));
    await send("Runtime.evaluate", { expression: OCULTAR });
    if (PAGINAS[p]?.antes) {
        await send("Runtime.evaluate", { expression: PAGINAS[p].antes });
    }
    await new Promise(r => setTimeout(r, 800));
    const s = await send("Page.captureScreenshot", { format: "png" });
    writeFileSync(`${SALIDA}/${p}.png`, Buffer.from(s.data, "base64"));
    console.log(`tarjeta: ${p}`);
}
ws.close();
process.exit(0);
