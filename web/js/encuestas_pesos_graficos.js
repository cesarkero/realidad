// ---------------------------------------------------------------------------
// ENCUESTAS (2026-11-24; notas/plan_encuestas.md): gráficos de la nota 06 que
// enseñan qué hacen PESO, PESOCCAA y PESOPROV. SVG propio, sin dependencias;
// los datos los calcula R (R/encuestas_pesos.R) y salen de
// web/datos/encuestas/cis_3584_pesos.json. Colores con variables de la web.
// ---------------------------------------------------------------------------

const NS = "http://www.w3.org/2000/svg";
const el = (n, a = {}, t) => {
  const e = document.createElementNS(NS, n);
  for (const k in a) e.setAttribute(k, a[k]);
  if (t != null) e.textContent = t;
  return e;
};
const es = (x, d = 1) => x == null || isNaN(x) ? "—" :
  x.toLocaleString("es-ES", { maximumFractionDigits: d, minimumFractionDigits: d });

export const COLOR_PESO = {
  PESO: "#1f6fb4", PESOCCAA: "#d9822b", PESOPROV: "#c0392b"
};
const FUENTE = 12;
// ancho de la columna de texto (los gráficos usan todo el ancho y se
// redibujan al recargar; mínimo 320 y máximo 1100 unidades)
const anchoCol = () => Math.max(320, Math.min(1100,
  (document.querySelector("#quarto-document-content")?.clientWidth ?? 420) - 4));

// Histograma de cada peso en un ámbito (provincia o «00» = España), en escala
// logarítmica compartida; cada panel con su propia altura.
export function histogramaPesos(pesos, ambito, nombre) {
  const ANCHO = anchoCol();
  const filas = pesos.dist.filter(d => d.ambito === ambito);
  const tr = pesos.tramos;
  const alto = 78, sup = 6, inf = 24, izq = 8, der = 8;
  const w = ANCHO - izq - der, bw = w / (tr.length - 1);
  const s = el("svg", {
    viewBox: `0 0 ${ANCHO} ${filas.length * (alto + 18) + inf}`,
    role: "img", style: "width:100%;height:auto;max-width:none;display:block",
    "aria-label": `Distribución de los pesos en ${nombre}`
  });
  const xl = v => izq + w * (Math.log2(v) - Math.log2(tr[0])) /
    (Math.log2(tr[tr.length - 1]) - Math.log2(tr[0]));
  filas.forEach((f, i) => {
    const y0 = i * (alto + 18) + 18;
    const cuenta = f.cuenta.map(c => c || 0);
    const mx = Math.max(...cuenta);
    const col = COLOR_PESO[f.peso];
    s.append(el("text", { x: izq, y: y0 - 5, "font-size": FUENTE,
      "font-weight": 700, fill: "currentColor" }, f.peso));
    s.append(el("text", { x: ANCHO - der, y: y0 - 5, "font-size": FUENTE - 1,
      "text-anchor": "end", fill: "currentColor" },
      `media ${es(f.media, 2)} · de ${es(f.min, 2)} a ${es(f.max, 1)}` +
      ` · Kish ${es(f.kish, 0)}`));
    cuenta.forEach((c, k) => {
      const h = mx ? (alto - sup) * c / mx : 0;
      const r = el("rect", { x: izq + k * bw + 0.5, y: y0 + alto - h,
        width: bw - 1, height: h, fill: col, opacity: 0.85 });
      r.append(el("title", {}, `${c}: entrevistas de ${nombre} con ${f.peso} entre ` +
        `${es(tr[k], 2)} y ${es(tr[k + 1], 2)}; ${es(100 * c / f.n, 1)} % de las ${f.n}`));
      s.append(r);
      if (c === mx && c > 0) s.append(el("text", {
        x: izq + k * bw + bw / 2, y: y0 + alto - h - 3,
        "font-size": FUENTE - 1, "text-anchor": "middle",
        fill: "currentColor" }, c));
    });
    s.append(el("line", { x1: izq, x2: ANCHO - der, y1: y0 + alto,
      y2: y0 + alto, stroke: "currentColor", "stroke-width": 0.6 }));
    // peso 1 (cuenta como una persona) y media
    s.append(el("line", { x1: xl(1), x2: xl(1), y1: y0, y2: y0 + alto,
      stroke: "currentColor", "stroke-dasharray": "3 3",
      "stroke-width": 0.8 }));
  });
  const yb = filas.length * (alto + 18) + 14;
  [1 / 16, 1 / 4, 1, 4, 16].forEach(v => s.append(el("text", {
    x: xl(v), y: yb, "font-size": FUENTE - 1,
    "text-anchor": v === 1 / 16 ? "start" : v === 16 ? "end" : "middle",
    fill: "currentColor" }, v === 1 ? "1 (una persona)" : es(v, v < 1 ? 2 : 0))));
  return s;
}

// Grupos: barra gris = población; marcas = muestra bruta y ponderada con cada
// peso. Cada bloque con su escala.
const ORDEN_EST = ["Hasta primaria", "Secundaria 1ª etapa",
  "Secundaria 2ª etapa y FP medio", "FP superior", "Universitarios"];
export function gruposPesos(pesos, ambito, nombre) {
  const ANCHO = anchoCol();
  const g = pesos.grupos;
  const filas = g.cat.map((c, i) => ({
    dim: g.dim[i], cat: c, pob: g.pob[i], bruto: g.bruto[i], n: g.n[i],
    PESO: g.pond_peso[i], PESOCCAA: g.pond_ccaa[i], PESOPROV: g.pond[i],
    ambito: g.ambito[i]
  })).filter(d => d.ambito === ambito);
  const por = dim => filas.filter(d => d.dim === dim);
  const bloques = [
    ["Edad", [...por("edad65").filter(d => d.cat === "65 o más"),
      ...por("edad_g")]],
    ["Estudios (25 o más años)", ORDEN_EST.map(c =>
      por("estudios_g").find(d => d.cat === c)).filter(Boolean)],
    ["Jubilados o pensionistas (sin población de referencia)",
      por("jubilado").filter(d => d.cat !== "Resto")]
  ];
  const fila = 21, cab = 22, izq = 150, der = 10, w = ANCHO - izq - der;
  const alto = bloques.reduce((a, b) => a + cab + b[1].length * fila, 0) + 40;
  const s = el("svg", {
    viewBox: `0 0 ${ANCHO} ${alto}`, role: "img",
    style: "width:100%;height:auto;max-width:none;display:block",
    "aria-label": `Grupos de la muestra frente a la población en ${nombre}`
  });
  let y = 4;
  for (const [tit, xs] of bloques) {
    s.append(el("text", { x: 0, y: y + 13, "font-size": FUENTE,
      "font-weight": 700, fill: "currentColor" }, tit));
    y += cab;
    const mx = Math.max(...xs.flatMap(d =>
      [d.pob ?? 0, d.bruto, d.PESO, d.PESOCCAA, d.PESOPROV])) * 1.08;
    const x = v => izq + w * v / mx;
    for (const d of xs) {
      const tip = `${d.cat}: ${d.pob == null ? "" : "población " +
        es(100 * d.pob) + " % · "}muestra sin ponderar ${es(100 * d.bruto)} %` +
        ` · PESO ${es(100 * d.PESO)} % · PESOCCAA ${es(100 * d.PESOCCAA)} %` +
        ` · PESOPROV ${es(100 * d.PESOPROV)} % (${d.n} entrevistas)`;
      const gr = el("g", {});
      gr.append(el("title", {}, tip));
      gr.append(el("text", { x: izq - 6, y: y + 14, "font-size": FUENTE - 1,
        "text-anchor": "end", fill: "currentColor" },
        d.cat.length > 24 ? d.cat.slice(0, 23) + "…" : d.cat));
      if (d.pob != null) gr.append(el("rect", { x: izq, y: y + 4,
        width: Math.max(0, x(d.pob) - izq), height: 12,
        fill: "currentColor", opacity: 0.18 }));
      else gr.append(el("line", { x1: izq, x2: izq + w, y1: y + 10,
        y2: y + 10, stroke: "currentColor", opacity: 0.15 }));
      gr.append(el("circle", { cx: x(d.bruto), cy: y + 10, r: 4.5,
        fill: "currentColor" }));
      for (const k of ["PESO", "PESOCCAA", "PESOPROV"]) gr.append(el(
        "circle", { cx: x(d[k]), cy: y + 10, r: 4.5, fill: "none",
          stroke: COLOR_PESO[k], "stroke-width": 2 }));
      s.append(gr);
      y += fila;
    }
  }
  // leyenda
  const ley = [["población", null], ["sin ponderar", "currentColor"],
    ["PESO", COLOR_PESO.PESO], ["PESOCCAA", COLOR_PESO.PESOCCAA],
    ["PESOPROV", COLOR_PESO.PESOPROV]];
  let lx = 0;
  ley.forEach(([t, c], i) => {
    if (i === 0) s.append(el("rect", { x: lx, y: y + 10, width: 14, height: 9,
      fill: "currentColor", opacity: 0.18 }));
    else s.append(el("circle", { cx: lx + 6, cy: y + 15, r: 4.5,
      fill: i === 1 ? c : "none", stroke: c, "stroke-width": 2 }));
    s.append(el("text", { x: lx + 16, y: y + 19, "font-size": FUENTE - 2,
      fill: "currentColor" }, t));
    lx += 16 + t.length * 6.2 + 8;
  });
  return s;
}

// Cocientes D'Hondt de una circunscripción ordenados, con la línea del corte
// del último escaño (nota 06, «D'Hondt paso a paso»). `lista` = [{cand,
// votos}] de las candidaturas que pasan la barrera; `escanos` = a repartir.
export function cocientesBarras(lista, escanos) {
  const ANCHO = anchoCol();
  const todos = lista.flatMap(c => Array.from({ length: escanos + 1 }, (_, k) =>
    ({ cand: c.cand, d: k + 1, q: c.votos / (k + 1), v: c.votos })))
    .sort((a, b) => b.q - a.q || b.v - a.v);
  // con muchos escaños solo se muestran los últimos 8 que ganan y 3 siguientes
  const desde = escanos > 12 ? escanos - 8 : 0;
  const q = todos.slice(desde, escanos + 3);
  const fila = 21, izq = 120, der = 70, w = ANCHO - izq - der;
  const alto = q.length * fila + 26;
  const mx = q[0].q;
  const s = el("svg", { viewBox: `0 0 ${ANCHO} ${alto}`, role: "img",
    style: "width:100%;height:auto;max-width:none;display:block",
    "aria-label": "Cocientes D'Hondt ordenados" });
  q.forEach((d, i) => {
    const y = 4 + i * fila, rango = desde + i + 1, gana = rango <= escanos;
    s.append(el("text", { x: izq - 6, y: y + 14, "font-size": FUENTE - 1,
      "text-anchor": "end", fill: "currentColor" }, `${d.cand} ÷ ${d.d}`));
    const rc = el("rect", { x: izq, y: y + 2, width: w * d.q / mx, height: 14,
      fill: gana ? "currentColor" : "none", stroke: "currentColor",
      "stroke-width": 1, opacity: gana ? 0.8 : 0.5 });
    rc.append(el("title", {}, `${es(d.q, d.q % 1 ? 1 : 0)}: los ${es(d.v, 0)} votos de ${d.cand} divididos entre ${d.d}; es el cociente n.º ${rango}${gana ? " y gana escaño" : " y no llega a escaño"}`));
    s.append(rc);
    s.append(el("text", { x: izq + w * d.q / mx + 4, y: y + 14,
      "font-size": FUENTE - 2, fill: "currentColor" },
      `${es(d.q, d.q % 1 ? 1 : 0)}${gana ? " · " + rango + ".º" : ""}`));
  });
  const yc = 4 + (escanos - desde) * fila - 2;
  s.append(el("line", { x1: 0, x2: ANCHO, y1: yc + 3, y2: yc + 3,
    stroke: "#c0392b", "stroke-width": 1.5, "stroke-dasharray": "5 3" }));
  s.append(el("text", { x: ANCHO, y: alto - 4, "font-size": FUENTE - 2,
    "text-anchor": "end", fill: "#c0392b" }, "corte: último escaño"));
  return s;
}

// Barras horizontales del índice de Gallagher, de menor a mayor. `items` =
// [{et, g, grupo, actual}]; `grupos` = {clave: {et, color}}. La línea
// discontinua marca el valor del sistema actual (D'Hondt por provincias).
export function barrasGallagher(items, grupos) {
  const ANCHO = anchoCol();
  const it = items.slice().sort((a, b) => a.g - b.g);
  const fila = 24, izq = 168, der = 40, sup = 30, w = ANCHO - izq - der;
  const alto = sup + it.length * fila + 6;
  const mx = Math.max(...it.map(d => d.g)) * 1.02;
  const s = el("svg", { viewBox: `0 0 ${ANCHO} ${alto}`, role: "img",
    style: "width:100%;height:auto;max-width:none;display:block",
    "aria-label": "Índice de Gallagher por método y circunscripción" });
  let lx = 0;
  for (const [, v] of Object.entries(grupos)) {
    s.append(el("rect", { x: lx, y: 4, width: 12, height: 12, fill: v.color }));
    s.append(el("text", { x: lx + 17, y: 14, "font-size": FUENTE - 1,
      fill: "currentColor" }, v.et));
    lx += 30 + v.et.length * 5.8;
  }
  const ref = it.find(d => d.actual);
  it.forEach((d, i) => {
    const y = sup + i * fila;
    s.append(el("text", { x: izq - 6, y: y + 15, "font-size": FUENTE - 1,
      "text-anchor": "end", fill: "currentColor",
      "font-weight": d.actual ? 700 : 400 }, d.et));
    const r = el("rect", { x: izq, y: y + 3, width: Math.max(1, w * d.g / mx),
      height: 16, fill: grupos[d.grupo].color, opacity: d.actual ? 1 : 0.85 });
    if (d.actual) { r.setAttribute("stroke", "currentColor"); r.setAttribute("stroke-width", 1.5); }
    r.append(el("title", {}, `${es(d.g, 2)}: índice de Gallagher de ${d.et}; 0 sería un reparto exactamente proporcional${d.actual ? " (sistema actual)" : ""}`));
    s.append(r);
    s.append(el("text", { x: izq + w * d.g / mx + 4, y: y + 15,
      "font-size": FUENTE - 1, fill: "currentColor",
      "font-weight": d.actual ? 700 : 400 }, es(d.g, 2)));
  });
  if (ref) {
    const x = izq + w * ref.g / mx;
    s.append(el("line", { x1: x, x2: x, y1: sup - 2, y2: alto - 4,
      stroke: "currentColor", "stroke-dasharray": "3 3", "stroke-width": 1,
      opacity: 0.7 }));
  }
  return s;
}
