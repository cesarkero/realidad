// ---------------------------------------------------------------------------
// DESVIACIONES 29-N (2026-12-09; notas/plan_encuestas.md). Gráficos propios en
// SVG, sin dependencias (el sitio no carga Plot). Cada pieza devuelve un <svg>
// con viewBox (se ajusta al ancho) y un <title> por elemento como tooltip.
// ---------------------------------------------------------------------------
const NS = "http://www.w3.org/2000/svg";
const el = (n, a = {}, hijos = []) => {
  const e = document.createElementNS(NS, n);
  for (const k in a) e.setAttribute(k, a[k]);
  for (const h of hijos) e.append(h);
  return e;
};
const txt = (t, a) => { const e = el("text", { fill: "currentColor", "font-size": 11, ...a }); e.textContent = t; return e; };
const tit = t => { const e = el("title"); e.textContent = t; return e; };
const lienzo = (w, h) => el("svg", { viewBox: `0 0 ${w} ${h}`, width: "100%", style: `max-width:${w}px;height:auto;display:block`, role: "img" });
const escala = (d0, d1, r0, r1) => v => r0 + (v - d0) / (d1 - d0 || 1) * (r1 - r0);
const marcas = (max, n = 5) => { const p = max / n, m = 10 ** Math.floor(Math.log10(p)), s = [1, 2, 5, 10].find(k => k * m >= p) * m; return Array.from({ length: Math.floor(max / s) + 1 }, (_, i) => i * s); };

// Columnas verticales: items [{et, v, color, titulo, texto, trazo}]
export function columnas(items, { w = 640, h = 240, max = null, etY = "", fmt = String } = {}) {
  const m = { t: 18, r: 8, b: 40, l: 46 }, M = max ?? Math.max(...items.map(d => d.v)) * 1.1;
  const y = escala(0, M, h - m.b, m.t), bw = (w - m.l - m.r) / items.length;
  const s = lienzo(w, h);
  for (const t of marcas(M, 4)) { s.append(el("line", { x1: m.l, x2: w - m.r, y1: y(t), y2: y(t), stroke: "currentColor", "stroke-opacity": .15 }), txt(fmt(t), { x: m.l - 4, y: y(t) + 4, "text-anchor": "end", "font-size": 10 })); }
  items.forEach((d, i) => {
    const x = m.l + i * bw + bw * .15;
    s.append(el("rect", { x, y: y(d.v), width: bw * .7, height: Math.max(0, y(0) - y(d.v)), fill: d.color ?? "#9a9a9a", "fill-opacity": d.trazo ? .55 : 1, stroke: d.trazo ? "currentColor" : "none", "stroke-dasharray": "4 3" }, [tit(d.titulo ?? "")]),
      txt(d.texto ?? "", { x: x + bw * .35, y: y(d.v) - 4, "text-anchor": "middle" }), txt(d.et, { x: x + bw * .35, y: h - m.b + 14, "text-anchor": "middle", "font-size": 10 }));
  });
  if (etY) s.append(txt(etY, { x: 4, y: 10, "font-size": 10 }));
  return s;
}

// Cascada: pasos [{et, y1, y2, color, titulo, texto}]
export function cascada(pasos, { w = 700, h = 340, fmt = String } = {}) {
  const m = { t: 18, r: 8, b: 92, l: 54 }, M = Math.max(...pasos.map(d => Math.max(d.y1, d.y2))) * 1.12;
  const y = escala(0, M, h - m.b, m.t), bw = (w - m.l - m.r) / pasos.length, s = lienzo(w, h);
  for (const t of marcas(M, 4)) s.append(el("line", { x1: m.l, x2: w - m.r, y1: y(t), y2: y(t), stroke: "currentColor", "stroke-opacity": .15 }), txt(fmt(t), { x: m.l - 4, y: y(t) + 4, "text-anchor": "end", "font-size": 10 }));
  pasos.forEach((d, i) => {
    const x = m.l + i * bw + bw * .12, a = Math.min(d.y1, d.y2), b = Math.max(d.y1, d.y2);
    s.append(el("rect", { x, y: y(b), width: bw * .76, height: Math.max(1, y(a) - y(b)), fill: d.color }, [tit(d.titulo)]),
      txt(d.texto, { x: x + bw * .38, y: y(b) - 4, "text-anchor": "middle" }));
    const partes = d.et.split(" ");
    partes.forEach((p, j) => s.append(txt(p, { x: x + bw * .38, y: h - m.b + 14 + 12 * j, "text-anchor": "middle", "font-size": 10 })));
  });
  return s;
}

// Barras apiladas al 100 %: filas [{grupo, et, segs:[{k, p, color, titulo}]}]
export function apiladas(filas, { w = 700, fila = 26, hueco = 28 } = {}) {
  const m = { t: 20, r: 10, b: 26, l: 84 }, grupos = [...new Set(filas.map(d => d.grupo))];
  const h = m.t + m.b + filas.length * fila + grupos.length * hueco, x = escala(0, 1, m.l, w - m.r), s = lienzo(w, h);
  let yy = m.t;
  for (const g of grupos) {
    yy += hueco * .8; s.append(txt(g, { x: 2, y: yy - 6, "font-weight": 700 })); yy += hueco * .2;
    for (const f of filas.filter(d => d.grupo === g)) {
      let a = 0;
      s.append(txt(f.et, { x: m.l - 6, y: yy + fila * .62, "text-anchor": "end" }));
      for (const q of f.segs) {
        if (q.p <= 0) continue;
        s.append(el("rect", { x: x(a), y: yy + 2, width: x(a + q.p) - x(a), height: fila - 4, fill: q.color }, [tit(q.titulo)]));
        if (q.p > .07) s.append(txt(Math.round(q.p * 100) + "", { x: (x(a) + x(a + q.p)) / 2, y: yy + fila * .62, "text-anchor": "middle", fill: "#fff", "font-size": 10, "pointer-events": "none" }));
        a += q.p;
      }
      yy += fila;
    }
  }
  for (const t of [0, .25, .5, .75, 1]) s.append(txt(Math.round(t * 100) + " %", { x: x(t), y: h - 8, "text-anchor": "middle", "font-size": 10 }));
  return s;
}

// Ranking de puntos con palo: items [{et, v, resaltar, titulo}] ya ordenados
export function ranking(items, { w = 700, fila = 12.5, mediana = null, etX = "" } = {}) {
  const m = { t: 8, r: 24, b: 36, l: 126 }, M = Math.max(...items.map(d => d.v)) * 1.06, h = m.t + m.b + items.length * fila;
  const x = escala(0, M, m.l, w - m.r), s = lienzo(w, h);
  for (const t of marcas(M, 5)) s.append(el("line", { x1: x(t), x2: x(t), y1: m.t, y2: h - m.b, stroke: "currentColor", "stroke-opacity": .12 }), txt(t, { x: x(t), y: h - m.b + 14, "text-anchor": "middle", "font-size": 10 }));
  if (mediana != null) s.append(el("line", { x1: x(mediana), x2: x(mediana), y1: m.t, y2: h - m.b, stroke: "#888", "stroke-dasharray": "4 3" }), txt("mediana " + mediana.toFixed(1).replace(".", ","), { x: x(mediana) + 4, y: h - m.b - 4, "font-size": 10, fill: "#777" }));
  items.forEach((d, i) => {
    const cy = m.t + (i + .5) * fila, c = d.resaltar ? "#222" : "#555";
    s.append(el("line", { x1: x(0), x2: x(d.v), y1: cy, y2: cy, stroke: d.resaltar ? "#222" : "#ccc" }),
      el("circle", { cx: x(d.v), cy, r: d.resaltar ? 5 : 3, fill: c }, [tit(d.titulo)]),
      txt(d.et, { x: m.l - 6, y: cy + 3, "text-anchor": "end", "font-size": 9, "font-weight": d.resaltar ? 700 : 400 }));
  });
  s.append(txt(etX, { x: (m.l + w - m.r) / 2, y: h - 4, "text-anchor": "middle", "font-size": 10 }));
  return s;
}

// Barras horizontales con signo: items [{et, v, color, titulo, texto}]
export function barrasH(items, { w = 340, fila = 28, fmt = String, etX = "" } = {}) {
  const m = { t: 8, r: 54, b: 34, l: 92 }, h = m.t + m.b + items.length * fila;
  const lo = Math.min(0, ...items.map(d => d.v ?? 0)), hi = Math.max(0, ...items.map(d => d.v ?? 0)) * 1.0 || 1;
  const x = escala(lo, hi, m.l, w - m.r), s = lienzo(w, h);
  for (const t of marcas(hi, 3)) s.append(el("line", { x1: x(t), x2: x(t), y1: m.t, y2: h - m.b, stroke: "currentColor", "stroke-opacity": .12 }), txt(fmt(t), { x: x(t), y: h - m.b + 14, "text-anchor": "middle", "font-size": 10 }));
  s.append(el("line", { x1: x(0), x2: x(0), y1: m.t, y2: h - m.b, stroke: "currentColor" }));
  items.forEach((d, i) => {
    const cy = m.t + i * fila;
    s.append(txt(d.et, { x: m.l - 6, y: cy + fila * .6, "text-anchor": "end", "font-size": 10 }));
    if (d.v == null) { s.append(txt(d.texto, { x: x(0) + 4, y: cy + fila * .6, "font-size": 10, fill: "#777" })); return; }
    s.append(el("rect", { x: Math.min(x(0), x(d.v)), y: cy + 4, width: Math.abs(x(d.v) - x(0)), height: fila - 8, fill: d.color }, [tit(d.titulo)]),
      txt(d.texto ?? "", { x: Math.max(x(0), x(d.v)) + 4, y: cy + fila * .6, "font-size": 10 }));
  });
  s.append(txt(etX, { x: (m.l + w - m.r) / 2, y: h - 4, "text-anchor": "middle", "font-size": 10 }));
  return s;
}

// Histograma de frecuencias reales: bins {desde, paso, n}; marca = valor de hoy.
// Las barras a partir de la marca van oscuras; etiqueta = texto de la marca.
export function histograma(bins, marca, { w = 640, h = 230, etiqueta = "", etX = "", etY = "casos" } = {}) {
  const m = { t: 26, r: 10, b: 40, l: 40 }, k = bins.n.length, M = Math.max(...bins.n) * 1.12;
  const bw = (w - m.l - m.r) / k, y = escala(0, M, h - m.b, m.t), s = lienzo(w, h);
  const xv = v => m.l + (v - bins.desde[0]) / bins.paso * bw;
  for (const t of marcas(M, 3)) s.append(el("line", { x1: m.l, x2: w - m.r, y1: y(t), y2: y(t), stroke: "currentColor", "stroke-opacity": .15 }), txt(t, { x: m.l - 4, y: y(t) + 4, "text-anchor": "end", "font-size": 10 }));
  bins.n.forEach((n, i) => {
    const a = bins.desde[i], b = a + bins.paso, oscuro = a >= marca;
    s.append(el("rect", { x: m.l + i * bw + 1, y: y(n), width: bw - 2, height: y(0) - y(n), fill: oscuro ? "#222" : "#9a9a9a" }, [tit(`${a} a ${b}: ${n} casos`)]));
    if (i % 2 === 0) s.append(txt(a, { x: m.l + i * bw, y: h - m.b + 14, "text-anchor": "middle", "font-size": 10 }));
  });
  s.append(el("line", { x1: xv(marca), x2: xv(marca), y1: m.t - 6, y2: h - m.b, stroke: "#222", "stroke-width": 2, "stroke-dasharray": "5 3" }),
    txt(etiqueta, { x: Math.min(xv(marca), w - m.r), y: 12, "text-anchor": marca > bins.desde[0] + bins.paso * k * .6 ? "end" : "start", "font-weight": 700, "font-size": 11 }),
    txt(etX, { x: (m.l + w - m.r) / 2, y: h - 4, "text-anchor": "middle", "font-size": 10 }), txt(etY, { x: 4, y: 10, "font-size": 10, display: "none" }));
  return s;
}

// Pictograma: n cuadrados, `llenos` de ellos coloreados (admite fracción: el
// último se rellena en parte). filas = nº de filas de la cuadrícula.
export function pictograma(n, llenos, { color = "#d6202a", base = "#d3d3d3", w = 640, filas = 6, titulo = "" } = {}) {
  const cols = Math.ceil(n / filas), lado = Math.min(18, (w - 4) / cols), h = filas * lado + 4, s = lienzo(w, h);
  for (let i = 0; i < n; i++) {
    const c = i % cols, f = Math.floor(i / cols), x = 2 + c * lado, yy = 2 + f * lado, parte = Math.max(0, Math.min(1, llenos - i));
    s.append(el("rect", { x, y: yy, width: lado - 2, height: lado - 2, fill: base }, [tit(titulo)]));
    if (parte > 0) s.append(el("rect", { x, y: yy + (lado - 2) * (1 - parte), width: lado - 2, height: (lado - 2) * parte, fill: color }, [tit(titulo)]));
  }
  return s;
}
