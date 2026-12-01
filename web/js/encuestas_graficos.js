// ---------------------------------------------------------------------------
// ENCUESTAS (2026-11-24; notas/plan_encuestas.md). Viene de RCIS (web/js/graficos.js).
// Gráficos propios en SVG (sin dependencias): hemiciclo y mapa de teselas.
// ---------------------------------------------------------------------------

// Orden de izquierda a derecha en el hemiciclo (convencional, solo visual)
export const ORDEN = ["PODEMOS", "FA", "BILDU", "ERC", "BNG", "COMPROMIS", "ADELANTE", "ARAMES",
  "UPC", "PSOE", "TE", "SORIAYA", "PNV", "CC", "JUNTS", "PP", "VOX", "SALF", "OTROS"];

import { hemiciclo as hemiciclo_comun } from "./hemiciclo.js";

const NS = "http://www.w3.org/2000/svg";
const el = (n, a = {}) => { const e = document.createElementNS(NS, n); for (const k in a) e.setAttribute(k, a[k]); return e; };

// Hemiciclo: componente común js/hemiciclo.js (ENCUESTAS y DICEN · RESULTADOS)
export function hemiciclo(nacional, colores, { total = 350, ancho = 640 } = {}) {
  const esc = new Map(nacional.filter(d => d.escanos > 0).map(d => [d.cand, d.escanos]));
  const orden = [...ORDEN.filter(c => esc.has(c)), ...[...esc.keys()].filter(c => !ORDEN.includes(c))];
  const lista = orden.flatMap(c => Array(esc.get(c)).fill({ color: colores[c], titulo: c, clave: c }));
  return hemiciclo_comun(lista, { total, ancho });
}

// Mapa de teselas. `valor(prov)` -> {fill, etiqueta, titulo}
export function teselas(provincias, valor, { lado = 64, hueco = 4, seleccion = null, alClic = null } = {}) {
  const mx = Math.max(...provincias.map(p => p.x)) + 1, my = Math.max(...provincias.map(p => p.y)) + 1;
  const s = el("svg", { viewBox: `0 0 ${mx * (lado + hueco)} ${my * (lado + hueco)}`, role: "img", "aria-label": "Mapa de provincias" });
  for (const p of provincias) {
    const v = valor(p), x = p.x * (lado + hueco), y = p.y * (lado + hueco);
    const g = el("g");
    const r = el("rect", { x, y, width: lado, height: lado, fill: v.fill, class: "t" + (seleccion === p.prov ? " sel" : "") });
    const ti = el("title"); ti.textContent = v.titulo || p.nombre; r.append(ti);
    if (alClic) r.addEventListener("click", () => alClic(p.prov));
    g.append(r);
    const a = el("text", { x: x + 5, y: y + 14, "font-size": 11, "font-weight": 500, fill: v.tinta || "#fff", "letter-spacing": "0.05em" });
    a.textContent = p.abr; g.append(a);
    if (v.etiqueta != null) {
      const e = el("text", { x: x + lado - 5, y: y + lado - 7, "text-anchor": "end", "font-size": 17, "font-weight": 500, fill: v.tinta || "#fff" });
      e.textContent = v.etiqueta; g.append(e);
    }
    s.append(g);
  }
  return s;
}

// Barra apilada horizontal de escaños o voto (HTML)
export function barra(datos, colores, campo = "escanos") {
  const tot = datos.reduce((a, d) => a + (d[campo] || 0), 0);
  const b = document.createElement("div"); b.className = "barra-esc";
  for (const d of datos.filter(d => d[campo] > 0)) {
    const s = document.createElement("span");
    s.style.flex = `${d[campo]} 0 0`; s.style.background = colores[d.cand];
    s.title = `${d.cand}: ${d[campo]}`;
    if (d[campo] / tot > 0.04) s.textContent = campo === "escanos" ? d[campo] : "";
    b.append(s);
  }
  return b;
}
