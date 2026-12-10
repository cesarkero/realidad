// ---------------------------------------------------------------------------
// Hemiciclo común (2026-11-30): lo usan ENCUESTAS (js/encuestas_graficos.js) y
// DICEN · RESULTADOS (dicen.qmd). Un punto por escaño, filas concéntricas,
// de izquierda a derecha en el orden de `lista`. Sin dependencias.
// ---------------------------------------------------------------------------
const NS = "http://www.w3.org/2000/svg";
const el = (n, a = {}) => { const e = document.createElementNS(NS, n); for (const k in a) e.setAttribute(k, a[k]); return e; };

// Posiciones de los escaños en semicírculo (filas concéntricas, en orden angular)
export function asientos(total, filas = 10, r0 = 0.38) {
  const radios = Array.from({ length: filas }, (_, i) => r0 + (1 - r0) * i / (filas - 1));
  const sumR = radios.reduce((a, b) => a + b, 0);
  let n = radios.map(r => Math.round(total * r / sumR));
  n[filas - 1] += total - n.reduce((a, b) => a + b, 0);
  const pos = [];
  radios.forEach((r, i) => {
    for (let j = 0; j < n[i]; j++) {
      const a = Math.PI * (1 - (n[i] === 1 ? 0.5 : j / (n[i] - 1)));
      pos.push({ a, x: r * Math.cos(a), y: r * Math.sin(a), r });
    }
  });
  return pos.sort((p, q) => q.a - p.a || p.r - q.r);
}

// lista: un elemento por escaño, de izquierda a derecha: {color, titulo, clave, clase} o null (sin asignar)
export function hemiciclo(lista, { total = 350, ancho = 640, etiqueta = "ESCAÑOS · MAYORÍA 176", clase = "", filas = 10 } = {}) {
  lista = lista.slice(0, total);
  while (lista.length < total) lista.push(null);
  const pos = asientos(total, filas);
  const alto = ancho / 2 + 24, R = ancho / 2 - 10, cx = ancho / 2, cy = ancho / 2;
  const s = el("svg", { viewBox: `0 0 ${ancho} ${alto}`, role: "img", "aria-label": "Hemiciclo del Congreso", class: clase });
  const rad = R * 0.026 * Math.sqrt(350 / total); // puntos más grandes si hay menos escaños (350: sin cambio)
  pos.forEach((p, i) => {
    const c = lista[i];
    const k = el("circle", { cx: cx + p.x * R, cy: cy - p.y * R, r: rad, fill: c ? c.color : "var(--linea)", "data-i": i });
    if (c?.clave) k.setAttribute("data-p", c.clave);
    if (c?.clase) k.setAttribute("class", c.clase);
    const t = el("title"); t.textContent = c ? c.titulo : "sin asignar"; k.append(t); s.append(k);
  });
  s.append(el("line", { x1: cx, x2: cx, y1: cy - R - 4, y2: cy - R * 0.3, stroke: "var(--tinta)", "stroke-width": 1, "stroke-dasharray": "3 3" }));
  const t = el("text", { x: cx, y: cy + 4, "text-anchor": "middle", "font-size": 30, "font-weight": 500, fill: "var(--tinta)" });
  t.textContent = total; s.append(t);
  const t2 = el("text", { x: cx, y: cy + 20, "text-anchor": "middle", "font-size": 11, "letter-spacing": "0.1em", fill: "var(--gris)" });
  t2.textContent = etiqueta; s.append(t2);
  return s;
}
