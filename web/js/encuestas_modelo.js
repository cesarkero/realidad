// ---------------------------------------------------------------------------
// ENCUESTAS (2026-11-24; notas/plan_encuestas.md). Viene de RCIS (web/js/modelo.js).
// Modelo de estimación y reparto de escaños en el navegador.
// Traducción literal de R/encuestas_estimar.R y R/encuestas_escanos.R: mismas
// entradas (el cubo agregado de web/datos/encuestas/cis_3584_modelo.json) y mismas
// cuentas. tests/testthat/test-encuestas.R comprueba que R y JS dan lo mismo
// (procesos/90_mantener/encuestas_comprobar_js.mjs).
// PARAMS_DEFECTO repite modelo/encuestas/parametros.csv.
// ---------------------------------------------------------------------------

export const REC_OBJ = ["PSOE", "PP", "VOX", "SUMAR", "ERC", "JUNTS", "BILDU", "PNV", "BNG",
  "CC", "UPN", "OTROS", "BLANCO", "NULO", "ABST"];

// recuerdo 2023 -> candidatura heredera en 2026 (modelo/encuestas/codigos.csv, tabla «heredera»)
export const HEREDERA = { PSOE: "PSOE", PP: "PP", UPN: "PP", VOX: "VOX", SUMAR: "FA", ERC: "ERC",
  JUNTS: "JUNTS", BILDU: "BILDU", PNV: "PNV", BNG: "BNG", CC: "CC", OTROS: "OTROS", BLANCO: "BLANCO" };

export const PARAMS_DEFECTO = { base: "cad", alfa: 0.5, lambda: 300, tope: 3,
  part: "prob", gamma: 2, umbral_pv: 9, rho: 0.5, indecisos: "excluir" };

// cubo columnar {prov:[], ccaa:[], vs:[], int:[], rec:[], pv:[], w:[], wc:[], n:[]} -> filas
export function filas(cubo) {
  const k = Object.keys(cubo), n = cubo[k[0]].length, out = new Array(n);
  for (let i = 0; i < n; i++) { const r = {}; for (const c of k) r[c] = cubo[c][i]; out[i] = r; }
  return out;
}

const suma = (m, k, v) => m.set(k, (m.get(k) || 0) + v);

export function factoresRecuerdo(rows, objetivo, alfa, lambda, tope) {
  const obj = new Map(objetivo.map(o => [o.prov + "|" + o.rec, o.p]));
  const w = new Map(), wc = new Map(), n = new Map(), ccaaDe = new Map();
  const tot = new Map(), np = new Map(), wcc = new Map(), totc = new Map();
  for (const r of rows) {
    if (!REC_OBJ.includes(r.rec)) continue;
    const k = r.prov + "|" + r.rec;
    suma(w, k, r.w); suma(wc, k, r.wc); suma(n, k, r.n);
    suma(tot, r.prov, r.w); suma(np, r.prov, r.n); ccaaDe.set(r.prov, r.ccaa);
    suma(wcc, r.ccaa + "|" + r.rec, r.wc); suma(totc, r.ccaa, r.wc);
  }
  // proporciones suavizadas y objetivo, por provincia
  const porProv = new Map();
  for (const [k, wk] of w) {
    const [prov, rec] = k.split("|"), cc = ccaaDe.get(prov);
    const pProv = wk / tot.get(prov), pCcaa = wcc.get(cc + "|" + rec) / totc.get(cc);
    const npv = np.get(prov);
    const pMues = (npv * pProv + lambda * pCcaa) / (npv + lambda);
    if (!porProv.has(prov)) porProv.set(prov, []);
    porProv.get(prov).push({ rec, w: wk, pMues, p: obj.get(k) || 0 });
  }
  const f = new Map();
  for (const [prov, l] of porProv) {
    const sp = l.reduce((a, x) => a + x.p, 0), sm = l.reduce((a, x) => a + x.pMues, 0);
    for (const x of l) {
      let fx = Math.pow((x.p / sp) / (x.pMues / sm), alfa);
      x.f = Math.min(Math.max(fx, 1 / tope), tope);
    }
    const t = tot.get(prov), swf = l.reduce((a, x) => a + x.w * x.f, 0);
    for (const x of l) f.set(prov + "|" + x.rec, x.f * t / swf);
  }
  return f;
}

// Devuelve {est: [{prov, cand, p}], participacion: Map(prov -> proporción)}
export function estimar(rows, objetivo, params = {}) {
  const pr = { ...PARAMS_DEFECTO, ...params };
  const f = pr.alfa > 0 ? factoresRecuerdo(rows, objetivo, pr.alfa, pr.lambda, pr.tope) : new Map();
  const v = new Map(), totVal = new Map(), vota = new Map(), base = new Map();
  for (const r of rows) {
    let resp = r[pr.base];
    const fr = f.get(r.prov + "|" + r.rec) ?? 1;
    const g = (pr.part === "todos" ? 1 : pr.part === "umbral" ? (r.pv >= pr.umbral_pv ? 1 : 0)
      : Math.pow((r.pv < 0 ? 5 : r.pv) / 10, pr.gamma)) * (r.rec === "ABST" ? pr.rho : 1);
    const wf = r.w * fr * g;
    if (pr.indecisos === "recuerdo" && (resp === "NS" || resp === "NC") && HEREDERA[r.rec]) resp = HEREDERA[r.rec];
    suma(base, r.prov, r.w * fr);
    if (resp !== "NOVOTA") suma(vota, r.prov, wf);
    if (["NS", "NC", "NOVOTA", "NULO"].includes(resp)) continue;
    suma(v, r.prov + "|" + resp, wf); suma(totVal, r.prov, wf);
  }
  const est = [];
  for (const [k, x] of v) { const [prov, cand] = k.split("|"); est.push({ prov, cand, p: x / totVal.get(prov) }); }
  const participacion = new Map([...base].map(([p, b]) => [p, (vota.get(p) || 0) / b]));
  return { est, participacion };
}

// Ajustes de escenario: puntos porcentuales sobre el voto nacional de cada
// candidatura, repartidos en proporción a su peso en cada provincia (swing
// proporcional). Después se renormaliza cada provincia.
export function ajustar(est, ajustes, validosRef) {
  if (!ajustes || Object.values(ajustes).every(x => !x)) return est;
  const nac = new Map(); let tot = 0;
  for (const e of est) { const x = e.p * validosRef[e.prov]; suma(nac, e.cand, x); tot += x; }
  const fac = {};
  for (const [c, x] of nac) { const d = ajustes[c] || 0; fac[c] = Math.max(0, (x / tot + d / 100) / (x / tot)); }
  const out = est.map(e => ({ ...e, p: e.p * (fac[e.cand] ?? 1) }));
  const sp = new Map(); for (const e of out) suma(sp, e.prov, e.p);
  return out.map(e => ({ ...e, p: e.p / sp.get(e.prov) }));
}

// Métodos de reparto (2026-11-24): traducción literal de R/encuestas_metodos.R.
// Misma barrera y circunscripciones; solo cambia el reparto de cada una.
export const METODOS = {
  dhondt: "D'Hondt", sainte_lague: "Sainte-Laguë",
  sl14: "Sainte-Laguë modificado (1,4)", sl12: "Sainte-Laguë modificado (1,2)",
  hare: "Cuota Hare, restos mayores", droop: "Cuota Droop, restos mayores"
};
export const esCuota = m => m === "hare" || m === "droop";

// divisores sucesivos de los métodos de divisores (D'Hondt, Sainte-Laguë…)
export function divisores(metodo, n) {
  const imp = k => 2 * k - 1;
  return Array.from({ length: n }, (_, i) => {
    const k = i + 1;
    if (metodo === "dhondt") return k;
    if (metodo === "sainte_lague") return imp(k);
    if (metodo === "sl14") return k === 1 ? 1.4 : imp(k);
    if (metodo === "sl12") return k === 1 ? 1.2 : imp(k);
    throw new Error("método sin divisores: " + metodo);
  });
}

// Tabla de cocientes para la pieza didáctica: cada candidatura que supera la
// barrera dividida entre sus divisores; los «escanos» mayores ganan escaño.
// Devuelve {filas: [{c, v, cocientes: [{d, div, q, gana, orden}]}], ultimo, siguiente}.
export function dhondtCocientes(votos, escanos, validos, umbral = 0.03, extra = 1, metodo = "dhondt") {
  const ok = Object.entries(votos).filter(([, v]) => v > 0 && v >= umbral * validos);
  const fuera = Object.entries(votos).filter(([, v]) => v > 0 && v < umbral * validos).map(([c, v]) => ({ c, v }));
  const dv = divisores(metodo, escanos + extra);
  const q = [];
  for (const [c, v] of ok) for (let d = 1; d <= escanos + extra; d++) q.push({ c, q: v / dv[d - 1], v, d, div: dv[d - 1] });
  q.sort((a, b) => b.q - a.q || b.v - a.v);
  q.forEach((x, i) => { x.orden = i + 1; x.gana = i < escanos; });
  const filas = ok.sort((a, b) => b[1] - a[1]).map(([c, v]) => ({ c, v, cocientes: q.filter(x => x.c === c).sort((a, b) => a.d - b.d) }));
  return { filas, fuera, ultimo: q[escanos - 1] ?? null, siguiente: q[escanos] ?? null, barrera: umbral * validos };
}

// Cuota (Hare o Droop) y restos mayores: una fila por candidatura que supera
// la barrera, con enteros, resto y escaño por resto.
export function cuotas(votos, escanos, validos, umbral = 0.03, metodo = "hare") {
  const ok = Object.entries(votos).filter(([, v]) => v > 0 && v >= umbral * validos);
  const fuera = Object.entries(votos).filter(([, v]) => v > 0 && v < umbral * validos).map(([c, v]) => ({ c, v }));
  const tot = ok.reduce((a, [, v]) => a + v, 0);
  const cuota = metodo === "hare" ? tot / escanos : Math.floor(tot / (escanos + 1)) + 1;
  const filas = ok.map(([c, v]) => ({ c, v, cociente: v / cuota, enteros: Math.floor(v / cuota), resto: v / cuota - Math.floor(v / cuota), extra: 0 }));
  let faltan = escanos - filas.reduce((a, f) => a + f.enteros, 0);
  [...filas].sort((a, b) => b.resto - a.resto || b.v - a.v).slice(0, Math.max(0, faltan)).forEach(f => { f.extra = 1; });
  filas.forEach(f => { f.escanos = f.enteros + f.extra; });
  filas.sort((a, b) => b.v - a.v);
  return { filas, fuera, cuota, barrera: umbral * validos };
}

export function reparto(votos, escanos, validos, umbral = 0.03, metodo = "dhondt") {
  const res = Object.fromEntries(Object.keys(votos).map(c => [c, 0]));
  const ok = Object.entries(votos).filter(([, v]) => v > 0 && v >= umbral * validos);
  if (!ok.length || escanos < 1) return res;
  if (esCuota(metodo)) {
    for (const f of cuotas(votos, escanos, validos, umbral, metodo).filas) res[f.c] = f.escanos;
    return res;
  }
  const dv = divisores(metodo, escanos);
  const q = [];
  for (const [c, v] of ok) for (let d = 1; d <= escanos; d++) q.push({ c, q: v / dv[d - 1], v });
  q.sort((a, b) => b.q - a.q || b.v - a.v);
  for (let i = 0; i < escanos; i++) res[q[i].c]++;
  return res;
}

export function dhondt(votos, escanos, validos, umbral = 0.03) {
  return reparto(votos, escanos, validos, umbral, "dhondt");
}

// Índice de Gallagher (mínimos cuadrados): √(½ Σ (v − s)²), en puntos.
export function gallagher(votos, escanos) {
  const tv = votos.reduce((a, b) => a + b, 0), te = escanos.reduce((a, b) => a + b, 0);
  return Math.sqrt(0.5 * votos.reduce((a, v, i) => a + (100 * v / tv - 100 * escanos[i] / te) ** 2, 0));
}

// est [{prov, cand, p}] -> {provincias: [{prov, cand, p, votos, escanos}], nacional: [{cand, votos, p, escanos}]}
export function proyectar(est, escanos, validosRef, umbral = 0.03, excluir = ["OTROS", "BLANCO"], metodo = "dhondt") {
  const porProv = new Map();
  for (const e of est) {
    const x = { ...e, votos: e.p * validosRef[e.prov], escanos: 0 };
    if (!porProv.has(e.prov)) porProv.set(e.prov, []);
    porProv.get(e.prov).push(x);
  }
  const provincias = [];
  for (const [prov, l] of porProv) {
    const val = l.reduce((a, x) => a + x.votos, 0);
    const opt = Object.fromEntries(l.filter(x => !excluir.includes(x.cand)).map(x => [x.cand, x.votos]));
    const r = reparto(opt, escanos[prov], val, umbral, metodo);
    for (const x of l) { x.escanos = r[x.cand] || 0; provincias.push(x); }
  }
  const nac = new Map(), esc = new Map(); let tot = 0;
  for (const x of provincias) { suma(nac, x.cand, x.votos); suma(esc, x.cand, x.escanos); tot += x.votos; }
  const nacional = [...nac].map(([cand, votos]) => ({ cand, votos, p: votos / tot, escanos: esc.get(cand) }))
    .sort((a, b) => b.p - a.p);
  return { provincias, nacional };
}
