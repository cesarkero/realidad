// ---------------------------------------------------------------------------
// ENCUESTAS (2026-11-24; notas/plan_encuestas.md): «D'Hondt paso a paso» de la
// nota 06 para cualquiera de las 52 provincias de 2023. Cálculo y textos en
// JavaScript puro (sin DOM, se prueba en node: procesos/90_mantener/
// encuestas_comprobar_js.mjs) con los datos de web/datos/encuestas/
// jec_2023.json (JEC, BOE-A-2023-18907). Reparto: LOREG art. 163.
// ---------------------------------------------------------------------------
import { reparto, cuotas, divisores, METODOS } from "./encuestas_modelo.js";

const N = (x, d = 1) => {
  if (x == null || isNaN(x)) return "—";
  const ent = Math.abs(x - Math.round(x)) < 1e-9;
  return x.toLocaleString("es-ES", { useGrouping: "always",
    minimumFractionDigits: ent ? 0 : d, maximumFractionDigits: ent ? 0 : d });
};
const P = (x, d = 1) => x.toLocaleString("es-ES", {
  minimumFractionDigits: d, maximumFractionDigits: d });
const esc = s => String(s).replace(/[&<>"']/g, c => ({ "&": "&amp;", "<": "&lt;",
  ">": "&gt;", '"': "&quot;", "'": "&#39;" })[c]);
const lista = (xs, y = "y") => xs.length < 2 ? xs.join("") :
  xs.slice(0, -1).join(", ") + ` ${y} ` + xs[xs.length - 1];
const umbral = 0.03;

// mínimo x ≥ 0 que cumple cond(x) (monótona), o null si ni con `tope` basta
function minimo(cond, tope) {
  if (cond(0)) return 0;
  if (!cond(tope)) return null;
  let lo = 0, hi = tope;
  while (hi - lo > 1) { const m = Math.floor((lo + hi) / 2); if (cond(m)) hi = m; else lo = m; }
  return hi;
}

export function pasoAPaso(J, prov) {
  const r = J.resumen.find(x => x.cod_prov === prov);
  const M = J.escanos_2023[prov];
  const v = J.votos, filas = [];
  for (let i = 0; i < v.prov.length; i++) if (v.prov[i] === prov)
    filas.push({ cand: v.cand[i], votos: v.votos[i], oficial: v.escanos[i] });
  const cands = filas.filter(f => f.cand !== "BLANCO");
  const blancos = r.blancos, validos = r.validos;
  const barrera = umbral * validos;
  const ok = cands.filter(c => c.votos >= barrera && c.votos > 0).sort((a, b) => b.votos - a.votos);
  const fuera = cands.filter(c => c.votos < barrera && c.votos > 0).sort((a, b) => b.votos - a.votos);
  // rondas
  const ganados = Object.fromEntries(ok.map(c => [c.cand, 0]));
  const rondas = [];
  for (let k = 1; k <= M && ok.length; k++) {
    const vig = ok.map(c => ({ cand: c.cand, v: c.votos, d: ganados[c.cand] + 1, q: c.votos / (ganados[c.cand] + 1) }))
      .sort((a, b) => b.q - a.q || b.v - a.v);
    const gana = vig[0], seg = vig[1];
    ganados[gana.cand]++;
    rondas.push({ k, vig, gana: gana.cand, q: gana.q, d: gana.d, v: gana.v,
      sigue: gana.v / (gana.d + 1), empate: !!seg && seg.q === gana.q ? seg.cand : null });
  }
  const escanos = ganados;
  const ult = rondas[rondas.length - 1] ?? null;
  // el más cercano: mejor cociente vigente de otra candidatura
  let cerca = null;
  if (ult) {
    const vig = ok.filter(c => c.cand !== ult.gana).map(c => ({ cand: c.cand, v: c.votos, d: ganados[c.cand] + 1, q: c.votos / (ganados[c.cand] + 1) }))
      .sort((a, b) => b.q - a.q || b.v - a.v);
    cerca = vig[0] ?? null;
  }
  const base = Object.fromEntries(ok.map(c => [c.cand, ganados[c.cand]]));
  const vot = Object.fromEntries(ok.map(c => [c.cand, c.votos]));
  let faltan = null, faltanQuitando = null, empateEn = null;
  if (ult && cerca) {
    const S = cerca.cand, U = ult.gana;
    const sim = (aS, quitaU, dValidos) => {
      const o = { ...vot }; o[S] += aS; o[U] -= quitaU;
      return reparto(o, M, validos + dValidos, umbral, "dhondt");
    };
    faltan = minimo(x => sim(x, 0, x)[S] > base[S], 4 * validos);
    faltanQuitando = minimo(x => { const s = sim(x, x, 0); return s[S] > base[S] && s[U] < base[U]; }, vot[U]);
    // ¿con faltan − 1 votos habría un empate de cocientes que se pierde?
    if (faltan && faltan > 0) {
      const a = (vot[S] + faltan - 1) * ult.d, b = ult.v * cerca.d;
      if (a === b) empateEn = faltan - 1;
    }
  }
  const sinEsc = ok.filter(c => ganados[c.cand] === 0);
  const votosSinEsc = d3sum(sinEsc.map(c => c.votos)) + d3sum(fuera.map(c => c.votos));
  const conEsc = d3sum(ok.filter(c => ganados[c.cand] > 0).map(c => c.votos));
  return { prov, nombre: r.provincia, M, r, validos, blancos, barrera, ok, fuera, cands,
    rondas, escanos, ult, cerca, faltan, faltanQuitando, empateEn, votosSinEsc, conEsc };
}
function d3sum(a) { return a.reduce((x, y) => x + y, 0); }

// Textos (HTML seguro: todo lo que viene de los datos pasa por esc())
export function textosPaso(D) {
  const { nombre, M, r, validos, blancos, barrera, ok, fuera, rondas, escanos, ult, cerca } = D;
  const nom = esc(nombre), b = c => `<b>${esc(c)}</b>`;
  const votosC = r.votos_candidaturas;
  const out = {};
  out.intro = `<p>${nom} repartía <b>${M} ${M === 1 ? "escaño" : "escaños"}</b>. ` +
    `Se hace en tres pasos: ver quién puede entrar (la barrera), repartir ${M === 1 ? "el escaño" : "escaño a escaño"} y contar lo que cuesta cada escaño. ` +
    `Los datos son del escrutinio general de la Junta Electoral Central (JEC, <a href="https://www.boe.es/diario_boe/txt.php?id=BOE-A-2023-18907" target="_blank" rel="noopener noreferrer">BOE-A-2023-18907</a>).</p>`;
  // 1. barrera
  const sinBl = 0.03 * votosC;
  let s1 = `<h5>1. La barrera</h5><p>Los <b>votos válidos</b> de ${nom} son ${N(validos)}: ${N(votosC)} votos a candidaturas más ${N(blancos)} en blanco. ` +
    `No incluyen los ${N(r.nulos)} nulos (${N(r.votantes)} votantes − ${N(r.nulos)} nulos = ${N(validos)}). ` +
    `El blanco cuenta como válido (LOREG, art. 96.5) pero no es una candidatura, así que no puede ganar escaño; sí sube la barrera: ` +
    `0,03 × ${N(validos)} = <b>${N(barrera, 1)} votos</b> (sin el blanco sería 0,03 × ${N(votosC)} = ${N(sinBl, 1)}). Cuanto más blanco, más votos hacen falta para llegar al 3 %.</p>`;
  const nOk = ok.length;
  s1 += `<p>${nOk === 1 ? "Solo entra una candidatura" : `Entran ${nOk} candidaturas`} (${lista(ok.map(c => esc(c.cand)))}). `;
  if (fuera.length) {
    s1 += `${fuera.length === 1 ? "Queda fuera una" : `Quedan fuera ${fuera.length}`} por no llegar a ${N(Math.ceil(barrera))}, con ${N(d3sum(fuera.map(c => c.votos)))} votos en total:</p>` +
      `<table><thead><tr><th>Candidatura</th><th style="text-align:right">Votos</th></tr></thead><tbody>${fuera.map(c => `<tr><td>${esc(c.cand)}</td><td style="text-align:right">${N(c.votos)}</td></tr>`).join("")}</tbody></table>`;
  } else s1 += `Ninguna candidatura con votos se queda por debajo de la barrera.</p>`;
  s1 += `<p>Comprobación: ${ok.map(c => N(c.votos)).join(" + ")}${fuera.length ? " + " + N(d3sum(fuera.map(c => c.votos))) : ""} + ${N(blancos)} = ${N(validos)}.</p>`;
  out.barrera = s1;
  // 2. rondas
  let s2 = `<h5>2. El reparto${M === 1 ? "" : ", escaño a escaño"}</h5>`;
  if (!ok.length) s2 += `<p>Ninguna candidatura supera la barrera.</p>`;
  else if (ok.length === 1) s2 += `<p>${b(ok[0].cand)} es la única candidatura que supera la barrera: se lleva los ${M} ${M === 1 ? "escaño" : "escaños"} sin competencia.</p>`;
  else if (M === 1) s2 += `<p>Con un solo escaño no hay reparto proporcional: D'Hondt equivale a una mayoría simple y se lo lleva la candidatura con más votos, ${b(rondas[0].gana)} (${N(rondas[0].v)} votos). Es la competencia directa: ${rondas[0].vig.slice(1).map(x => `${esc(x.cand)} ${N(x.q)}`).join(" > ")}.</p>`;
  else s2 += `<p>Cada candidatura compite con su cociente vigente: al principio, sus votos entre 1. Cuando gana un escaño, su cociente pasa a ser los votos entre (escaños ganados + 1). Gana el cociente más alto.</p>`;
  const fila = x => `<tr><td>Escaño ${x.k}</td><td>${x.vig.map(y => `${esc(y.cand)} ${N(y.q)}`).join(" &gt; ")}${x.empate ? ` <i>(empate de cocientes con ${esc(x.empate)}: gana ${esc(x.gana)} por tener más votos totales, art. 163.1.d)</i>` : ""}</td><td><b>${esc(x.gana)}</b></td><td>${N(x.v)} ÷ ${x.d + 1} = ${N(x.sigue)}</td></tr>`;
  const cab = `<thead><tr><th>Ronda</th><th>Cocientes vigentes (de mayor a menor)</th><th>Gana</th><th>Desde ahora compite con</th></tr></thead>`;
  if (ok.length > 1 && M > 1) {
    if (M > 12) {
      const corto = [...rondas.slice(0, 5), null, ...rondas.slice(-5)];
      s2 += `<table class="rondas">${cab}<tbody>${corto.map(x => x ? fila(x) : `<tr><td colspan="4" style="text-align:center">… ${M - 10} rondas más …</td></tr>`).join("")}</tbody></table>` +
        `<details><summary>Ver las ${M} rondas</summary><table class="rondas">${cab}<tbody>${rondas.map(fila).join("")}</tbody></table></details>`;
    } else s2 += `<table class="rondas">${cab}<tbody>${rondas.map(fila).join("")}</tbody></table>`;
  }
  const res = ok.filter(c => escanos[c.cand] > 0).map(c => `${esc(c.cand)} ${escanos[c.cand]}`);
  s2 += `<p>Resultado: ${lista(res)}.${M > 1 && ok.length > 1 ? " Es la misma tabla de todos los cocientes, ordenada por el orden en que se reparte:" : ""}</p>`;
  out.rondas = s2;
  // 3. último escaño
  let s3 = "";
  if (ult && cerca) {
    const dU = ult.d, qU = ult.q;
    s3 = `<h5>3. ${M === 1 ? "Cuántos votos le faltaron al segundo" : `Quién se llevó el último escaño y cuánto faltó`}</h5>`;
    s3 += `<p>El ${M === 1 ? "escaño" : "último escaño (el " + M + ".º)"} fue para ${b(ult.gana)} con un cociente de ${N(ult.v)}${dU > 1 ? ` ÷ ${dU} = ${N(qU)}` : ""}. ` +
      `${b(cerca.cand)} se quedó más cerca, con ${cerca.d > 1 ? `${N(cerca.v)} ÷ ${cerca.d} = ` : ""}${N(cerca.q)}`;
    if (D.faltan != null) {
      const f = D.faltan;
      const entero = Math.abs(qU - Math.round(qU)) < 1e-9;
      s3 += `. Para quitárselo necesitaba un cociente mayor que ${N(qU)}: <b>${N(f)} votos más</b> (${P(100 * f / validos)} puntos de los ${N(validos)} válidos)`;
      if (D.empateEn != null) s3 += `. Con ${N(D.empateEn)} votos más habría empatado a cociente, pero el empate se resuelve a favor de la candidatura con más votos en total, ${esc(ult.gana)} (LOREG, art. 163.1.d)`;
      else if (!entero && cerca.d === 1) s3 += `: no hay empate posible aquí, porque el cociente de ${esc(ult.gana)} no es un número entero`;
      s3 += `.</p>`;
      if (D.faltanQuitando != null) {
        const x = D.faltanQuitando;
        s3 += `<p>Si esos votos se los hubiera quitado ${esc(cerca.cand)} a ${esc(ult.gana)} (votantes que cambian de una a otra), harían falta menos, porque ${esc(ult.gana)} baja a la vez que ${esc(cerca.cand)} sube: bastarían <b>${N(x)} votos</b> (${P(100 * x / validos)} % de los válidos), porque cada voto que cambia de bando acerca a las dos candidaturas el doble.</p>`;
      } else s3 += `<p>Aunque ${esc(cerca.cand)} recibiera todos los votos de ${esc(ult.gana)}, el escaño no cambiaría de manos.</p>`;
    } else s3 += `.</p>`;
  } else if (ult) {
    s3 = `<h5>3. Último escaño</h5><p>${esc(ult.gana)} se lleva todos los escaños: no hay otra candidatura que pudiera quitárselos.</p>`;
  }
  out.ultimo = s3;
  // 4. coste
  const filasC = ok.map(c => `<tr><td>${esc(c.cand)}</td><td style="text-align:right">${N(c.votos)}</td><td style="text-align:right">${escanos[c.cand]}</td><td style="text-align:right">${escanos[c.cand] ? N(c.votos / escanos[c.cand]) : "sin escaño"}</td></tr>`).join("");
  const fu = fuera.length ? `<tr><td>${fuera.length === 1 ? "Una lista bajo la barrera" : `${lista([String(fuera.length)])} listas bajo la barrera`}</td><td style="text-align:right">${N(d3sum(fuera.map(c => c.votos)))}</td><td style="text-align:right">0</td><td style="text-align:right">sin escaño</td></tr>` : "";
  const sinTodo = D.votosSinEsc;
  out.coste = `<h5>4. Cuánto costó cada escaño</h5><table><thead><tr><th>Candidatura</th><th style="text-align:right">Votos</th><th style="text-align:right">Escaños</th><th style="text-align:right">Votos por escaño</th></tr></thead><tbody>${filasC}${fu}</tbody></table>` +
    (sinTodo > 0 ? `<p>Los votos que no se convirtieron en escaño son ${lista([...ok.filter(c => escanos[c.cand] === 0).map(c => esc(c.cand)), ...(fuera.length ? [fuera.length === 1 ? "la lista bajo la barrera" : `las ${fuera.length} listas bajo la barrera`] : [])])}: <b>${N(sinTodo)} votos, el ${P(100 * sinTodo / validos)} % de los válidos</b> (el ${P(100 * (sinTodo + blancos) / validos)} %, ${N(sinTodo + blancos)} votos, si se cuenta también el blanco). Con escaño quedaron ${N(D.conEsc)} votos, el ${P(100 * D.conEsc / validos)} %.</p>` :
      `<p>Todas las candidaturas con votos que superan la barrera tienen escaño; solo quedan sin escaño los ${N(blancos)} votos en blanco (${P(100 * blancos / validos)} % de los válidos).</p>`);
  return out;
}

// ---------------------------------------------------------------------------
// «El mismo porcentaje, escaños distintos»: la provincia elegida frente a otras
// donde la misma candidatura sacó un porcentaje parecido (±1 punto)
// ---------------------------------------------------------------------------
export function mismoPorcentaje(J, prov) {
  const D = pasoAPaso(J, prov), M = D.M, nom = esc(D.nombre);
  const todas = J.resumen.map(r => r.cod_prov);
  const v = J.votos, filas = {};
  for (let i = 0; i < v.prov.length; i++) if (v.cand[i] !== "BLANCO") {
    (filas[v.prov[i]] ??= []).push({ cand: v.cand[i], votos: v.votos[i], esc: v.escanos[i] });
  }
  const info = Object.fromEntries(J.resumen.map(r => [r.cod_prov, r]));
  const barrera = m => P(100 / (m + 1), 0);
  let h = `<p>Con pocos escaños, la barrera que de verdad importa no es el 3 % sino la <b>barrera efectiva</b>, cerca de 1/(M + 1), con M escaños: ` +
    [[3, "25"], [4, "20"], [5, "17"], [12, "8"]].map(([m, x]) => {
      const t = `1/${m + 1} = ${x} %${m === 1 ? "" : ` con ${m} escaños`}`;
      return m === M ? `<b style="border-bottom:2px solid currentColor">${t}</b>` : t;
    }).join(", ") + `. ` +
    `${nom} tiene ${M} ${M === 1 ? "escaño" : "escaños"}: 1/${M + 1} = ${P(100 / (M + 1), 1)} %` +
    `${M === 1 ? ", es decir, con un solo escaño lo gana quien tiene más votos, sea cual sea su porcentaje" : ""}.</p>`;
  const partes = D.ok.slice(0, 4);
  h += `<ul>`;
  for (const c of partes) {
    const pc = 100 * c.votos / D.validos, sc = D.escanos[c.cand];
    const comp = [];
    for (const q of todas) {
      if (q === prov) continue;
      const f = (filas[q] ?? []).find(x => x.cand === c.cand);
      if (!f) continue;
      const pq = 100 * f.votos / info[q].validos;
      if (Math.abs(pq - pc) <= 1) comp.push({ q, p: pq, esc: f.esc, M: J.escanos_2023[q], nombre: info[q].provincia });
    }
    // tamaños distintos: una por tamaño, repartidas de menor a mayor
    const porM = new Map();
    for (const x of comp.sort((a, b) => Math.abs(a.p - pc) - Math.abs(b.p - pc))) if (!porM.has(x.M) && x.M !== M) porM.set(x.M, x);
    let sel = [...porM.values()].sort((a, b) => a.M - b.M);
    if (sel.length > 4) sel = [0, 1, 2, 3].map(i => sel[Math.round(i * (sel.length - 1) / 3)]);
    const esc1 = (n) => n === 0 ? "ninguno" : String(n);
    h += `<li><b>${esc(c.cand)}</b> sacó un ${P(pc)} % en ${nom} (${M} ${M === 1 ? "escaño" : "escaños"}) y ` +
      `${sc === 0 ? "se quedó sin escaños" : sc === M ? `se llevó ${M === 1 ? "el escaño" : "todos los escaños"}` : `obtuvo ${sc} ${sc === 1 ? "escaño" : "escaños"}`}. ` +
      (sel.length ? `Con un porcentaje parecido: ${sel.map(x => `${P(x.p)} % en ${esc(x.nombre)} (${x.M} ${x.M === 1 ? "escaño" : "escaños"}): ${x.esc === 0 ? "se quedó sin escaños" : x.esc === 1 ? "1 escaño" : x.esc + " escaños"}`).join("; ")}.` :
        `No hay otra provincia de distinto tamaño donde sacara un porcentaje parecido (±1 punto).`) + `</li>`;
  }
  h += `</ul>`;
  return h;
}

// ---------------------------------------------------------------------------
// «Otros métodos de reparto» para la provincia elegida
// ---------------------------------------------------------------------------
const ORDEN_METODOS = ["dhondt", "sainte_lague", "sl14", "sl12", "hare", "droop"];
const COMO = { dhondt: "divisores 1, 2, 3…", sainte_lague: "divisores 1, 3, 5…",
  sl14: "1,4 · 3 · 5…", sl12: "1,2 · 3 · 5…", hare: "cuota = votos ÷ escaños",
  droop: "cuota = ⌊votos ÷ (escaños + 1)⌋ + 1" };
const NOMBRE = { dhondt: "D'Hondt", sainte_lague: "Sainte-Laguë",
  sl14: "Sainte-Laguë modificado, primer divisor 1,4",
  sl12: "Sainte-Laguë modificado, primer divisor 1,2",
  hare: "Cuota Hare y restos mayores", droop: "Cuota Droop y restos mayores" };

export function metodosProvincia(J, prov) {
  const D = pasoAPaso(J, prov), M = D.M, nom = esc(D.nombre);
  const vot = Object.fromEntries(D.ok.map(c => [c.cand, c.votos]));
  const total = D.ok.reduce((a, c) => a + c.votos, 0);
  const res = {};
  for (const m of ORDEN_METODOS) res[m] = reparto(vot, M, D.validos, umbral, m);
  const calculo = m => {
    if (m === "hare" || m === "droop") {
      const C = cuotas(vot, M, D.validos, umbral, m);
      const ext = C.filas.filter(f => f.extra), ent = C.filas.reduce((a, f) => a + f.enteros, 0);
      const resto = [...C.filas].sort((a, b) => b.resto - a.resto || b.v - a.v);
      const prox = resto.find(f => !f.extra);
      return `cuota ${N(C.cuota, 2)}; escaños enteros: ${ent}` +
        (M - ent > 0 ? `; ${M - ent === 1 ? "el escaño restante, por resto mayor" : `los ${M - ent} restantes, por restos mayores`}: ${ext.sort((a, b) => b.resto - a.resto).map(f => `${esc(f.c)} ${P(f.resto, 3)}`).join(", ")}${prox ? ` (${esc(prox.c)} queda a ${P(ext.length ? Math.min(...ext.map(f => f.resto)) - prox.resto : 0, 3)})` : ""}` : "; todos salen enteros");
    }
    const dv = divisores(m, M + 1), q = [];
    for (const c of D.ok) for (let k = 0; k <= M; k++) q.push({ c: c.cand, q: c.votos / dv[k], v: c.votos });
    q.sort((a, b) => b.q - a.q || b.v - a.v);
    const f = x => `${esc(x.c)} ${N(x.q)}`;
    if (M <= 6) return q.slice(0, M).map(f).join(" · ") + " | " + q.slice(M, M + 1).map(f).join("");
    return "… " + q.slice(M - 3, M).map(f).join(" · ") + " | " + q.slice(M, M + 2).map(f).join(" · ");
  };
  const cab = D.ok.map(c => `<th style="text-align:right">${esc(c.cand)}</th>`).join("");
  const fila = m => `<tr><td>${NOMBRE[m]}${m === "dhondt" ? " <small>(sistema actual)</small>" : ""}</td><td>${COMO[m]}</td><td>${calculo(m)}</td>` +
    D.ok.map(c => { const d = res[m][c.cand] - res.dhondt[c.cand]; return `<td style="text-align:right;white-space:nowrap"><b>${res[m][c.cand]}</b>${m !== "dhondt" && d ? ` <small>${d > 0 ? "+" : "−"}${Math.abs(d)}</small>` : ""}</td>`; }).join("") + `</tr>`;
  // resumen de diferencias
  const dif = m => D.ok.filter(c => res[m][c.cand] !== res.dhondt[c.cand]).map(c => ({ c: c.cand, d: res[m][c.cand] - res.dhondt[c.cand] }));
  const frase = ORDEN_METODOS.slice(1).map(m => {
    const d = dif(m);
    return d.length ? `con ${NOMBRE[m].replace(", primer divisor", " (primer divisor").replace(/(1,[24])$/, "$1)")} ${lista(d.map(x => `${esc(x.c)} ${x.d > 0 ? "+" : "−"}${Math.abs(x.d)}`))}` : null;
  }).filter(Boolean);
  const igual = ORDEN_METODOS.slice(1).filter(m => !dif(m).length).map(m => NOMBRE[m].replace(", primer divisor", " (primer divisor").replace(/(1,[24])$/, "$1)"));
  let txt = `<p>${nom} reparte ${M} ${M === 1 ? "escaño" : "escaños"} entre ${D.ok.length === 1 ? "una candidatura" : `${D.ok.length} candidaturas`} con ${N(total)} votos (las que superan la barrera). `;
  if (D.ok.length === 1) txt += `Con una sola candidatura todos los métodos dan lo mismo.</p>`;
  else if (!frase.length) txt += `Todos los métodos dan aquí el mismo reparto que D'Hondt.</p>`;
  else txt += `Frente a D'Hondt: ${frase.length > 1 ? frase.slice(0, -1).join("; ") + "; y " + frase[frase.length - 1] : frase[0]}.${igual.length ? ` No cambian el reparto: ${lista(igual)}.` : ""}</p>`;
  // cuota Hare con todos los válidos
  if (M > 1 && D.ok.length > 1) {
    const q = D.validos / M, ent = {}, rest = [];
    for (const c of D.ok) { ent[c.cand] = Math.floor(c.votos / q); rest.push({ c: c.cand, r: c.votos / q - ent[c.cand], v: c.votos }); }
    let falt = M - Object.values(ent).reduce((a, b) => a + b, 0);
    rest.sort((a, b) => b.r - a.r || b.v - a.v).slice(0, Math.max(0, falt)).forEach(x => { ent[x.c]++; });
    const dist = D.ok.filter(c => ent[c.cand] !== res.hare[c.cand]);
    if (dist.length) txt += `<p>Con Hare importa con qué votos se calcule la cuota: la tabla usa los de las candidaturas que superan la barrera (${N(total)}); si se usaran todos los votos válidos (${N(D.validos)}, con el blanco y las listas pequeñas), saldría ${lista(D.ok.filter(c => ent[c.cand] > 0).map(c => `${esc(c.cand)} ${ent[c.cand]}`))}. Es un detalle que cada ley fija y que cambia el resultado.</p>`;
  }
  return `<div style="overflow-x:auto"><table class="rondas" style="min-width:560px"><thead><tr><th>Método</th><th>Cómo reparte</th><th>Cálculo en ${nom}</th>${cab}</tr></thead><tbody>${ORDEN_METODOS.map(fila).join("")}</tbody></table></div>` + txt;
}
