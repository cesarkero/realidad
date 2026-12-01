// ENCUESTAS (2026-11-24; notas/plan_encuestas.md). Viene de RCIS
// (procesos/30_comprobar_js.mjs). Comprueba que web/js/encuestas_modelo.js
// reproduce la estimación de R guardada en cis_3584_modelo.json (referencia_r)
// y que el reparto de 2023 (jec_2023.json) da los escaños oficiales.
// Uso (desde la raíz): node procesos/90_mantener/encuestas_comprobar_js.mjs
// Lo llama tests/testthat/test-encuestas.R.
import { readFileSync, writeFileSync, mkdtempSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
// El módulo de la web es un .js ES sin package.json "type": se copia a un
// .mjs temporal (idéntico) para que Node lo cargue como módulo.
const tmp = join(mkdtempSync(join(tmpdir(), "enc-js-")), "encuestas_modelo.mjs");
writeFileSync(tmp, readFileSync(new URL("../../web/js/encuestas_modelo.js", import.meta.url)));
const { filas, estimar, proyectar, reparto, gallagher, PARAMS_DEFECTO } = await import(tmp);

const dir = new URL("../../web/datos/encuestas/", import.meta.url);
const M = JSON.parse(readFileSync(new URL("cis_3584_modelo.json", dir)));
const t0 = Date.now();
const r = proyectar(estimar(filas(M.cubo), M.objetivo, PARAMS_DEFECTO).est, M.escanos, M.validos_ref);
const ms = Date.now() - t0;
let ok = true;
for (const ref of M.referencia_r) {
  const js = r.nacional.find(d => d.cand === ref.cand);
  const dp = Math.abs((js?.p ?? 0) - ref.p), de = (js?.escanos ?? 0) - ref.escanos;
  // la referencia de R se guarda con 6 decimales
  if (dp > 1e-6 || de !== 0) { ok = false; console.log("DIFERENCIA", ref.cand, ref.p, js?.p, ref.escanos, js?.escanos); }
}
// resultado oficial de 2023: D'Hondt con los votos de la JEC = escaños proclamados
const J = JSON.parse(readFileSync(new URL("jec_2023.json", dir)));
const n = J.votos.prov.length, val = {}, est = [], oficial = {};
for (let i = 0; i < n; i++) val[J.votos.prov[i]] = (val[J.votos.prov[i]] ?? 0) + J.votos.votos[i];
for (let i = 0; i < n; i++) {
  est.push({ prov: J.votos.prov[i], cand: J.votos.cand[i], p: J.votos.votos[i] / val[J.votos.prov[i]] });
  oficial[J.votos.cand[i]] = (oficial[J.votos.cand[i]] ?? 0) + J.votos.escanos[i];
}
const j = proyectar(est, J.escanos_2023, val, 0.03, ["BLANCO"]);
for (const d of j.nacional) if (d.cand !== "BLANCO" && d.escanos !== (oficial[d.cand] ?? 0)) { ok = false; console.log("JEC 2023", d.cand, d.escanos, oficial[d.cand]); }
// otros métodos (2026-11-24): Cáceres 2023 calculado a mano y R = JS por método
const cac = { PSOE: 91692, PP: 89633, VOX: 32076, SUMAR: 16354, BQEX: 1922, "Somos Cc": 963, PACMA: 814, FO: 316, "PUM+J": 249, "RECORTES CERO": 111 };
const mano = { dhondt: [2, 2, 0, 0], sainte_lague: [2, 1, 1, 0], sl14: [2, 2, 0, 0], sl12: [2, 2, 0, 0], hare: [2, 2, 0, 0], droop: [2, 2, 0, 0] };
for (const [m, e] of Object.entries(mano)) {
  const r = reparto(cac, 4, 235851, 0.03, m);
  if ([r.PSOE, r.PP, r.VOX, r.SUMAR].join() !== e.join()) { ok = false; console.log("CÁCERES", m, r); }
}
const RM = JSON.parse(readFileSync(new URL("reparto_2023.json", dir)));
for (const m of Object.keys(RM.metodos)) {
  const jm = proyectar(est, J.escanos_2023, val, 0.03, ["BLANCO"], m);
  const nacJs = new Map(jm.nacional.map(d => [d.cand, d.escanos]));
  for (let i = 0; i < RM.filas.cand.length; i++) {
    if (RM.filas.escenario[i] !== m || RM.filas.cand[i] === "RESTO") continue;
    if ((nacJs.get(RM.filas.cand[i]) ?? 0) !== RM.filas.escanos[i]) { ok = false; console.log("MÉTODO", m, RM.filas.cand[i], nacJs.get(RM.filas.cand[i]), RM.filas.escanos[i]); }
  }
  const idx = RM.filas.escenario.map((e, i) => e === m ? i : -1).filter(i => i >= 0);
}
// «D'Hondt paso a paso» de la nota 06: las 52 provincias de 2023
import { pasoAPaso, textosPaso } from "../../web/js/encuestas_dhondt_paso.js";
for (const r of J.resumen) {
  const D = pasoAPaso(J, r.cod_prov); textosPaso(D);
  for (let i = 0; i < J.votos.prov.length; i++) {
    if (J.votos.prov[i] !== r.cod_prov || J.votos.cand[i] === "BLANCO") continue;
    if ((D.escanos[J.votos.cand[i]] ?? 0) !== J.votos.escanos[i]) { ok = false; console.log("PASO", r.cod_prov, J.votos.cand[i]); }
  }
}
const cacP = pasoAPaso(J, "10");
if (cacP.faltan !== 12741 || cacP.faltanQuitando !== 8494) { ok = false; console.log("CÁCERES faltan", cacP.faltan, cacP.faltanQuitando); }
console.log(ok ? `OK: R y JS coinciden en ${M.referencia_r.length} candidaturas (${ms} ms en JS); 2023 = escaños oficiales` : "FALLO");
process.exit(ok ? 0 : 1);
