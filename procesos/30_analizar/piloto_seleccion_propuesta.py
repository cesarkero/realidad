"""Propuesta de filas de `afirmacion` a partir del resolutor v3 (piloto de
selección, 2026-12-13). Solo lee CSV/JSONL; NO escribe en la base.
Uso: python3 -I piloto_seleccion_propuesta.py <dir> <sufijo>
  lee <dir>/resolutor_v3{,_relajado}_<sufijo>.csv y fichas_<sufijo>.jsonl
  escribe <dir>/propuesta_filas_<sufijo>.csv
"""

import csv
import json
import sys

d, suf = sys.argv[1], sys.argv[2]
CLAVE = {
    "smi": "boe_smi", "afi": "seg_afiliacion", "ipc": "ine_ipc",
    "paro": "ine_epa", "temp": "ine_epa", "ipv_general": "ine_ipv",
    "ipv_nueva": "ine_ipv", "ipv_usada": "ine_ipv", "alquiler": "ine_ipva",
    "deuda": "eurostat_deuda_deficit", "deficit_a": "eurostat_deuda_deficit",
    "padron": "ine_padron", "renov": "ree_generacion",
    "nuclear": "ree_generacion", "pib": "eurostat_crecimiento_pib",
    "recaud": "aeat_recaudacion", "pensionistas": "seg_pensiones",
}
lit = {}
for fn in sys.argv[3:]:
    for l in open(fn, encoding="utf-8"):
        z = json.loads(l)
        lit[z["id"]] = z["literal"]
out = []
for modo, fn in (("estricto", "resolutor_v3_%s.csv"),
                 ("relajado", "resolutor_v3_relajado_%s.csv")):
    for r in csv.DictReader(open(f"{d}/{fn % suf}", encoding="utf-8")):
        if r["estado"] in ("", "NA") and r["desacuerdo"] != "TRUE":
            continue
        if modo == "relajado" and r["supuestos"] == "":
            continue  # ya está en estricto
        bloq = r["desacuerdo"] == "TRUE"
        porque = r["motivo"].strip()
        if r["supuestos"]:
            porque += " Supuesto: " + r["supuestos"] + "."
        out.append({
            "afirmacion_id": r["id"],
            "estado_propuesto": "no_comprobable_pendiente_revision"
            if bloq else r["estado"],
            "emitible": "no (desacuerdo: no_coincide bloqueado)"
            if bloq else ("si" if modo == "estricto" else "solo_si_se_acepta_el_periodo_supuesto"),
            "modo": modo,
            "contrastado_por": "regla:ficha-generica-v1",
            "serie_clave": CLAVE.get(r["serie"], r["serie"]),
            "periodo": r["periodo"],
            "valor_oficial": r["oficial"],
            "valor_dicho": r["dicho"],
            "documento_id": r["doc"],
            "nota_contraste": (
                f"Contraste por ficha (regla:ficha-generica-v1, sin verificar"
                f" por una persona): {porque}"),
            "literal": lit.get(r["id"], "")[:300],
        })
w = csv.DictWriter(open(f"{d}/propuesta_filas_{suf}.csv", "w", newline="",
                        encoding="utf-8"), fieldnames=list(out[0]))
w.writeheader()
w.writerows(out)
print(len(out), "filas")
