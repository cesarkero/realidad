"""Compara juez_<modelo>.jsonl con referencia.csv y candidatas.json.
Uso: python3 -I procesos/30_analizar/promesas_juez_eval.py <dir> [-v]
"""

import csv
import json
import sys
from pathlib import Path

GRUPO = {
    "cumplida": "cumple",
    "parcial": "cumple",
    "incumplida": "incumple",
    "incumplida_ausencia": "incumple",
    "no_comprobable": "nc",
}


def main():
    d = Path(sys.argv[1])
    ref = list(
        csv.DictReader((d / "referencia.csv").read_text("utf-8").splitlines())
    )
    cand = json.loads((d / "candidatas.json").read_text("utf-8"))
    for m in ("haiku", "sonnet"):
        js = {}
        for x in (d / f"juez_{m}.jsonl").read_text("utf-8").split("\n"):
            if x:
                j = json.loads(x)
                js[j["id"]] = j
        ex = gr = exu = gru = pr = npr = 0
        usd = sum(j["usd"] for j in js.values())
        for r in ref:
            j = js[r["id"]]
            v = j["juez"]["veredicto"]
            u = r["origen"] == "usuario"
            e = v == r["veredicto_ref"]
            g = GRUPO[v] == GRUPO[r["veredicto_ref"]]
            ex += e
            gr += g
            exu += e and u
            gru += g and u
            if r["pruebas_ref"]:
                npr += 1
                ids = {c["id"]: c["ref"] for c in cand[r["id"]]}
                ok = ids.get(j["juez"]["prueba"]) in r["pruebas_ref"].split(";")
                pr += ok
            if "-v" in sys.argv:
                print(
                    m,
                    r["n"],
                    r["origen"][:3],
                    r["veredicto_ref"],
                    "|",
                    v,
                    "|",
                    j["juez"]["prueba"],
                    "OK" if e else "--",
                    "|",
                    j["juez"]["porque"][:110],
                )
        print(
            f"{m}: exacto {ex}/24 · agrupado {gr}/24 · usuario exacto {exu}/6"
            f" agrupado {gru}/6 · prueba {pr}/{npr} · {usd:.4f} USD"
        )


if __name__ == "__main__":
    main()
