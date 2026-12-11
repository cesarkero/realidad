"""Compara pasadas del piloto de ficha (haiku v1, haiku v2, qwen) con las
mismas métricas. Solo lee. Uso:
python3 -I procesos/30_analizar/api_ficha_piloto_comparar.py"""

import csv
import json
import re

F = "data/contraste_medicion_2026-12-11/"
P = F + "ficha_piloto/"
PER = re.compile(r"\d{4}(-(0[1-9]|1[0-2])|T[1-4])?")


def leer(p):
    return [json.loads(x) for x in open(p, encoding="utf-8")]


def metricas(fs, lab):
    ok = [x for x in fs if x["ficha"]]
    per = [
        x
        for x in ok
        if x["ficha"]["periodo"] == "desconocido"
        or PER.fullmatch(x["ficha"]["periodo"])
    ]
    precisos = [
        x
        for x in ok
        if x["ficha"]["periodo"] != "desconocido"
        and PER.fullmatch(x["ficha"]["periodo"])
    ]
    a = [x for x in ok if lab.get(x["id"], {}).get("clase") == "A"]
    contr = [x for x in ok if x["muestra"] == "techo_resoluble" or x in a]
    sig = [
        x
        for x in contr
        if x["ficha"]["indicador"] != "otro"
        and x["ficha"]["tiene_valor"]
        and not x["ficha"]["cita_tercero"]
    ]
    nm = [x for x in ok if lab.get(x["id"], {}).get("clase") in ("N", "M")]
    ap = [
        x
        for x in nm
        if not x["ficha"]["tiene_valor"] or x["ficha"]["indicador"] == "otro"
    ]
    tec = [x for x in ok if x["muestra"] == "techo_resoluble"]
    return {
        "frases": len(fs),
        "pasa_comprobacion": sum(1 for x in ok if x["comprobacion"]["pasa"]),
        "periodo_valido": len(per),
        "periodo_valido_y_concreto": len(precisos),
        "A_con_indicador_distinto_de_otro": f"{sum(1 for x in a if x['ficha']['indicador'] != 'otro')}/{len(a)}",
        "recall_contrastables": f"{len(sig)}/{len(contr)}",
        "no_contrastables_apartados": f"{len(ap)}/{len(nm)}",
        "techo_indicador_igual_al_conocido": f"{sum(1 for x in tec if x['ficha']['indicador'] == x['ind_conocido'])}/{len(tec)}",
        "cita_tercero": sum(1 for x in ok if x["ficha"]["cita_tercero"]),
    }


def main():
    lab = {
        r["id"]: r
        for r in csv.DictReader(
            open(F + "triaje_cita_organismo_muestra200.csv", encoding="utf-8")
        )
    }
    runs = {
        "haiku_v1": P + "fichas_haiku.jsonl",
        "haiku_v2": P + "v2/fichas_haiku.jsonl",
        "qwen3_14b": P + "fichas_ollama.jsonl",
    }
    out = {k: metricas(leer(p), lab) for k, p in runs.items()}
    json.dump(
        out, open(P + "comparacion.json", "w"), indent=1, ensure_ascii=False
    )
    print(json.dumps(out, indent=1, ensure_ascii=False))


if __name__ == "__main__":
    main()
