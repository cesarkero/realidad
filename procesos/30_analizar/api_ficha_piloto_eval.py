"""Evalúa el piloto de ficha (2026-12-11): fichas_<modo>.jsonl frente a las
etiquetas de la muestra y tres reglas de ensayo (SMI, afiliación, IPC) que
reciben la ficha en vez del texto. Solo lee; escribe resumen y CSV en --dir.
Uso: python3 -I procesos/30_analizar/api_ficha_piloto_eval.py --dir <dir>"""

import argparse
import csv
import json
import os
import sqlite3
import statistics

DB = "data/realidad.sqlite"
M = "data/contraste_medicion_2026-12-11/"


def leer(p):
    return (
        [json.loads(x) for x in open(p, encoding="utf-8")]
        if os.path.exists(p)
        else []
    )


def smi_serie():
    return {
        int(r["anio"]): float(r["euros_mes"])
        for r in csv.DictReader(
            open("modelo/contraste/smi_boe.csv", encoding="utf-8")
        )
    }


def afi_serie(d):
    return {
        r["mes"]: float(r["afiliados"])
        for r in csv.DictReader(open(d + "/serie_afiliacion.csv"))
    }


def ipc_serie():
    ruta = "fuentes/ACERVO/INE/94492935e6399e58d7ff96c7f53deb0d.csv"
    out = {}
    for r in csv.DictReader(open(ruta, encoding="utf-8-sig"), delimiter=";"):
        if (
            r["Tipo de dato"] == "Variación anual"
            and r["General y Grupos ECOICOP ver.2"] == "Índice general"
        ):
            a, m = r["Periodo"].split("M")
            if r["Total"]:
                out[f"{a}-{m}"] = float(r["Total"].replace(",", "."))
    return out


def regla_ficha(f, fila, S):
    """Veredicto de una regla que recibe la ficha (no el texto). None si no
    la toca."""
    if not f or not f.get("tiene_valor") or f.get("cita_tercero"):
        return None
    if f["subtipo"] in ("prevision", "propuesta", "objetivo"):
        return None
    ind, v, per = f["indicador"], f["valor_num"], f.get("periodo", "")
    y = int(per[:4]) if per[:4].isdigit() else int(fila["fecha"][:4])
    if ind == "salario mínimo":
        smi = S["smi"]
        if (
            f["unidad"].startswith("euro")
            and f["subtipo"] == "total"
            and 500 < v < 2000
            and y in smi
        ):
            tol = 25 if v % 50 == 0 else 1
            if abs(v - smi[y]) <= tol:
                return "coincide"
            return (
                "no_coincide"
                if abs(v - smi[y]) / smi[y] >= 0.03 and v % 50
                else None
            )
        if (
            f["unidad"] == "porcentaje"
            and f["subtipo"] in ("variacion", "total")
            and y - 1 in smi
            and y in smi
        ):
            yoy = 100 * (smi[y] / smi[y - 1] - 1)
            return "coincide" if abs(yoy - v) <= 0.5 else None
        return None
    if ind == "afiliación a la Seguridad Social":
        if f["subtipo"] != "total" or v < 17e6 or f["ambito_tipo"] != "espana":
            return None
        mes = per if len(per) == 7 else None
        if not mes:
            return None
        s = S["afi"].get(mes)
        if s is None:
            return None
        return (
            "coincide"
            if abs(v - s) / s <= 0.01
            else ("no_coincide" if abs(v - s) / s > 0.03 else None)
        )
    if ind == "IPC e inflación":
        if (
            f["subtipo"] != "tasa"
            or f["unidad"] != "porcentaje"
            or f["ambito_tipo"] != "espana"
            or len(per) != 7
        ):
            return None
        s = S["ipc"].get(per)
        if s is None:
            return None
        return (
            "coincide"
            if abs(v - s) <= 0.15
            else ("no_coincide" if abs(v - s) > 0.4 else None)
        )
    return None


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--dir", required=True)
    a = ap.parse_args()
    lab = {
        r["id"]: r
        for r in csv.DictReader(
            open(M + "triaje_cita_organismo_muestra200.csv", encoding="utf-8")
        )
    }
    con = sqlite3.connect(f"file:{DB}?mode=ro", uri=True)
    est = {
        i: (e, p)
        for i, e, p in con.execute(
            "SELECT id, estado, contrastado_por FROM afirmacion"
        )
    }
    S = {"smi": smi_serie(), "afi": afi_serie(a.dir), "ipc": ipc_serie()}
    res = {}
    for modo in ("haiku", "ollama"):
        fs = leer(f"{a.dir}/fichas_{modo}.jsonl")
        if not fs:
            continue
        n = len(fs)
        ok = [x for x in fs if x["ficha"]]
        pasa = [x for x in ok if x["comprobacion"]["pasa"]]
        contr = [
            x
            for x in ok
            if x["muestra"] == "techo_resoluble"
            or lab.get(x["id"], {}).get("clase") == "A"
        ]
        recall = [
            x
            for x in contr
            if x["ficha"]["indicador"] != "otro"
            and x["ficha"]["tiene_valor"]
            and not x["ficha"]["cita_tercero"]
        ]
        # indicador acertado donde se conoce (techo_resoluble)
        tec = [x for x in ok if x["muestra"] == "techo_resoluble"]
        ind_ok = [
            x for x in tec if x["ficha"]["indicador"] == x["ind_conocido"]
        ]
        a_lab = [x for x in ok if lab.get(x["id"], {}).get("clase") == "A"]
        otros = [
            x for x in ok if lab.get(x["id"], {}).get("clase") in ("N", "M")
        ]
        cita = [x for x in ok if x["ficha"]["cita_tercero"]]
        reg = []
        for x in ok:
            v = regla_ficha(x["ficha"], x, S)
            if v:
                e, p = est.get(x["id"], ("?", ""))
                reg.append(
                    (
                        x["id"],
                        v,
                        e,
                        p,
                        x["ficha"]["indicador"],
                        x["ficha"]["valor_num"],
                        x["ficha"]["periodo"],
                        x["literal"][:140],
                    )
                )
        with open(
            f"{a.dir}/regla_con_ficha_{modo}.csv",
            "w",
            newline="",
            encoding="utf-8",
        ) as fh:
            w = csv.writer(fh)
            w.writerow(
                [
                    "id",
                    "veredicto_regla_con_ficha",
                    "estado_actual",
                    "por",
                    "indicador",
                    "valor",
                    "periodo",
                    "literal",
                ]
            )
            w.writerows(reg)
        res[modo] = {
            "frases": n,
            "con_ficha_valida_json": len(ok),
            "pasa_comprobacion": len(pasa),
            "contrastables_(A+techo)": len(contr),
            "contrastables_que_siguen_(indicador!=otro,valor,no_cita)": len(
                recall
            ),
            "techo_indicador_igual_al_conocido": f"{len(ind_ok)}/{len(tec)}",
            "A_con_indicador!=otro": f"{sum(1 for x in a_lab if x['ficha']['indicador'] != 'otro')}/{len(a_lab)}",
            "N_M_con_tiene_valor_false_o_otro": f"{sum(1 for x in otros if (not x['ficha']['tiene_valor']) or x['ficha']['indicador'] == 'otro')}/{len(otros)}",
            "cita_tercero_true": len(cita),
            "regla_con_ficha_resuelve": len(reg),
            "  de ellas hoy pendientes": sum(
                1 for r in reg if r[2] == "pendiente"
            ),
            "  ya resueltas por regla de texto": sum(
                1 for r in reg if r[2] != "pendiente"
            ),
        }
    json.dump(
        res,
        open(f"{a.dir}/resumen_piloto.json", "w"),
        ensure_ascii=False,
        indent=1,
    )
    print(json.dumps(res, ensure_ascii=False, indent=1))


if __name__ == "__main__":
    main()
