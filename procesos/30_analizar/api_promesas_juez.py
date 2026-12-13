"""Juez de promesas por API (calibracion 2026-12-12): dada una promesa y sus
candidatas (BOE, Consejo de Ministros, Congreso; salida de
promesas_candidatas_local.py), da veredicto, prueba elegida y un «porque».
Solo textos publicos. No escribe en la base.

Uso: --modelo haiku|sonnet --cand <candidatas.json> --ref <referencia.csv> \
--dir <salida> [--estimar] [--tope USD]
Por procesos/90_mantener/api_lanzar.sh (exige --tope). Salida:
<dir>/juez_<modelo>.jsonl (uno por promesa, con gasto).
"""

import argparse
import csv
import json
import os
import sys
from pathlib import Path

MODELOS = {"haiku": "claude-haiku-5-5", "sonnet": "claude-sonnet-5-5"}
PRECIO = {"haiku": (0.10, 0.50), "sonnet": (2.0, 10.0)}  # USD/millon e/s
CHARS_TOKEN = 3.3
SIS = """Eres analista de cumplimiento de programas electorales de España. \
Recibes una PROMESA del PSOE (programa de 2023, Gobierno del 17-11-2023 al \
06-10-2026) y CANDIDATAS: actos del BOE, referencias del Consejo de Ministros \
(CM) e iniciativas del Congreso (XV Legislatura) con su estado. Las \
candidatas las ha buscado un recuperador automático por parecido de texto: \
pueden ser irrelevantes. Decide:
- veredicto:
  cumplida: un acto del periodo materializa lo prometido (norma, plan, \
organismo creado o puesto en marcha).
  parcial: hay actos del periodo que cumplen solo una parte o algo \
equivalente más limitado.
  incumplida: hay un acto del periodo, pero no llegó a materializarse: \
proyecto de ley caducado o retirado, decreto-ley derogado, anteproyecto sin \
aprobar, o se aprobó otra cosa que no es lo prometido.
  incumplida_ausencia: la promesa es comprobable y nombra un acto concreto \
(ley, plan, organismo, centro) y NO hay ninguna candidata pertinente en BOE, \
CM ni Congreso.
  no_comprobable: la promesa es un verbo de esfuerzo, un objetivo sin cifra \
ni línea de base, una gestión exterior o ningún acto verificable la \
satisfaría; no se puede decir que se cumpla ni que no.
- Un acto con fecha fuera del periodo de Gobierno (marcado FUERA) no cuenta \
como prueba de cumplimiento.
- Un proyecto de ley «Caducado» o «Retirado» no es cumplimiento. Una \
iniciativa «Aprobado» o una norma publicada en el BOE sí lo es.
- Copiar el nombre no basta: el acto debe ser lo prometido.
- prueba: id de la candidata que más pesa en tu veredicto (p. ej. "B3", \
"M8", "P15"); "" si el veredicto es incumplida_ausencia o no_comprobable o \
si ninguna candidata es pertinente.
- porque: una o dos frases, citando la prueba y su fecha o estado.
Responde solo con el JSON pedido."""
ESQ = {
    "type": "object",
    "additionalProperties": False,
    "required": ["veredicto", "prueba", "porque"],
    "properties": {
        "veredicto": {
            "type": "string",
            "enum": [
                "cumplida",
                "parcial",
                "incumplida",
                "incumplida_ausencia",
                "no_comprobable",
            ],
        },
        "prueba": {"type": "string"},
        "porque": {"type": "string"},
    },
}


def mensaje(r, cands):
    ls = [f"PROMESA: {r['frase'][:700]}", "CANDIDATAS:"]
    for c in cands:
        ls.append(
            f"[{c['id']}] {c['src']} {c['fecha']}"
            + (" FUERA DEL PERIODO" if c["fuera"] else "")
            + (f" · {c['estado']}" if c["estado"] else "")
            + f" · {c['texto'][:240]}"
        )
    return "\n".join(ls)


def llamar(client, modelo, msg):
    r = client.messages.create(
        model=MODELOS[modelo],
        max_tokens=1500,
        system=[
            {
                "type": "text",
                "text": SIS,
                "cache_control": {"type": "ephemeral"},
            }
        ],
        messages=[{"role": "user", "content": msg}],
        output_config={
            "effort": "low",
            "format": {"type": "json_schema", "schema": ESQ},
        },
    )
    txt = next((x.text for x in r.content if x.type == "text"), "{}")
    u = r.usage
    ent = (
        (u.input_tokens or 0)
        + (u.cache_creation_input_tokens or 0) * 1.25
        + (u.cache_read_input_tokens or 0) * 0.1
    )
    return json.loads(txt), ent, u.output_tokens or 0


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--modelo", choices=MODELOS, required=True)
    ap.add_argument("--cand", required=True)
    ap.add_argument("--ref", required=True)
    ap.add_argument("--dir", required=True)
    ap.add_argument("--estimar", action="store_true")
    ap.add_argument("--tope", type=float)
    a = ap.parse_args()
    rows = list(csv.DictReader(Path(a.ref).read_text("utf-8").splitlines()))
    cand = json.loads(Path(a.cand).read_text("utf-8"))
    msgs = {r["id"]: mensaje(r, cand[r["id"]]) for r in rows}
    p = PRECIO[a.modelo]
    ent = sum(len(m) for m in msgs.values()) / CHARS_TOKEN
    ent += len(rows) * len(SIS) / 3
    salida = len(rows) * 150
    usd = (ent * p[0] + salida * p[1]) / 1e6
    print(
        f"{a.modelo}: {len(rows)} promesas · ~{int(ent):,} tok entrada · "
        f"~{salida:,} salida · ~{usd:.4f} USD"
    )
    if a.estimar:
        return
    if a.tope is None or usd > a.tope:
        sys.exit(f"ABORTADO: previsto {usd:.4f} USD > tope {a.tope}")
    if not os.environ.get("ANTHROPIC_API_KEY"):
        sys.exit("Falta ANTHROPIC_API_KEY: lanza con api_lanzar.sh")
    import anthropic

    client = anthropic.Anthropic(max_retries=6)
    d = Path(a.dir)
    d.mkdir(parents=True, exist_ok=True)
    fs = d / f"juez_{a.modelo}.jsonl"
    hecho = set()
    if fs.exists():
        hecho = {
            json.loads(x)["id"] for x in fs.read_text("utf-8").split("\n") if x
        }
    gasto = 0.0
    with fs.open("a", encoding="utf-8") as fo:
        for r in rows:
            if r["id"] in hecho:
                continue
            res, e, o = llamar(client, a.modelo, msgs[r["id"]])
            g = (e * p[0] + o * p[1]) / 1e6
            gasto += g
            fo.write(
                json.dumps(
                    {
                        "id": r["id"],
                        "juez": res,
                        "usd": g,
                        "tok_ent": e,
                        "tok_sal": o,
                        "autor": f"asistente:claude ({MODELOS[a.modelo]}, "
                        "calibracion, sin verificar)",
                    },
                    ensure_ascii=False,
                )
                + "\n"
            )
            fo.flush()
            if gasto > a.tope:
                sys.exit(f"ABORTADO: gasto {gasto:.4f} > tope")
    print(f"TOTAL {gasto:.4f} USD · {len(rows)} promesas")


if __name__ == "__main__":
    main()
