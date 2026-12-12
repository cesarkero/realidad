"""Piloto de promesas con Haiku (2026-12-12): por promesa de programa, dice si
es medible (exacta / equivalente / no), el acto o norma esperado y terminos
de busqueda. Solo textos publicos de programas. No escribe en la base.

Uso: --dir <salida> [--estimar] [--tope USD]
Por procesos/90_mantener/api_lanzar.sh (exige --tope). Salida:
<dir>/promesas_haiku.jsonl
"""

import argparse
import csv
import json
import os
import sys
import time

MUESTRA = "data/promesas/muestra_medibilidad_2026-12-11.csv"
TAM = 10
PRECIO = (0.10, 0.50)  # Haiku 5.5, USD por millon (entrada, salida)
CHARS_TOKEN = 3.3
SIS = """Eres analista de programas electorales de Espana. Por cada PROMESA \
(frase de un programa, con partido y legislatura) decides si se puede \
comprobar con un acto publicado en el BOE o en el Consejo de Ministros:
- medible: "exacta" si nombra una norma o acto concreto (p. ej. reformar el \
Codigo Penal); "equivalente" si describe una medida que se materializaria en \
una norma o acuerdo sin nombrarlo; "no" si es un verbo de esfuerzo, un \
objetivo vago, un fragmento incompleto o no hay acto verificable.
- acto: el acto o norma esperado (nombre y, si lo sabes, rango y ano; ejemplo \
"Ley Organica de reforma del Codigo Penal, 2015"); "" si medible es "no".
- terminos: 3 a 6 terminos de busqueda en castellano, tal como figurarian en \
el titulo oficial de la disposicion ("por la que se regula...", "real decreto \
por el que se crea..."); [] si "no".
Responde solo con el JSON pedido."""
ESQ = {
    "type": "object",
    "additionalProperties": False,
    "required": ["resultados"],
    "properties": {
        "resultados": {
            "type": "array",
            "items": {
                "type": "object",
                "additionalProperties": False,
                "required": ["id", "medible", "acto", "terminos"],
                "properties": {
                    "id": {"type": "string"},
                    "medible": {
                        "type": "string",
                        "enum": ["exacta", "equivalente", "no"],
                    },
                    "acto": {"type": "string"},
                    "terminos": {"type": "array", "items": {"type": "string"}},
                },
            },
        }
    },
}


def bloque(r):
    return (
        f"### id: {r['id']}\nPartido: {r['siglas']} · legislatura "
        f"{r['legislatura']}\nPROMESA: {r['frase'][:600]}\n"
    )


def llamar(client, lote):
    r = client.messages.create(
        model="claude-haiku-5-5",
        max_tokens=8000,
        system=[
            {
                "type": "text",
                "text": SIS,
                "cache_control": {"type": "ephemeral"},
            }
        ],
        messages=[{"role": "user", "content": "\n".join(map(bloque, lote))}],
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
    ap.add_argument("--dir", required=True)
    ap.add_argument("--estimar", action="store_true")
    ap.add_argument("--tope", type=float)
    a = ap.parse_args()
    rows = list(csv.DictReader(open(MUESTRA, encoding="utf-8")))
    ent = sum(len(bloque(r)) for r in rows) / CHARS_TOKEN + len(SIS) / 3
    out_tok = len(rows) * 90
    usd = (ent * PRECIO[0] + out_tok * PRECIO[1]) / 1e6
    print(
        f"{len(rows)} promesas · ~{int(ent):,} tok entrada · "
        f"~{out_tok:,} salida · ~{usd:.4f} USD"
    )
    if a.estimar:
        return
    if a.tope is None or usd > a.tope:
        sys.exit(f"ABORTADO: previsto {usd:.4f} USD > tope {a.tope}")
    if not os.environ.get("ANTHROPIC_API_KEY"):
        sys.exit("Falta ANTHROPIC_API_KEY: lanza con api_lanzar.sh")
    import anthropic

    client = anthropic.Anthropic(max_retries=6)
    os.makedirs(a.dir, exist_ok=True)
    fs = os.path.join(a.dir, "promesas_haiku.jsonl")
    hecho = set()
    if os.path.exists(fs):
        hecho = {json.loads(x)["id"] for x in open(fs, encoding="utf-8")}
    pend = [r for r in rows if r["id"] not in hecho]
    gasto, t0 = 0.0, time.time()
    with open(fs, "a", encoding="utf-8") as fo:
        for i in range(0, len(pend), TAM):
            lote = pend[i : i + TAM]
            res, e, o = llamar(client, lote)
            gasto += (e * PRECIO[0] + o * PRECIO[1]) / 1e6
            por = {x["id"]: x for x in res.get("resultados", [])}
            for r in lote:
                fo.write(
                    json.dumps(
                        {
                            "id": r["id"],
                            "haiku": por.get(r["id"]),
                            "autor": "asistente:claude (haiku-5-5, piloto, sin "
                            "verificar)",
                        },
                        ensure_ascii=False,
                    )
                    + "\n"
                )
            fo.flush()
            if gasto > a.tope:
                sys.exit(f"ABORTADO: gasto {gasto:.4f} > tope")
    seg = time.time() - t0
    print(f"TOTAL {gasto:.4f} USD · {len(pend)} promesas en {seg:.0f} s")


if __name__ == "__main__":
    main()
