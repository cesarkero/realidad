"""Cobertura por candidata (2026-12-12): para cada promesa, una llamada;
el modelo dice por candidata si el acto cubre lo prometido (total, parte
explicita, afin, ninguna) con una frase y una cita. El veredicto NO lo da el
modelo: lo pone regla:promesa-veredicto-v1 (R/promesas_veredicto.R).
Solo textos publicos. No escribe en la base.
Uso: --modelo haiku|sonnet --cand <candidatas.json> --ref <referencia.csv> \
--dir <salida> [--estimar] [--tope USD] [--lote] [--muestra N --semilla S]
(por api_lanzar.sh). --lote usa la Batch API (mitad de precio; el id del lote
queda en <dir>/lote_<modelo>.id y se reanuda); --muestra toma N promesas al
azar con semilla fija. Salida: <dir>/cobertura_<modelo>.jsonl
"""

import argparse
import csv
import importlib.util
import json
import os
import random
import sys
import time
from pathlib import Path

spec = importlib.util.spec_from_file_location(
    "juez", Path(__file__).with_name("api_promesas_juez.py")
)
juez = importlib.util.module_from_spec(spec)
spec.loader.exec_module(juez)
CHARS_TOKEN = juez.CHARS_TOKEN
MODELOS = {**juez.MODELOS, "opus": "claude-opus-5-5"}
PRECIO = {**juez.PRECIO, "opus": (4.0, 20.0)}
SIS = """Eres analista de cumplimiento de programas electorales de España. \
Recibes una PROMESA del PSOE (programa de 2023; si el mensaje trae una \
línea PARTIDO, es la promesa de ese partido) y CANDIDATAS: actos del BOE, \
del Consejo de Ministros (CM) e iniciativas del Congreso, buscadas por un \
recuperador automático por parecido de texto (pueden ser irrelevantes). NO \
decides si la promesa se cumple: valoras solo la COBERTURA de cada candidata:
- total: el acto hace lo prometido en lo esencial (lo mismo, no algo parecido).
- parte: el acto hace una parte EXPLICITA y nombrable de lo prometido.
- afin: es del mismo tema, pero es un marco general, una estrategia, un plan \
genérico o una medida distinta de lo prometido.
- ninguna: no tiene relación.
Copiar el nombre o el tema no basta. Devuelve SOLO las candidatas con \
cobertura total o parte (las demás se entienden afin o ninguna y no se \
listan); para cada una, una frase breve de justificación (máx. 25 palabras) \
y una cita literal corta (máx. 12 palabras) de su texto. Si ninguna cubre, \
lista vacía.
Además, comprobable=false si la promesa es un verbo de esfuerzo, una gestión \
exterior o un objetivo sin hito verificable, de modo que ningún acto concreto \
la satisfaría ni la contradiría; si no, true.
Responde solo con el JSON pedido."""
ESQ = {
    "type": "object",
    "additionalProperties": False,
    "required": ["comprobable", "candidatas"],
    "properties": {
        "comprobable": {"type": "boolean"},
        "candidatas": {
            "type": "array",
            "items": {
                "type": "object",
                "additionalProperties": False,
                "required": ["id", "cobertura", "porque", "cita"],
                "properties": {
                    "id": {"type": "string"},
                    "cobertura": {
                        "type": "string",
                        "enum": ["total", "parte"],
                    },
                    "porque": {"type": "string"},
                    "cita": {"type": "string"},
                },
            },
        },
    },
}


def mensaje(r, cands):
    ls = ([f"PARTIDO: {r['siglas']}"] if r.get("siglas") else []) + [
        f"PROMESA: {r['frase'][:700]}",
        "CANDIDATAS:",
    ]
    for c in cands:
        ls.append(
            f"[{c['id']}] {c['src']} {c['fecha']}"
            + (f" · {c['estado']}" if c["estado"] else "")
            + f" · {c['texto'][:300]}"
        )
    return "\n".join(ls)


def llamar(client, modelo, msg):
    r = client.messages.create(
        model=MODELOS[modelo],
        max_tokens=4000,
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


def lote(client, a, rows, msgs, p, fs, hecho):
    from anthropic.types.message_create_params import (
        MessageCreateParamsNonStreaming,
    )
    from anthropic.types.messages.batch_create_params import Request

    f_id = fs.with_name(f"lote_{a.modelo}.id")
    if f_id.exists():
        bid = f_id.read_text().strip()
    else:
        reqs = [
            Request(
                custom_id=r["id"],
                params=MessageCreateParamsNonStreaming(
                    model=MODELOS[a.modelo],
                    max_tokens=4000,
                    system=[
                        {
                            "type": "text",
                            "text": SIS,
                            "cache_control": {"type": "ephemeral"},
                        }
                    ],
                    messages=[{"role": "user", "content": msgs[r["id"]]}],
                    output_config={
                        "effort": "low",
                        "format": {"type": "json_schema", "schema": ESQ},
                    },
                ),
            )
            for r in rows
            if r["id"] not in hecho
        ]
        bid = client.messages.batches.create(requests=reqs).id
        f_id.write_text(bid)
        print("lote enviado", bid, flush=True)
    while True:
        b = client.messages.batches.retrieve(bid)
        if b.processing_status == "ended":
            break
        print(time.strftime("%H:%M"), b.processing_status, flush=True)
        time.sleep(60)
    gasto, n = 0.0, 0
    with fs.open("a", encoding="utf-8") as fo:
        for r in client.messages.batches.results(bid):
            if r.result.type != "succeeded":
                print("sin resultado", r.custom_id, r.result.type)
                continue
            m = r.result.message
            u = m.usage
            e = (
                (u.input_tokens or 0)
                + (u.cache_creation_input_tokens or 0) * 1.25
                + (u.cache_read_input_tokens or 0) * 0.1
            )
            o = u.output_tokens or 0
            g = 0.5 * (e * p[0] + o * p[1]) / 1e6
            gasto += g
            txt = next((x.text for x in m.content if x.type == "text"), "{}")
            try:
                res = json.loads(txt)
            except ValueError:
                continue
            fo.write(
                json.dumps(
                    {
                        "id": r.custom_id,
                        "res": res,
                        "usd": g,
                        "tok_ent": e,
                        "tok_sal": o,
                        "autor": f"asistente:claude ({MODELOS[a.modelo]}, "
                        "cobertura, lote, sin verificar)",
                    },
                    ensure_ascii=False,
                )
                + "\n"
            )
            n += 1
    print(f"TOTAL {gasto:.4f} USD · {n} promesas (lote)")


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--modelo", choices=MODELOS, required=True)
    ap.add_argument("--cand", required=True)
    ap.add_argument("--ref", required=True)
    ap.add_argument("--dir", required=True)
    ap.add_argument("--estimar", action="store_true")
    ap.add_argument("--tope", type=float)
    ap.add_argument("--lote", action="store_true")
    ap.add_argument("--muestra", type=int)
    ap.add_argument("--semilla", type=int, default=20261212)
    a = ap.parse_args()
    rows = list(csv.DictReader(Path(a.ref).read_text("utf-8").splitlines()))
    if a.muestra:
        rows = random.Random(a.semilla).sample(rows, a.muestra)
    cand = json.loads(Path(a.cand).read_text("utf-8"))
    msgs = {r["id"]: mensaje(r, cand[r["id"]]) for r in rows}
    p = PRECIO[a.modelo]
    ent = sum(len(m) for m in msgs.values()) / CHARS_TOKEN
    ent += len(rows) * len(SIS) / 3
    salida = len(rows) * 220
    usd = (ent * p[0] + salida * p[1]) / 1e6 * (0.5 if a.lote else 1)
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
    fs = d / f"cobertura_{a.modelo}.jsonl"
    hecho = set()
    if fs.exists():
        hecho = {
            json.loads(x)["id"] for x in fs.read_text("utf-8").split("\n") if x
        }
    gasto = 0.0
    if a.lote:
        return lote(client, a, rows, msgs, p, fs, hecho)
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
                        "res": res,
                        "usd": g,
                        "tok_ent": e,
                        "tok_sal": o,
                        "autor": f"asistente:claude ({MODELOS[a.modelo]}, "
                        "cobertura, sin verificar)",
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
