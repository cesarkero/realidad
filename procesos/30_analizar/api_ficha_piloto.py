"""Piloto de ficha con LLM (2026-12-11): el modelo no da veredicto, extrae una
ficha cerrada por frase y la regla de cada serie compara.

Reutiliza `sis_ficha2()` de api_validar.py (vocabulario cerrado de
indicadores.csv + subtipo) y añade al esquema solo `cifra_literal`,
`cita_tercero` y `comparacion`, más el contexto de la frase.

Uso (solo medir; no escribe en la base):
  --ids data/.../ids.csv --modo haiku  --dir <salida> [--estimar] [--tope USD]
  --ids data/.../ids.csv --modo ollama --dir <salida> [--modelo qwen3:14b]
Haiku va por procesos/90_mantener/api_lanzar.sh (exige --tope; --estimar no
gasta). Ollama es local. Salida: <dir>/fichas_<modo>.jsonl
"""

import argparse
import copy
import csv
import importlib.util
import json
import os
import re
import sqlite3
import sys
import time
import urllib.request

DB = "data/realidad.sqlite"
TAM = 10
PRECIO = (0.10, 0.50)  # Haiku 5.5, USD por millón (entrada, salida)
CHARS_TOKEN = 3.3


def _validar():
    ruta = os.path.join(
        os.path.dirname(os.path.abspath(__file__)), "api_validar.py"
    )
    spec = importlib.util.spec_from_file_location("api_validar", ruta)
    m = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(m)
    return m


EXTRA = """
- cifra_literal: la cifra principal TAL COMO APARECE en la AFIRMACIÓN, copiada \
sin cambiar (p. ej. "4,9 %", "22,6 millones", "1.184 euros"); "" si no hay.
- cita_tercero: true si quien habla atribuye la cifra a otra persona, partido \
o informe ("según...", "dicen que...", "el Gobierno afirma..."); false si la \
da como propia o como hecho.
- comparacion: si la cifra compara con otro periodo, lugar o magnitud \
("frente a 2018", "el doble que la media europea"), en pocas palabras; "" si \
no compara.
Usa el CONTEXTO solo para entender de qué magnitud, periodo o persona se \
habla; la ficha es de la AFIRMACIÓN."""


PERIODO_NUEVO = (
    "- periodo: UN ÚNICO valor, nunca un rango: \"2026\" (año), \"2026-10\" "
    "(mes) o \"2026T3\" (trimestre), según el texto y la fecha de emisión; "
    "\"desconocido\" si no se puede saber. Si la frase compara dos fechas "
    "(\"desde 2018\", \"en los últimos cinco años\", \"de 2020 a 2024\"), "
    "el periodo es el FINAL (el año o mes de la cifra actual) y la fecha "
    "inicial va en `comparacion`. Nunca \"2020-2024\" ni texto libre."
)


def sis_y_esquema(v, extra=None):
    sis, esq = v.sis_ficha2()
    esq = copy.deepcopy(esq)
    if extra:
        nuevos = [
            r["indicador"]
            for r in csv.DictReader(open(extra, encoding="utf-8"))
        ]
        enum = esq["properties"]["resultados"]["items"]["properties"][
            "indicador"
        ]["enum"]
        assert enum[-1] == "otro"
        enum[:] = enum[:-1] + nuevos + ["otro"]
        marca = "; otro.\n- subtipo"
        assert marca in sis
        sis = sis.replace(marca, "; " + "; ".join(nuevos) + marca, 1)
    ini = sis.index("- periodo:")
    fin = sis.index("\n", sis.index("desconocido", ini))
    if PERIODO_NUEVO and extra is not None:
        sis = sis[:ini] + PERIODO_NUEVO + sis[fin:]
    sis = sis.replace(
        "Responde solo con el JSON pedido",
        EXTRA + "\nResponde solo con el JSON pedido",
        1,
    )
    it = esq["properties"]["resultados"]["items"]
    it["required"] = it["required"] + [
        "cifra_literal",
        "cita_tercero",
        "comparacion",
    ]
    it["properties"].update(
        cifra_literal={"type": "string"},
        cita_tercero={"type": "boolean"},
        comparacion={"type": "string"},
    )
    return sis, esq


def cargar(ids_csv):
    ids = [r for r in csv.DictReader(open(ids_csv, encoding="utf-8"))]
    con = sqlite3.connect(f"file:{DB}?mode=ro", uri=True)
    out = []
    for r in ids:
        a = con.execute(
            "SELECT a.id, a.origen_tipo, a.origen_id, a.t_inicio, a.literal, "
            "a.fecha_dicho, a.creado_en FROM afirmacion a WHERE a.id = ?",
            (r["id"],),
        ).fetchone()
        if not a:
            continue
        d = dict(
            zip(
                [
                    "id",
                    "tipo",
                    "origen",
                    "t",
                    "literal",
                    "fecha_dicho",
                    "creado",
                ],
                a,
            )
        )
        d.update(
            muestra=r["origen_muestra"],
            ind_conocido=r.get("indicador_conocido", ""),
        )
        if d["tipo"] == "transcripcion":
            tid = d["origen"].split("#")[0]
            t = con.execute(
                "SELECT t.ruta_json, p.publicado_en, p.titulo FROM transcripcion t "
                "LEFT JOIN pieza p ON p.fuente_id = t.fuente_id WHERE t.id = ?",
                (tid,),
            ).fetchone()
            d["ruta"] = t[0] if t else None
            d["fecha"] = ((t[1] or "")[:10] if t else "") or d["creado"][:10]
            d["programa"] = (t[2] or "")[:80] if t else ""
        else:
            iid = d["origen"].split("#")[0]
            t = con.execute(
                "SELECT texto, organo FROM intervencion WHERE id = ?", (iid,)
            ).fetchone()
            d["texto_int"] = t[0] if t else ""
            d["programa"] = (t[1] or "")[:80] if t else ""
            d["fecha"] = d["fecha_dicho"] or d["creado"][:10]
        out.append(d)
    return out


def contexto(v, afs):
    """±15 s en transcripción (poner_contexto de api_validar); frases vecinas
    (±2) en intervención, partidas con la misma regla que .en_frases()."""
    tr = [a for a in afs if a["tipo"] == "transcripcion"]
    v.poner_contexto(tr)
    for a in afs:
        if a["tipo"] != "intervencion":
            continue
        fr = [
            x
            for x in re.split(
                r"(?<=[.?!])\s+(?=[A-ZÁÉÍÓÚÑ¿¡«\"])", a["texto_int"] or ""
            )
            if x.strip()
        ]
        try:
            k = int(a["origen"].split("#f")[1]) - 1
        except (IndexError, ValueError):
            k = -1
        if 0 <= k < len(fr):
            a["contexto"] = " ".join(fr[max(0, k - 2) : k + 3])
        else:
            a["contexto"] = a["literal"]
        a["contexto"] = a["contexto"][:1500]
        a.pop("texto_int", None)


def bloque(a):
    return (
        f"### id: {a['id']}\nEmisión: {a['fecha']}\nPrograma/órgano: "
        f"{a.get('programa', '')}\nAFIRMACIÓN: {a['literal']}\n"
        f"CONTEXTO:\n{a.get('contexto', a['literal'])}\n"
    )


def comprobar(f, a, indicadores):
    """Comprobación sin modelo de una ficha."""
    norm = lambda s: re.sub(r"\s+", " ", s.replace(" ", " ")).strip().lower()
    c = {
        "cifra_en_literal": (not f.get("tiene_valor"))
        or norm(f.get("cifra_literal", "")) in norm(a["literal"])
        and bool(f.get("cifra_literal")),
        "indicador_en_lista": f.get("indicador") in indicadores,
    }
    p = f.get("periodo", "")
    ok = p == "desconocido" or bool(
        re.fullmatch(r"\d{4}(-(0[1-9]|1[0-2])|T[1-4])?", p)
    )
    if ok and p != "desconocido":
        ok = int(p[:4]) <= int(a["fecha"][:4]) + 1
    c["periodo_valido"] = ok
    c["pasa"] = all(c.values())
    return c


def llamar_haiku(client, modelo, sis, esq, lote):
    r = client.messages.create(
        model=modelo,
        max_tokens=16000,
        system=[
            {
                "type": "text",
                "text": sis,
                "cache_control": {"type": "ephemeral"},
            }
        ],
        messages=[
            {"role": "user", "content": "\n".join(bloque(a) for a in lote)}
        ],
        output_config={
            "effort": "low",
            "format": {"type": "json_schema", "schema": esq},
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


def llamar_ollama(modelo, sis, esq, lote, host):
    cuerpo = {
        "model": modelo,
        "stream": False,
        "think": False,
        "format": esq,
        "options": {"temperature": 0, "num_ctx": 12288},
        "messages": [
            {"role": "system", "content": sis},
            {"role": "user", "content": "\n".join(bloque(a) for a in lote)},
        ],
    }
    rq = urllib.request.Request(
        host + "/api/chat",
        data=json.dumps(cuerpo).encode(),
        headers={"Content-Type": "application/json"},
    )
    r = json.load(urllib.request.urlopen(rq, timeout=1800))
    return json.loads(r["message"]["content"]), r


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--ids", required=True)
    ap.add_argument("--modo", choices=["haiku", "ollama"], required=True)
    ap.add_argument("--dir", required=True)
    ap.add_argument("--modelo")
    ap.add_argument("--host", default="http://127.0.0.1:11434")
    ap.add_argument("--estimar", action="store_true")
    ap.add_argument("--tope", type=float)
    ap.add_argument("--max", type=int)
    ap.add_argument(
        "--vocab-extra",
        help="CSV con indicadores añadidos y periodo endurecido (v2)",
    )
    a = ap.parse_args()
    v = _validar()
    sis, esq = sis_y_esquema(v, a.vocab_extra)
    indicadores = set(
        esq["properties"]["resultados"]["items"]["properties"]["indicador"][
            "enum"
        ]
    )
    afs = cargar(a.ids)
    if a.max:
        afs = afs[: a.max]
    contexto(v, afs)
    modelo = a.modelo or (
        "claude-haiku-5-5" if a.modo == "haiku" else "qwen3:14b"
    )
    tok_sis = int(len(sis) / CHARS_TOKEN)
    tok_item = sum(int(len(bloque(x)) / CHARS_TOKEN) + 1 for x in afs) / max(
        1, len(afs)
    )
    pet = -(-len(afs) // TAM)
    ent = len(afs) * tok_item + tok_sis * pet * 0.1 + tok_sis * 1.25
    out_tok = len(afs) * 140
    usd = (
        ent * PRECIO[0] + out_tok * PRECIO[1]
    ) / 1e6  # sin lote (mensajes directos)
    print(
        f"{len(afs)} frases · {pet} peticiones · ~{int(ent):,} tok entrada "
        f"(sistema ~{tok_sis}; {tok_item:.0f}/frase) · ~{out_tok:,} salida · "
        f"~{usd:.4f} USD ({usd / max(1, len(afs)) * 1000:.3f} USD/1.000 frases)"
    )
    if a.estimar:
        return
    os.makedirs(a.dir, exist_ok=True)
    if a.modo == "haiku":
        if a.tope is None or usd > a.tope:
            sys.exit(f"ABORTADO: previsto {usd:.4f} USD > tope {a.tope}")
        if not os.environ.get("ANTHROPIC_API_KEY"):
            sys.exit("Falta ANTHROPIC_API_KEY: lanza con api_lanzar.sh")
        import anthropic

        client = anthropic.Anthropic(max_retries=6)
    fs = os.path.join(a.dir, f"fichas_{a.modo}.jsonl")
    hecho = set()
    if os.path.exists(fs):
        hecho = {json.loads(x)["id"] for x in open(fs, encoding="utf-8")}
    pend = [x for x in afs if x["id"] not in hecho]
    gasto, t0, n = 0.0, time.time(), 0
    with open(fs, "a", encoding="utf-8") as fo:
        for i in range(0, len(pend), TAM):
            lote = pend[i : i + TAM]
            if a.modo == "haiku":
                res, ent_t, out_t = llamar_haiku(client, modelo, sis, esq, lote)
                gasto += (ent_t * PRECIO[0] + out_t * PRECIO[1]) / 1e6
                if a.tope is not None and gasto > a.tope:
                    sys.exit(f"ABORTADO a mitad: gasto {gasto:.4f} > tope")
            else:
                res, _ = llamar_ollama(modelo, sis, esq, lote, a.host)
            por = {x["id"]: x for x in res.get("resultados", [])}
            for x in lote:
                f = por.get(x["id"])
                fila = {
                    "id": x["id"],
                    "muestra": x["muestra"],
                    "ind_conocido": x["ind_conocido"],
                    "tipo": x["tipo"],
                    "fecha": x["fecha"],
                    "literal": x["literal"],
                    "modelo": modelo,
                    "ficha": f,
                    "comprobacion": comprobar(f, x, indicadores) if f else None,
                    "autor": f"asistente:claude ({modelo}, piloto ficha, sin verificar)",
                }
                fo.write(json.dumps(fila, ensure_ascii=False) + "\n")
                n += 1
            fo.flush()
            print(f"{n}/{len(pend)} · {time.time() - t0:.0f} s", flush=True)
    seg = time.time() - t0
    print(
        f"TOTAL {gasto:.4f} USD · {n} frases en {seg:.0f} s "
        f"({n / max(seg, 1e-9):.2f} frases/s) → {fs}"
    )


if __name__ == "__main__":
    main()
