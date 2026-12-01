#!/usr/bin/env python3
"""Genera web/datos/agradecimientos.json para «Mejoras de la comunidad» (About).
Código: asistente:claude.

Que alguien pida aparecer y se acepte su propuesta no publica su nombre: solo
entran las propuestas que el usuario publica en
Comunidad desde el panel (peticiones.py)
($REALIDAD_PRIVADO/PETICIONES/comunidad.jsonl, vale la última línea de cada id),
con el texto público que escribió él. Ni «Hecho» ni implementadas.csv publican
nada. La propuesta tiene que seguir «Hecho»: «Deshacer» la quita. El nombre sale
solo si el usuario marcó «con el nombre» y quien propuso lo pidió (casilla del
formulario con 14 años o más, o nombre escrito en «Créditos» del correo), tal
cual, sin correo, y solo si se puede publicar (una línea, ≤ 60 caracteres, sin @
ni enlaces); si no, «una persona anónima». Lo lanza el panel
(procesos/80_atender/peticiones.py)."""

import json, os, re, sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import peticiones_lib as lib  # noqa: E402

RAIZ = os.path.realpath(
    os.path.join(os.path.dirname(os.path.realpath(__file__)), "..", "..")
)
# claves y datos privados, fuera del repositorio
PRIV = os.environ.get(
    "REALIDAD_PRIVADO", os.path.expanduser("~/.realidad-privado")
)
P = os.path.join(PRIV, "PETICIONES")
INVISIBLES = re.compile("[​-‏‪-‮⁠-⁩﻿]")


def jsonl(nombre):
    return lib.ultimo(os.path.join(P, nombre))


def nombre_publicable(c, d):
    if not c.get("consentimiento") or c.get("retirado"):
        return None
    if not (
        c.get("mayor14") or (d.get("canal") == "correo" and d.get("citar"))
    ):
        return None
    n = " ".join(INVISIBLES.sub("", c.get("nombre") or "").split())
    if (
        not n
        or len(n) > 60
        or re.search(r"@|https?:|www\.|\.(com|es|eu|net|org)\b", n, re.I)
    ):
        return None
    return n


props, cont, est, com = (
    jsonl("entrada.jsonl"),
    jsonl("contactos.jsonl"),
    jsonl("estados.jsonl"),
    jsonl("comunidad.jsonl"),
)
out = []
for pid, r in com.items():
    texto = " ".join(INVISIBLES.sub("", r.get("texto") or "").split())[:300]
    if (
        not r.get("publicar")
        or not texto
        or pid not in props
        or est.get(pid, {}).get("estado") != "implementada"
    ):
        continue
    out.append(
        {
            "fecha": (r.get("fecha") or "")[:10],
            "cambio": texto,
            "nombre": nombre_publicable(cont.get(pid, {}), props[pid])
            if r.get("con_nombre")
            else None,
        }
    )
out.sort(key=lambda x: x["fecha"], reverse=True)
for destino in ("web/datos", "web/_site/datos"):
    d = os.path.join(RAIZ, destino)
    if os.path.isdir(d):
        tmp = os.path.join(d, "agradecimientos.json.tmp")
        with open(tmp, "w", encoding="utf-8") as f:
            json.dump(out, f, ensure_ascii=False)
        os.replace(tmp, os.path.join(d, "agradecimientos.json"))
print(
    f"agradecimientos: {len(out)} mejoras, "
    f"{sum(1 for x in out if x['nombre'])} con nombre"
)
