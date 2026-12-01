"""Funciones comunes de procesos/80_atender.

Los registros de peticiones son JSONL de solo añadir (una línea por cambio):
vale la última línea de cada clave. Las líneas ilegibles se saltan; quien
necesite saber si las hay (la ocultación cautelar) pasa una lista y las cuenta.
Los scripts se ejecutan con `python3 -I`, que no pone su carpeta en el path:
cada uno la añade antes de `import peticiones_lib`.
"""

import importlib.util
import json
import os

RAIZ = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(
    __file__))))
_MODS = {}


def lineas(ruta, ilegibles=None):
    """Registros del JSONL `ruta`, en orden; [] si no existe. Las líneas que
    no son JSON se saltan y, si se pasa la lista `ilegibles`, se añaden a
    ella."""
    out = []
    if not os.path.exists(ruta):
        return out
    with open(ruta, encoding="utf-8") as f:
        for linea in f:
            try:
                out.append(json.loads(linea))
            except ValueError:
                if ilegibles is not None:
                    ilegibles.append(linea)
    return out


def ultimo(ruta, clave="id", ilegibles=None):
    """{clave: último registro} del JSONL `ruta`. `clave` es el nombre de un
    campo o una función del registro; los registros sin ella se saltan (y
    cuentan como ilegibles si se pasa la lista)."""
    out = {}
    for d in lineas(ruta, ilegibles):
        try:
            k = clave(d) if callable(clave) else d[clave]
        except (KeyError, TypeError):
            if ilegibles is not None:
                ilegibles.append(d)
            continue
        out[k] = d
    return out


def modulo(nombre, cache=False):
    """Carga procesos/80_atender/<nombre>.py. Sin `cache`, de nuevo en cada
    llamada (un cambio en el archivo vale sin reiniciar el servicio)."""
    if cache and nombre in _MODS:
        return _MODS[nombre]
    spec = importlib.util.spec_from_file_location(
        nombre, os.path.join(RAIZ, "procesos", "80_atender", nombre + ".py")
    )
    m = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(m)
    if cache:
        _MODS[nombre] = m
    return m
