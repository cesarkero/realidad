"""Valores de este equipo para los scripts de Python.

Lee procesos/local.env.sh (fuera de git; plantilla documentada en
procesos/local.env.ejemplo.sh) como texto: NOMBRE="valor" por línea, sin
órdenes. Como en R (.local_env(), R/local_env.R), una variable del entorno
manda sobre el archivo. Nunca claves: esas siguen en $REALIDAD_PRIVADO/.env.

Uso (los scripts corren con python3 -I, que no añade su carpeta a sys.path):
sys.path.insert(0, os.path.join(RAIZ, "procesos"))
from local_env import local
SSH = local("MINIPC_SSH")          # "" si no está
"""

import csv
import os
import time

_RUTA = os.path.join(
    os.path.dirname(os.path.realpath(__file__)), "local.env.sh"
)


def valores(ruta=_RUTA):
    """Todos los valores del archivo (dict); vacío si no existe."""
    v = {}
    try:
        with open(ruta, encoding="utf-8") as fh:
            for linea in fh:
                linea = linea.strip()
                if linea.startswith("#") or "=" not in linea:
                    continue
                k, x = linea.split("=", 1)
                x = x.strip()
                if x[:1] in ('"', "'") and x[0] in x[1:]:
                    x = x[
                        1 : x.index(x[0], 1)
                    ]  # entre comillas, aunque lleve #
                else:
                    x = x.split(" #", 1)[0].strip()
                v[k.strip()] = x
    except OSError:
        pass
    return v


def local(nombre, defecto="", _v=valores()):
    """Valor de `nombre`: entorno, luego archivo, luego `defecto`."""
    return os.environ.get(nombre) or _v.get(nombre) or defecto


def calendario(clave):
    """Fecha de modelo/calendario.csv (clave,fecha,nota) como marca de
    tiempo local; None si falta o está vacía."""
    ruta = os.path.join(
        os.path.dirname(_RUTA), "..", "modelo", "calendario.csv"
    )
    try:
        with open(ruta, encoding="utf-8") as fh:
            f = next(
                (x["fecha"] for x in csv.DictReader(fh) if x["clave"] == clave),
                None,
            )
        return time.mktime(time.strptime(f, "%Y-%m-%d")) if f else None
    except (OSError, ValueError):
        return None
