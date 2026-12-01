#!/usr/bin/env python3
"""Marca una propuesta como aplicada y, si se pide, como «Hecho»:
también lo puede marcar el asistente cuando lo propuesto ya está aplicado de
verdad. Código: asistente:claude.

Solo actúa sobre propuestas que el usuario ya APROBÓ en el panel (estado
«aprobada»): nunca aprueba nada ni toca una propuesta nueva, pospuesta o
rechazada. Deja rastro de quién lo hizo («por»: «asistente:claude»), y el
usuario puede deshacerlo en el panel («Deshacer»).

python3 -I procesos/80_atender/peticiones_hecho.py ID "qué se cambió" [--hecho]

Sin --hecho: solo la apunta en implementadas.csv (el panel la muestra «Aplicada
· pendiente de tu visto bueno»). Con --hecho: además añade el estado
«implementada» a estados.jsonl y lanza lo mismo que el panel tras un cambio de
estado (créditos de About y borradores de agradecimiento, que nunca se envían
solos)."""

import csv, json, os, subprocess, sys, time

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import peticiones_lib as lib  # noqa: E402

RAIZ = os.path.realpath(
    os.path.join(os.path.dirname(os.path.realpath(__file__)), "..", "..")
)
PRIV = os.environ.get(
    "REALIDAD_PRIVADO", os.path.expanduser("~/.realidad-privado")
)
DIR = os.path.join(PRIV, "PETICIONES")


def ultimo_estado(pid):
    d = lib.ultimo(os.path.join(DIR, "estados.jsonl")).get(pid)
    return d.get("estado") if d else None


def main():
    args = [a for a in sys.argv[1:] if not a.startswith("--")]
    if len(args) != 2 or not args[1].strip():
        sys.exit(__doc__)
    pid, cambio = args[0], " ".join(args[1].split())[:300]
    ids = set()
    for l in open(os.path.join(DIR, "entrada.jsonl"), encoding="utf-8"):
        try:
            ids.add(json.loads(l).get("id"))
        except ValueError:
            pass
    if pid not in ids:
        sys.exit(f"No existe la propuesta {pid}.")
    estado = ultimo_estado(pid)
    if estado not in ("aprobada", "implementada"):
        sys.exit(
            f"La propuesta {pid} está «{estado or 'nueva'}»: solo se marcan "
            "las que el usuario ha aprobado."
        )
    hoy = time.strftime("%Y-%m-%d")
    f_csv = os.path.join(DIR, "implementadas.csv")
    nuevo = not os.path.exists(f_csv)
    ya = set()
    if not nuevo:
        with open(f_csv, encoding="utf-8") as fh:
            ya = {r.get("id") for r in csv.DictReader(fh)}
    if pid not in ya:
        with open(f_csv, "a", encoding="utf-8", newline="") as fh:
            w = csv.writer(fh)
            if nuevo:
                w.writerow(["id", "fecha", "cambio"])
            w.writerow([pid, hoy, cambio])
        os.chmod(f_csv, 0o600)
        print(f"{pid}: apuntada como aplicada ({hoy}).")
    if "--hecho" in sys.argv and estado != "implementada":
        reg = {
            "id": pid,
            "estado": "implementada",
            "nota": cambio,
            "hasta": "",
            "fecha": time.strftime("%Y-%m-%d %H:%M"),
            "por": "asistente:claude",
        }
        f_est = os.path.join(DIR, "estados.jsonl")
        with open(f_est, "a", encoding="utf-8") as fh:
            fh.write(json.dumps(reg, ensure_ascii=False) + "\n")
        os.chmod(f_est, 0o600)
        print(f"{pid}: marcada «Hecho» (por asistente:claude).")
        for orden in (
            [
                sys.executable,
                "-I",
                os.path.join(
                    RAIZ,
                    "procesos",
                    "80_atender",
                    "peticiones_agradecimientos.py",
                ),
            ],
            [
                os.path.join(
                    RAIZ, "procesos", "80_atender", "correo_lanzar.sh"
                ),
                "procesos/80_atender/correo_borrador.py",
                "--pendientes",
            ],
        ):
            try:
                subprocess.run(
                    orden,
                    timeout=300,
                    cwd=RAIZ,
                    stdout=subprocess.DEVNULL,
                    stderr=subprocess.DEVNULL,
                )
            except Exception as e:
                print(
                    "aviso: "
                    f"{os.path.basename(orden[-2] if len(orden) > 2 else orden[0])} "
                    f"({type(e).__name__})"
                )


main()
