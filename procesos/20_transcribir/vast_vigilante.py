"""Vigilante de vast.ai: destruye las instancias «realidad-*» que se pasan o se
quedan ociosas (asistente:claude, 2026-11-11).

Solo mediante:  procesos/20_transcribir/vast_lanzar.sh
procesos/20_transcribir/vast_vigilante.py [--bucle] [--fondo] [--ociosa-min 20]
[--piso-usd 1] (procesos/20_transcribir/vast_rehacer.py lo arranca solo, en su
propia sesión, si no está ya en marcha.)

Cada minuto mira todas las instancias de la cuenta con etiqueta «realidad-*»
(las demás no las toca) y destruye la que:
- pase su tope en $ o en horas (data/vast/instancias.csv; sin fila, 0,5 $ y 1
  h);
- (solo «realidad-rehacer») lleve más de --ociosa-min sin trabajo: el
  orquestador toca data/vast/latido/<id> mientras prepara la
máquina o tiene trabajos en ella (sin ese archivo, cuenta desde que se creó);
- sea de un orquestador muerto (data/vast/cola/.latido de más de 10 min) y lleve
  más de 10 min encendida;
- o cuando el crédito baje de --piso-usd, o lo facturado a las instancias del
  lote pase su tope global (+0,25 $).
Con --bucle sigue mientras haya instancias «realidad-*» o un orquestador vivo;
sale tras 15 min sin ninguna de las dos. Registro: data/vast/vigilante.log y una
fila «destruida por el vigilante» en instancias.csv."""

import argparse, csv, datetime, json, os, sys, time

RAIZ = os.path.realpath(
    os.path.join(os.path.dirname(os.path.realpath(__file__)), "..", "..")
)
sys.path.insert(0, os.path.dirname(os.path.realpath(__file__)))
# noqa: E402
from vast_rehacer import (
    api,
    instancias,
    credito,
    apuntar,
    a_fondo,
    DIR_VAST,
    LATIDO,
    LATIDOS_MAQ,
    REGISTRO,
)

PID = os.path.join(DIR_VAST, "vigilante.pid")


def log(*a):
    print(
        datetime.datetime.now().strftime("%Y-%m-%d %H:%M:%S"),
        "[vigilante]",
        *a,
        flush=True,
    )


def registro():
    """Última fila con tope de cada instancia: {id: (momento_creada, dph,
    tope_usd, tope_horas)}."""
    r = {}
    if not os.path.exists(REGISTRO):
        return r
    for f in csv.DictReader(open(REGISTRO, newline="")):
        try:
            i = int(f["id"])
        except (ValueError, TypeError):
            continue
        if f.get("tope_usd") and f.get("estado", "").startswith("creada"):
            r[i] = (
                datetime.datetime.fromisoformat(f["momento"]).timestamp(),
                float(f["dph"] or 0),
                float(f["tope_usd"]),
                float(f["tope_horas"]),
            )
    return r


def orquestador():
    try:
        return json.load(open(LATIDO))
    except Exception:
        return None


def pasada(a):
    ahora = time.time()
    ins = [
        x
        for x in instancias()
        if str(x.get("label") or "").startswith("realidad-")
    ]
    reg = registro()
    orq = orquestador()
    orq_edad = ahora - orq["t"] if orq else float("inf")
    cr = None
    try:
        cr = credito()
    except Exception as e:
        log("crédito: no se pudo leer:", e)
    global_motivo = None
    if cr is not None and cr < a.piso_usd:
        global_motivo = (
            f"crédito {cr:.2f} $ por debajo del piso de {a.piso_usd} $"
        )
    elif (
        orq
        and orq_edad < 3600
        and orq.get("tope_usd")
        and (orq.get("facturado") or 0) > orq["tope_usd"] + 0.25
    ):
        # lo facturado a las instancias del lote (no la bajada del crédito, que
        # mezcla otros procesos de la cuenta)
        global_motivo = (
            f"facturado {orq['facturado']:.2f} $ por encima del "
            f"tope global {orq['tope_usd']} $"
        )
    for x in ins:
        i = x.get("id")
        inicio = x.get("start_date") or ahora
        creada, dph_reg, tope_usd, tope_h = reg.get(i, (inicio, 0, 0.5, 1.0))
        horas = (ahora - min(inicio, creada)) / 3600
        dph = max(x.get("dph_total") or 0, dph_reg)
        p = os.path.join(LATIDOS_MAQ, str(i))
        trabajo = os.path.getmtime(p) if os.path.exists(p) else creada
        motivo = global_motivo
        if not motivo and dph * horas > tope_usd:
            motivo = f"tope en $ ({dph * horas:.3f} > {tope_usd})"
        elif not motivo and horas > tope_h:
            motivo = f"tope en horas ({horas:.2f} > {tope_h})"
        elif (
            not motivo
            and (ahora - trabajo) / 60 > a.ociosa_min
            and str(x.get("label")) == "realidad-rehacer"
        ):
            motivo = f"{(ahora - trabajo) / 60:.0f} min sin trabajo"
        elif (
            not motivo
            and orq_edad > 600
            and horas > 10 / 60
            and str(x.get("label")) == "realidad-rehacer"
        ):
            motivo = (
                f"orquestador sin latido desde hace {orq_edad / 60:.0f} min"
            )
        if motivo:
            log(
                f"DESTRUYE {i} ({x.get('gpu_name')}, "
                f"{x.get('actual_status')}, {horas:.2f} h, "
                f"~{dph * horas:.3f} $): {motivo}"
            )
            try:
                api("DELETE", f"/v0/instances/{i}/")
                apuntar(i, dph, "", "", "destruida por el vigilante", motivo)
            except Exception as e:
                log(f"¡no se pudo destruir {i}!: {e}")
    return len(ins), orq_edad


def main():
    ap = argparse.ArgumentParser(allow_abbrev=False)
    ap.add_argument("--bucle", action="store_true")
    ap.add_argument("--fondo", action="store_true")
    ap.add_argument("--ociosa-min", type=float, default=20)
    ap.add_argument("--piso-usd", type=float, default=1.0)
    ap.add_argument("--cada", type=float, default=60)
    a = ap.parse_args()
    if a.fondo:
        a_fondo(os.path.join(DIR_VAST, "vigilante.log"))
    if a.bucle:
        try:
            pid = int(open(PID).read().strip())
            if pid != os.getpid() and os.path.exists(f"/proc/{pid}"):
                sys.exit(f"vigilante ya en marcha (PID {pid})")
        except (OSError, ValueError):
            pass
        with open(PID, "w") as f:
            f.write(str(os.getpid()))
        log(
            f"en marcha · PID {os.getpid()} · ociosa {a.ociosa_min} min · "
            f"piso {a.piso_usd} $"
        )
    nada_desde = time.time()
    while True:
        try:
            n, orq_edad = pasada(a)
            if n or orq_edad < 600:
                nada_desde = time.time()
        except Exception as e:
            log("error en la pasada:", e)
        if not a.bucle:
            break
        if time.time() - nada_desde > 900:
            log("sin instancias ni orquestador en 15 min: fin")
            break
        time.sleep(a.cada)
    if a.bucle:
        try:
            if int(open(PID).read().strip()) == os.getpid():
                os.unlink(PID)
        except (OSError, ValueError):
            pass


if __name__ == "__main__":
    main()
