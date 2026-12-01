"""Control de instancias de vast.ai por su API REST (asistente:claude,
2026-11-11).

Solo mediante el lanzador:
    procesos/20_transcribir/vast_lanzar.sh procesos/20_transcribir/vast_ctl.py
    <orden>

Órdenes:
    estado        lista las instancias: id, GPU, estado, $/h, horas encendida
                  y gasto aproximado
    saldo         crédito restante de la cuenta
    json          instancias y crédito juntos, en JSON (lo lee el monitor; sin
                  la clave; el lanzador no lo registra)
    destruir <id> destruye la instancia (deja de cobrar; borra su disco); solo
                  las del proyecto («realidad-*»)
    cargos        cargos de la cuenta de hoy por instancia (API de facturas;
                  solo lectura)
    mirar <id>    estado de una máquina de vast_rehacer: GPU, procesos y
                  registros de los servidores ASR (solo lectura)

La clave llega en VAST_AI_API_KEY (la pone el lanzador desde el .env privado);
nunca se imprime."""

import json, os, sys, time, urllib.error, urllib.request

# instancias en /v1 (v0 da 410 desde 2026); usuario en /v0
BASE = "https://console.vast.ai/api"
UA = "realidad-proyecto/0.1 (investigacion)"


def pedir(metodo, ruta):
    k = os.environ.get("VAST_AI_API_KEY")
    if not k:
        sys.exit(
            "Falta VAST_AI_API_KEY: lanza con "
            "procesos/20_transcribir/vast_lanzar.sh"
        )
    r = urllib.request.Request(
        BASE + ruta,
        method=metodo,
        headers={
            "Authorization": f"Bearer {k}",
            "User-Agent": UA,
            "Accept": "application/json",
        },
    )
    try:
        with urllib.request.urlopen(r, timeout=60) as f:
            t = f.read().decode()
    except urllib.error.HTTPError as e:
        sys.exit(
            f"HTTP {e.code} en {ruta}: "
            f"{e.read()[:300].decode(errors='replace')}"
        )
    return json.loads(t) if t.strip() else {}


def estado():
    d = pedir("GET", "/v1/instances/")
    ins = d.get("instances", [])
    if not ins:
        print("Sin instancias.")
    for i in ins:
        h = (time.time() - (i.get("start_date") or time.time())) / 3600
        dph = i.get("dph_total") or 0
        print(
            f"{i.get('id')} · {i.get('num_gpus', 1)}x {i.get('gpu_name')} · "
            f"{i.get('actual_status')} · "
            f"{dph:.3f} $/h · {h:.2f} h · ~{dph * h:.2f} $ · "
            f"{i.get('geolocation', '')} · disco "
            f"{i.get('disk_space', '?')} GB"
        )


def saldo():
    u = pedir("GET", "/v0/users/current/")
    print(f"crédito: {u.get('credit', '?')} $ · saldo: {u.get('balance', '?')}")


def como_json():
    """Instancias y crédito en un solo JSON (campos mínimos). Lo usa
    procesos/90_mantener/monitor.py, solo lectura."""
    ins = pedir("GET", "/v1/instances/").get("instances", [])
    u = pedir("GET", "/v0/users/current/")
    campos = (
        "id",
        "label",
        "num_gpus",
        "gpu_name",
        "actual_status",
        "dph_total",
        "start_date",
        "end_date",
        "geolocation",
        "disk_space",
        "total_cost",
    )
    print(
        json.dumps(
            {
                "instancias": [{k: i.get(k) for k in campos} for i in ins],
                "credito": u.get("credit"),
                "saldo": u.get("balance"),
                "t": time.time(),
            }
        )
    )


def destruir(i):
    """Solo instancias del proyecto (etiqueta «realidad-*»; revisión de
    seguridad, 2026-11-11)."""
    x = next(
        (
            y
            for y in pedir("GET", "/v1/instances/").get("instances", [])
            if y.get("id") == int(i)
        ),
        None,
    )
    if not x:
        sys.exit("No existe esa instancia.")
    if not str(x.get("label") or "").startswith("realidad-"):
        sys.exit(
            f"Instancia {i}: su etiqueta ({x.get('label')!r}) no es "
            "«realidad-*»; no se toca."
        )
    pedir("DELETE", f"/v0/instances/{int(i)}/")
    print(f"Instancia {i}: destrucción pedida.")


def cargos():
    """Solo lectura: prueba los endpoints de facturas/cargos de vast y
    resume lo que haya (2026-11-11)."""
    import urllib.parse

    hoy = time.time() - 24 * 3600
    for ruta in (
        "/v1/invoices/?"
        + urllib.parse.urlencode(
            {"select_filters": json.dumps({"when": {"gte": hoy}}), "limit": 200}
        ),
        "/v0/users/me/invoices/?"
        + urllib.parse.urlencode(
            {"inc_charges": "true", "start_date": int(hoy)}
        ),
        "/v0/charges/",
    ):
        k = os.environ.get("VAST_AI_API_KEY")
        r = urllib.request.Request(
            BASE + ruta,
            headers={
                "Authorization": f"Bearer {k}",
                "User-Agent": UA,
                "Accept": "application/json",
            },
        )
        try:
            with urllib.request.urlopen(r, timeout=60) as f:
                d = json.loads(f.read().decode() or "{}")
        except urllib.error.HTTPError as e:
            print(ruta.split("?")[0], "→ HTTP", e.code)
            continue
        print(
            ruta.split("?")[0],
            "→ claves:",
            list(d)[:12] if isinstance(d, dict) else type(d).__name__,
        )
        filas = (
            d.get("invoices")
            or d.get("results")
            or d.get("charges")
            or (d if isinstance(d, list) else [])
        )
        for x in filas[:400]:
            if isinstance(x, dict):
                print(
                    json.dumps(
                        {
                            k2: v
                            for k2, v in x.items()
                            if k2 not in ("user_id", "email", "address")
                        },
                        ensure_ascii=False,
                    )[:400]
                )


def mirar(i):
    """Solo lectura: nvidia-smi, carga y colas de los registros del servidor
    ASR de la máquina (2026-11-11)."""
    import subprocess

    x = next(
        (
            y
            for y in pedir("GET", "/v1/instances/").get("instances", [])
            if y.get("id") == int(i)
        ),
        None,
    )
    if not x:
        sys.exit("No existe esa instancia.")
    p = (x.get("ports") or {}).get("22/tcp")
    h, pt = (
        (x["public_ipaddr"].strip(), str(p[0]["HostPort"]))
        if p and x.get("public_ipaddr")
        else (x.get("ssh_host"), str(x.get("ssh_port")))
    )
    orden = (
        "nvidia-smi --query-gpu=name,utilization.gpu,memory.used,"
        "memory.total --format=csv,noheader; uptime; nproc; "
        "ls /w/audio /w/sal 2>/dev/null | head -20; tail -n 6 "
        "/w/asr.whisper.log /w/asr.voces.log 2>/dev/null"
    )
    sys.path.insert(0, os.path.dirname(os.path.realpath(__file__)))
    # mismas opciones de ssh que el resto (known_hosts propio por
    # instancia, sin reenvíos)
    import vast_lote as VL

    r = subprocess.run(
        ["ssh", "-p", pt]
        + VL.opciones_ssh(int(i))
        + ["-o", "LogLevel=ERROR", f"root@{h}", orden],
        capture_output=True,
        text=True,
        timeout=120,
        env=VL.sin_clave(),
    )
    print(r.stdout[-4000:], r.stderr[-500:])


if __name__ == "__main__":
    a = sys.argv[1:] or ["estado"]
    {
        "estado": lambda: estado(),
        "saldo": lambda: saldo(),
        "json": lambda: como_json(),
        "destruir": lambda: (
            destruir(a[1]) if len(a) > 1 else sys.exit("Falta el id")
        ),
        "cargos": lambda: cargos(),
        "mirar": lambda: mirar(a[1]) if len(a) > 1 else sys.exit("Falta el id"),
    }.get(a[0], lambda: sys.exit(__doc__))()
