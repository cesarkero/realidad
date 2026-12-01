#!/bin/bash
# Script de arranque de la máquina de transcripción en Google Cloud
# (2026-11-09). Lo ejecuta la propia máquina al encenderse, como root. No
# contiene ninguna clave: el token de Hugging Face lo lee de Secret Manager con
# la identidad de la máquina (cuenta de servicio de la máquina) y solo vive en
# la memoria de los procesos.
#
# 1. Instala ffmpeg y un entorno de Python con las mismas versiones que el local
#    (faster-whisper 1.2.1, pyannote.audio 4.0.7, torch 2.11 cu128).
# 2. Baja el código (trabajador.py, transcribir.py, diarizar.py) del bucket.
# 3. Lanza los trabajadores (metadato «trabajadores») y, cuando pendiente/ lleva
#    15 min vacío (el ordenador sube más mientras trabaja), apaga la máquina.
set -u
exec > >(tee -a /var/log/transcriptor.log) 2>&1
META=http://metadata.google.internal/computeMetadata/v1/instance/attributes
meta() { curl -s -H "Metadata-Flavor: Google" "$META/$1"; }
BUCKET=$(meta bucket)
TRABAJADORES=$(meta trabajadores)
TRABAJADORES=${TRABAJADORES:-2}
echo "$(date -Is) arranque · bucket $BUCKET · $TRABAJADORES trabajadores"

# esperar al driver de la GPU (la imagen lo trae; la primera vez puede tardar)
for _ in $(seq 1 60); do
    nvidia-smi > /dev/null 2>&1 && break
    sleep 10
done
nvidia-smi --query-gpu=name,driver_version,memory.total --format=csv,noheader

# marca al final, como en vast_lote.py: una instalación cortada a medias se
# repite entera (2026-11-30; antes bastaba con que existiera el python)
if [ ! -f /opt/t/.ok ]; then
    apt-get update -qq \
        && DEBIAN_FRONTEND=noninteractive apt-get install -y -qq ffmpeg \
            python3-venv
    rm -rf /opt/t
    python3 -m venv /opt/t
    /opt/t/bin/pip install -q --upgrade pip
    /opt/t/bin/pip install -q torch==2.11.0 torchaudio==2.11.0 --index-url \
        https://download.pytorch.org/whl/cu128
    # mismas versiones fijas que vast_lote.py (2026-11-25; antes «av<16» y
    # cuBLAS/cuDNN sin fijar)
    /opt/t/bin/pip install -q faster-whisper==1.2.1 ctranslate2==4.8.4 \
        pyannote.audio==4.0.7 av==15.1.0 \
        nvidia-cublas-cu12==12.8.4.1 nvidia-cudnn-cu12==9.19.0.56 \
        && touch /opt/t/.ok
fi
# Ops Agent solo con métricas (2026-11-10): para ver en la consola el uso de la
# GPU (NVML), la CPU y la memoria. Los registros quedan desactivados para no
# pagar ingesta; las métricas del agente en Compute Engine no se cobran. Se
# instala una vez (el disco se conserva al parar la máquina). Necesita que la
# cuenta de servicio tenga el rol roles/monitoring.metricWriter; sin él, la
# máquina trabaja igual. El instalador solo se ejecuta si su sha256 es el
# revisado (2026-11-25): corre como root en una máquina que puede leer el
# secreto; si Google lo cambia, se omite y avisa.
OPS_SHA=d8c492ff1a37036694ae3cd57ac31d241209a0b31c42ec6c6c713b4a97bcfd35
if ! systemctl list-unit-files google-cloud-ops-agent.service > /dev/null \
    2>&1; then
    if curl -sSfo /tmp/add-ops-agent.sh \
        https://dl.google.com/cloudagents/add-google-cloud-ops-agent-repo.sh \
        && echo "$OPS_SHA  /tmp/add-ops-agent.sh" | sha256sum -c --quiet; then
        bash /tmp/add-ops-agent.sh --also-install \
            || echo "AVISO: no se pudo instalar Ops Agent"
    else
        echo "AVISO: instalador de Ops Agent no descargado o con otro" \
            "sha256: no se instala"
    fi
fi
if [ -d /etc/google-cloud-ops-agent ]; then
    cat > /etc/google-cloud-ops-agent/config.yaml << 'EOF'
logging:
  service:
    pipelines:
      default_pipeline:
        receivers: []
metrics:
  receivers:
    hostmetrics:
      type: hostmetrics
      collection_interval: 60s
  service:
    pipelines:
      default_pipeline:
        receivers: [hostmetrics]
EOF
    systemctl restart google-cloud-ops-agent > /dev/null 2>&1 || true
fi

mkdir -p /opt/codigo /opt/trabajo
gcloud storage cp "$BUCKET/codigo/*" /opt/codigo/

# bibliotecas de CUDA instaladas con pip (cuBLAS y cuDNN para faster-whisper)
SP=$(/opt/t/bin/python -c "import site; print(site.getsitepackages()[0])")
CUDA_LIB="$SP/nvidia/cublas/lib:$SP/nvidia/cudnn/lib"
export LD_LIBRARY_PATH="$CUDA_LIB:${LD_LIBRARY_PATH:-}"
# el token, solo en el entorno de los trabajadores (no se escribe en disco ni
# en el registro)
HF_TOKEN="$(gcloud secrets versions access latest \
    --secret=hf_token 2> /dev/null)"
export HF_TOKEN
[ -n "$HF_TOKEN" ] \
    || echo "AVISO: no se pudo leer hf_token (sin voces separadas)"

# reservas que dejó esta máquina si Google la paró a medias (spot): se liberan
for r in $(gcloud storage ls "$BUCKET/reserva/" 2> /dev/null); do
    # por el nombre corto de la máquina: si Google la recreó en otra zona, su
    # nombre completo cambia (2026-11-10)
    case "$(gcloud storage cat "$r" 2> /dev/null)" in "$(hostname -s)".* | \
        "$(hostname -s)"-*) gcloud storage rm -q "$r" ;; esac
done

PIDS=""
for k in $(seq 0 $((TRABAJADORES - 1))); do
    # salida a su propio registro: la barra de progreso de Whisper escribe
    # líneas muy largas y rompe el lector de registros de Google («token too
    # long», prueba del 2026-11-09)
    /opt/t/bin/python -I /opt/codigo/trabajador.py "$BUCKET" "$k" \
        "$TRABAJADORES" >> /var/log/trabajador-$k.log 2>&1 &
    PIDS="$PIDS $!"
done
# esperar solo a los trabajadores: un «wait» sin más espera también al «tee» del
# registro, que no acaba nunca, y la máquina no se apagaba (prueba del
# 2026-11-09)
wait $PIDS
unset HF_TOKEN
echo "$(date -Is) sin trabajo: se apaga"
grep -h -E "transcribir [0-9]|error" /var/log/trabajador-*.log | tail -50
gcloud storage cp /var/log/transcriptor.log /var/log/trabajador-*.log \
    "$BUCKET/registro/$(hostname)-$(date +%Y%m%dT%H%M)/" || true
shutdown -h now
