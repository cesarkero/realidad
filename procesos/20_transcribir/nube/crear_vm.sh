#!/bin/bash
# Crea la máquina de transcripción en Google Cloud (2026-11-09).
# Uso: procesos/20_transcribir/nube/crear_vm.sh [nombre] [trabajadores]
#
# - g2-standard-8 (MAQUINA): 8 CPU, 32 GB y una GPU NVIDIA L4 (24 GB). Hasta el
#   2026-11-09 tarde, g2-standard-4 con 2 trabajadores.
# - SPOT: unas 3 veces más barata; Google puede pararla si necesita la capacidad
#   (lo que quede en pendiente/ se retoma al volver a crearla).
# - Imagen Deep Learning VM con el driver de NVIDIA 580 y CUDA 12.9.
# - Identidad: la cuenta de servicio GCP_CUENTA (por defecto «transcriptor»;
#   solo el
#   bucket, el secreto hf_token y escribir métricas). Sin archivos de clave.
# - --max-run-duration: tope de seguridad; aunque algo falle, a las 8 h se para.
# - Se apaga sola al vaciar pendiente/ (arranque.sh).
set -eu
cd "$(dirname "$(readlink -f "$0")")/../../.."
NOMBRE=${1:-transcriptor-1}
# Zonas, por orden de preferencia: GCP_ZONAS en procesos/local.env.sh, solo de
# la Unión Europea (CLAUDE.md: «nubes en regiones de la UE»). Si no hay GPU
# libre en ninguna, no se crea (2026-11-25).
[ -f procesos/local.env.sh ] && . procesos/local.env.sh
ZONAS=${ZONAS:-${GCP_ZONAS:-}}
[ -n "$ZONAS" ] || {
    echo "PARADO: falta GCP_ZONAS (zonas de la UE) en procesos/local.env.sh"
    exit 1
}
# ¿zona de la Unión Europea? (la lista, una sola vez: la usan GCP_ZONAS y la
# zona de una máquina que ya exista)
en_ue() {
    case "$1" in
        europe-west1-* | europe-west3-* | europe-west4-* | europe-west8-* | \
            europe-west9-* | europe-west10-* | europe-west12-* | \
            europe-north1-* | europe-central2-* | europe-southwest1-*)
            return 0
            ;;
        *) return 1 ;;
    esac
}
for z in $ZONAS; do
    en_ue "$z" || {
        echo "PARADO: $z no es una zona de la UE"
        exit 1
    }
done
TRAB=${2:-3}
# 8 CPU y 32 GB: margen para 3 trabajadores en la L4
MAQUINA=${MAQUINA:-g2-standard-8}
PROYECTO=$(gcloud config get-value project 2> /dev/null)
# mismo bucket que lee monitor.py
BUCKET=gs://${GCS_BUCKET:-${PROYECTO}-transcribir}
CUENTA="${GCP_CUENTA:-transcriptor}@${PROYECTO}.iam.gserviceaccount.com"
META="bucket=${BUCKET},trabajadores=${TRAB}"
ARRANQUE=procesos/20_transcribir/nube/arranque.sh

# código que necesita la máquina (sin datos ni claves)
gcloud storage cp procesos/20_transcribir/nube/trabajador.py \
    procesos/20_transcribir/transcribir.py \
    procesos/20_transcribir/diarizar.py "$BUCKET/codigo/"

# si la máquina ya existe (parada), se reutiliza: el entorno ya está instalado y
# arranca en 1–2 min. Se actualiza antes su script de arranque.
EXISTE=$(gcloud compute instances list --filter="name=$NOMBRE" \
    --format="value(zone.basename())" 2> /dev/null)
# una máquina que ya exista fuera de la UE no se arranca: se borra y se crea
# en GCP_ZONAS (2026-11-30)
if [ -n "$EXISTE" ] && ! en_ue "$EXISTE"; then
    echo "$NOMBRE está en $EXISTE, fuera de la UE: se borra y se crea en la UE"
    gcloud compute instances delete "$NOMBRE" --zone="$EXISTE" --quiet
    EXISTE=""
fi
if [ -n "$EXISTE" ]; then
    ZONA=$EXISTE
    ACTUAL=$(gcloud compute instances describe "$NOMBRE" --zone="$ZONA" \
        --format="value(machineType.basename())")
    [ "$ACTUAL" != "$MAQUINA" ] \
        && gcloud compute instances set-machine-type "$NOMBRE" --zone="$ZONA" \
            --machine-type="$MAQUINA"
    gcloud compute instances add-metadata "$NOMBRE" --zone="$ZONA" \
        --metadata="$META" \
        --metadata-from-file=startup-script="$ARRANQUE"
    if gcloud compute instances start "$NOMBRE" --zone="$ZONA"; then
        echo "Arrancada $NOMBRE en $ZONA"
        exit 0
    fi
    echo "No hay L4 libre en $ZONA ahora: se borra y se crea en otra zona"
    gcloud compute instances delete "$NOMBRE" --zone="$ZONA" --quiet
fi

for ZONA in $ZONAS; do
    echo "Probando $ZONA…"
    if gcloud compute instances create "$NOMBRE" \
        --zone="$ZONA" \
        --machine-type="$MAQUINA" \
        --provisioning-model=SPOT --instance-termination-action=STOP \
        --maintenance-policy=TERMINATE \
        --max-run-duration=8h \
        --image-family=common-cu129-ubuntu-2404-nvidia-580 \
        --image-project=deeplearning-platform-release \
        --boot-disk-size=100GB --boot-disk-type=pd-balanced \
        --service-account="$CUENTA" --scopes=cloud-platform \
        --metadata="$META,install-nvidia-driver=True" \
        --metadata-from-file=startup-script="$ARRANQUE"; then
        echo "Creada $NOMBRE en $ZONA"
        CREADA=1
        break
    fi
done
[ "${CREADA:-0}" = 1 ] || {
    echo "No hay L4 spot libre en ninguna zona: no se crea $NOMBRE"
    exit 1
}
echo "Ver el registro: gcloud compute instances get-serial-port-output" \
    "$NOMBRE --zone=$ZONA | grep -E 'arranque|transcribir|error|apaga'"
