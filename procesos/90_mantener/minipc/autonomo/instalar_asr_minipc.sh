#!/usr/bin/env bash
# Prepara (o comprueba) faster-whisper en el mini PC, solo CPU. Idempotente.
# El entorno es ~/venv (ya existía desde 2026-11-11 para asr_cpu_cope); no se
# crea otro en ~/autonomo para que verificar_copia.sh no lo vea como «algo
# fuera del repositorio». El modelo baja de Hugging Face sin clave (no se copia
# ningún token ni ~/.cache/huggingface del principal).
# Uso: instalar_asr_minipc.sh [modelo...]   (por defecto large-v3-turbo)
set -euo pipefail
h="${MINIPC_SSH:-minipc}"
modelos="${*:-large-v3-turbo}"
ssh "$h" "MODELOS='$modelos' bash -s" << 'REMOTO'
set -euo pipefail
v="$HOME/venv"
[ -x "$v/bin/python3" ] || python3 -m venv "$v"
if ! "$v/bin/python3" -I -c 'import faster_whisper' 2> /dev/null; then
    "$v/bin/pip" install --quiet faster-whisper==1.2.1
fi
for m in $MODELOS; do
    "$v/bin/python3" -I - "$m" << 'PY'
import sys
from faster_whisper import WhisperModel
WhisperModel(sys.argv[1], device="cpu", compute_type="int8")
print("modelo listo:", sys.argv[1])
PY
done
"$v/bin/pip" list 2> /dev/null | grep -i -E 'faster-whisper|ctranslate2'
REMOTO
