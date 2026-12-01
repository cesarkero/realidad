#!/usr/bin/env bash
# Copia el código y las reglas al mini PC (~/autonomo/codigo) con rsync y una
# lista de exclusión explícita. Antes comprueba, con una pasada en seco, que
# no viaja nada privado (.env, claves, $REALIDAD_PRIVADO, bases).
# Uso: desplegar.sh [--seco]      (con --seco solo comprueba y lista)
set -euo pipefail
raiz="$(cd "$(dirname "$0")/../../../.." && pwd)"
aqui="$raiz/procesos/90_mantener/minipc/autonomo"
destino="${MINIPC_SSH:-minipc}:autonomo/codigo/"
priv="${REALIDAD_PRIVADO:-$HOME/.realidad-privado}"
opts=(-a --delete --delete-excluded --prune-empty-dirs
    --filter="merge $aqui/filtro.txt")

# Lista completa de lo que viajaría (contra un directorio vacío, no contra
# el mini PC, para no ver solo los cambios).
vacio="$(mktemp -d)"
trap 'rmdir "$vacio"' EXIT
lista="$(rsync -a -n --filter="merge $aqui/filtro.txt" --out-format='%n' \
    "$raiz/" "$vacio/" | grep -v '/$' || true)"
# Comprobación: ningún nombre sospechoso ni nada que salga de lo privado.
malo="$(printf '%s\n' "$lista" |
    grep -Ei '(^|/)(\.env|\.secrets)|\.(sqlite|pem|key|rds|jsonl)|PETICIONES|retiradas|id_(rsa|ed25519)|\.ssh|wireguard|duckdns' || true)"
if [ -n "$malo" ]; then
    echo "ABORTO: viajaría algo sospechoso:" >&2
    printf '%s\n' "$malo" >&2
    exit 1
fi
if [ -d "$priv" ]; then
    real="$(readlink -f "$priv")"
    case "$(readlink -f "$raiz")/" in "$real"/*)
        echo "ABORTO: el repositorio está dentro de lo privado" >&2
        exit 1 ;; esac
    if printf '%s\n' "$lista" | while read -r f; do
        readlink -f "$raiz/$f"; done | grep -q "^$real/"; then
        echo "ABORTO: un archivo enlaza a \$REALIDAD_PRIVADO" >&2
        exit 1
    fi
fi
n="$(printf '%s\n' "$lista" | grep -c . || true)"
echo "Comprobado: $n archivos, nada privado."
if [ "${1:-}" = "--seco" ]; then
    printf '%s\n' "$lista" | head -20
    exit 0
fi
# Sello de versión: sha256 de la lista de hashes del código desplegado.
ver="$(cd "$raiz" && printf '%s\n' "$lista" | sort | xargs -d '\n' sha256sum |
    sha256sum | cut -c1-12)"
ssh "${MINIPC_SSH:-minipc}" 'mkdir -p ~/autonomo/codigo ~/autonomo/bandeja &&
    chmod 700 ~/autonomo'
rsync "${opts[@]}" "$raiz/" "$destino"
ssh "${MINIPC_SSH:-minipc}" "echo '$(date +%F)-$ver' > ~/autonomo/codigo/VERSION_CODIGO"
echo "Desplegado: $(date +%F)-$ver"
