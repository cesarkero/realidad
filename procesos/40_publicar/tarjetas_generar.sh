#!/bin/bash
# Tarjetas para redes de cada página (2026-11-24): ver tarjetas_generar.mjs.
# Necesita la web local en marcha, en WEB_IP_LAN:WEB_PUERTO (procesos/
# local.env.sh, fuera del repositorio; sin ellos, 127.0.0.1:8000). Uso:
#   procesos/40_publicar/tarjetas_generar.sh [pagina ...]
set -euo pipefail
cd "$(dirname "$(readlink -f "$0")")/../.."
[ -f procesos/local.env.sh ] && . procesos/local.env.sh
PERFIL=$(mktemp -d)
google-chrome --headless=new --hide-scrollbars --remote-debugging-port=9333 \
    --remote-debugging-address=127.0.0.1 \
    --user-data-dir="$PERFIL" about:blank > /dev/null 2>&1 &
CHROME=$!
trap 'kill $CHROME 2>/dev/null; wait $CHROME 2>/dev/null; rm -rf "$PERFIL"' EXIT
sleep 3
node procesos/40_publicar/tarjetas_generar.mjs \
    "http://${WEB_IP_LAN:-127.0.0.1}:${WEB_PUERTO:-8000}" web/img/tarjetas "$@"
# a la web servida, sin esperar a un render
mkdir -p web/_site/img/tarjetas
rsync -a web/img/tarjetas/ web/_site/img/tarjetas/
