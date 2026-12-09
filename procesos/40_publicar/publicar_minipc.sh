#!/bin/bash
# Sube la web pública y la beta al servidor (mini PC) con las exclusiones y
# comprobaciones de seguridad. Toda subida pasa por aquí (motivo en
# notas/plan_seguridad.md, incidente del 16-11).
# Uso: procesos/40_publicar/publicar_minipc.sh [publica|beta|las-dos] (por
#      defecto las dos)
# Alias ssh y carpetas del servidor: procesos/local.env.sh (MINIPC_SSH,
# MINIPC_SITIO, MINIPC_BETA; excluido del repositorio).
# Exclusiones: procesos/40_publicar/excluir.txt. Antes y después de subir se
# comprueba, con una lista propia (VETO), que nada prohibido sale ni queda.
set -euo pipefail
cd "$(dirname "$(readlink -f "$0")")/../.."
[ -f procesos/local.env.sh ] && . procesos/local.env.sh
: "${MINIPC_SSH:=}" "${MINIPC_SITIO:=}" "${MINIPC_BETA:=}"
if [ -z "$MINIPC_SSH" ] || [ -z "$MINIPC_SITIO" ] || [ -z "$MINIPC_BETA" ]; then
    echo "PARADO: faltan MINIPC_SSH, MINIPC_SITIO o MINIPC_BETA en" \
        "procesos/local.env.sh (plantilla: local.env.ejemplo.sh)"
    exit 1
fi
# rutas del servidor: absolutas, de 3 niveles o más, sin espacios ni comillas
# y sin que una cuelgue de la otra (rsync --delete borra en destino)
for d in "$MINIPC_SITIO" "$MINIPC_BETA"; do
    case $d in
        *[[:space:]\"\'\$\`\\]* | *..*) ;;
        /*/*/*) continue ;;
    esac
    echo "PARADO: ruta del servidor no válida en procesos/local.env.sh"
    exit 1
done
case "$MINIPC_BETA/" in "$MINIPC_SITIO"/*)
    echo "PARADO: la beta está dentro de la pública (o es la misma)"
    exit 1 ;;
esac
case "$MINIPC_SITIO/" in "$MINIPC_BETA"/*)
    echo "PARADO: la pública está dentro de la beta"
    exit 1 ;;
esac
# un filtro de privacidad falló (.publicar_freno() en R/publicar_filtros.R):
# no se sube nada, la lance quien la lance, hasta que ese filtro vuelva a
# pasar y quite su marca
if [ -n "$(ls -A data/.publicar_parado 2>/dev/null)" ]; then
    echo "$(date -Is) NO PUBLICADO: falló un filtro de privacidad:" \
        "$(find data/.publicar_parado -type f -printf "%f ")"
    exit 1
fi
QUE=${1:-las-dos}
# un fallo de subida para aquí con un mensaje claro y código 1
fallo() {
    echo "FALLO: $1 ($MINIPC_SSH)"
    exit 1
}
EXC=(--exclude-from procesos/40_publicar/excluir.txt
    # candidatos.json: intermedio que ninguna página lee (HACEN usa los trozos
    # de datos/c/); «-s» lo oculta solo al enviar, así que --delete lo borra
    # también del servidor
    --filter '-s /datos/candidatos.json'
    # search.json (1,4 MB): Quarto lo escribe aunque _quarto.yml diga
    # search: false y ninguna página lo lee (2026-11-30, revisión de web/);
    # igual que el anterior, --delete lo borra del servidor
    --filter '-s /search.json')
# lo que nunca puede salir, por nombre (independiente de excluir.txt)
VETO='(^|/)(_site[^/]*|datos_beta|[^/]*_conf\.json|[^/]*\.sqlite[^/]*'
VETO+='|[^/]*\.rds|[^/]*\.jsonl|_?zz_[^/]*|\.env[^/]*)/?$'
VACIA=$(mktemp -d)
trap 'rmdir "$VACIA"' EXIT
# lista lo que rsync enviaría de verdad (simulacro contra una carpeta vacía)
# y se queda con lo vetado; $2 = veto extra
vetados() {
    rsync -an --out-format='%n' "${EXC[@]}" "$1/" "$VACIA/" \
        | grep -E "$VETO${2:+|$2}" || true
}
mal=$(vetados web/_site '(^|/)beta\.json$')
mal+=$(vetados sitio_beta)
if [ -n "$mal" ]; then
    echo "PARADO: saldrían archivos que no deben salir:"
    echo "$mal"
    exit 1
fi
# la beta no puede llevar otra beta dentro
if [ -d sitio_beta/_site_beta ] || [ -d sitio_beta/_site ]; then
    echo "PARADO: sitio_beta contiene copias anidadas"
    exit 1
fi

if [ "$QUE" = publica ] || [ "$QUE" = las-dos ]; then
    # ocultación cautelar de perfiles de SOCIAL-LAB (retiradas por correo;
    # procesos/80_atender/peticiones_ocultar.py): se quitan de la copia
    # publicada antes de subir; el propio --aplicar comprueba que no queda
    # ninguno y, si falla, no se sube nada (set -e)
    if [ -d web/_site/datos/botlab ]; then python3 -I \
        procesos/80_atender/peticiones_ocultar.py --aplicar \
        web/_site/datos/botlab; fi
    # marca de publicación: hora UTC de la última subida desde el PC de
    # trabajo; el mini PC solo la lee para saber si el PC está apagado
    # (minipc_puerta, notas/plan_minipc.md)
    date -u +%Y-%m-%dT%H:%M:%SZ > web/_site/datos/publicado.txt
    # datos/minipc/ es del mini PC (novedades mientras el PC está apagado,
    # notas/plan_minipc.md): excluido, ni se sube ni se borra
    rsync -a --delete --exclude /datos/minipc/ "${EXC[@]}" web/_site/ \
        "$MINIPC_SSH:$MINIPC_SITIO/" || fallo "no se pudo subir la pública"
    echo "pública subida"
fi
if [ "$QUE" = beta ] || [ "$QUE" = las-dos ]; then
    [ -f sitio_beta/beta.json ] || {
        echo "PARADO: sitio_beta sin beta.json (¿no es la beta?)"
        exit 1
    }
    rsync -a --delete "${EXC[@]}" sitio_beta/ "$MINIPC_SSH:$MINIPC_BETA/" \
        || fallo "no se pudo subir la beta"
    echo "beta subida"
fi
# comprobación final en el servidor: rsync no borra lo excluido, así que algo
# prohibido de una subida antigua seguiría allí. Rutas entre comillas simples
# (el servidor no expande nada; ssh junta sus argumentos con espacios); si ssh
# falla, no se da por limpio
P="\( -name '_site*' -o -name datos_beta -o -name '*_conf.json'"
P+=" -o -name '*.sqlite*' -o -name '*.rds' -o -name '*.jsonl'"
P+=" -o -name 'zz_*' -o -name '_zz_*' -o -name '.env*'"
quedan=$(ssh "$MINIPC_SSH" "find '$MINIPC_SITIO' -mindepth 1 $P" \
    "-o -name beta.json \) -print; find '$MINIPC_BETA' -mindepth 1 $P \)" \
    "-print") || fallo "no se pudo comprobar el servidor"
if [ -n "$quedan" ]; then
    echo "AVISO: quedan en el servidor archivos que no deben estar:"
    echo "$quedan"
    exit 1
fi
echo "servidor limpio"
