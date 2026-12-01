#!/usr/bin/env bash
# Importador de la caja del mini PC.
# Trae las tandas de ~/autonomo/caja con LISTO a data/minipc/caja/ (rsync -z),
# verifica sha256 y manifiesto, y:
#   sin argumentos: EN SECO, lista qué entraría en la base y qué se ignoraría
#     por URL ya presente (pieza.url UNIQUE) o repetida en la caja; abre la
#     base solo para leer;
#   --aplicar: escribe en la base con minipc_caja_importar() (la misma
#     .guardar_piezas de los feeds de siempre; importar dos veces no duplica)
#     y, si todo va bien, aparta en el mini PC las tandas importadas a
#     caja/.importadas/ (no se borran). Lo lanza arrancar_systemd.sh al
#     encender.
# Uso: importar_caja.sh [--solo-listar | --aplicar]
# Pruebas: MINIPC_CAJA_REMOTA=<ruta en el mini PC> MINIPC_CAJA_LOCAL=<dir>
set -euo pipefail
raiz="$(cd "$(dirname "$0")/../../../.." && pwd)"
h="${MINIPC_SSH:-minipc}"
remota="${MINIPC_CAJA_REMOTA:-autonomo/caja}"
dest="${MINIPC_CAJA_LOCAL:-$raiz/data/minipc/caja}"
mkdir -p "$dest"
# un fallo de ssh no es una caja vacía: sin respuesta del mini PC no se
# importa ni se limpia nada
if ! lotes="$(ssh -o BatchMode=yes -o ConnectTimeout=10 "$h" "cd $remota \
    2>/dev/null || exit 0
    for d in */; do [ -f \"\$d/LISTO\" ] && echo \"\${d%/}\"; done; true")"
then
    echo "Mini PC sin respuesta por ssh: no se importa ni se limpia nada." >&2
    exit 1
fi
# con --aplicar, las novedades del mini PC ya están (o estaban) en la base: se
# vacía su carpeta del sitio (ruta fija, solo archivos; revisión de
# seguridad); la página ya no las muestra tras la publicación del PC
limpiar() {
    ssh -n -o BatchMode=yes -o ConnectTimeout=10 "$h" \
        "find '/srv/realidad/sitio/datos/minipc' -type f -delete" ||
        echo "no se pudo vaciar datos/minipc en el mini PC" >&2
}
if [ -z "$lotes" ]; then
    echo "Caja sin tandas LISTO."
    [ "${1:-}" = "--aplicar" ] && limpiar
    exit 0
fi
if [ "${1:-}" = "--solo-listar" ]; then
    printf '%s\n' "$lotes"
    exit 0
fi
while read -r l; do
    # sin enlaces simbólicos: la caja viene de otra máquina
    rsync -az --no-links "$h":"$remota/$l/" "$dest/$l/"
    ( cd "$dest/$l" && sha256sum -c --quiet SHA256SUMS ) ||
        echo "FALLA sha256: $l (se salta)" >&2
done <<<"$lotes"
if [ "${1:-}" = "--aplicar" ]; then
    Rscript -e "suppressMessages(pkgload::load_all('$raiz', quiet=TRUE));
        setwd('$raiz'); con <- db_conectar();
        invisible(DBI::dbExecute(con, 'PRAGMA busy_timeout = 60000'));
        x <- minipc_caja_importar('$dest', con); DBI::dbDisconnect(con);
        cat(sprintf('Importado: %d tandas, %d items, %d piezas nuevas\\n',
            length(unique(x\$tanda)), sum(x\$items), sum(x\$nuevas)));
        if (any(!is.na(x\$error))) print(x[!is.na(x\$error), ])"
    while read -r l; do
        [ -f "$dest/$l/IMPORTADA" ] || continue
        ssh -n -o BatchMode=yes -o ConnectTimeout=10 "$h" \
            "mkdir -p $remota/.importadas &&
            mv $remota/$l $remota/.importadas/"
    done <<<"$lotes"
    limpiar
    exit 0
fi
Rscript -e "suppressMessages(pkgload::load_all('$raiz', quiet=TRUE));
    setwd('$raiz'); x <- minipc_caja_importar_seco('$dest');
    mal <- attr(x, 'tandas_mal');
    cat(sprintf('Tandas: %d; con fallo de verificacion: %d\\n',
        length(unique(x\$tanda)), length(mal)));
    print(table(estado = x\$estado));
    cat('EN SECO: no se ha escrito nada en la base. Entrarian por',
        '.guardar_piezas(accion = \"minipc\"); en_base y repetida se ignoran.\\n')"
