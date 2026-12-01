#!/bin/bash
# Publicación de cada hora: lo exportado en la hora llega a la web servida y
# al servidor.
#   1. web/datos → web/_site/datos; si HECHOS está exportando (su cerrojo),
#      todo menos hechos/, que llega en la hora siguiente: así nunca sale a
#      medias ni frena lo demás;
#   2. la beta se reconstruye (procesos/40_publicar/beta_construir.sh);
#   3. las dos se suben por la única vía permitida
#      (procesos/40_publicar/publicar_minipc.sh).
# Lo lanza procesos/40_publicar/tarea_hora.sh después de `diario.R hora`. No
# renderiza páginas: un cambio de .qmd sigue necesitando `quarto render` y esta
# misma publicación. Registro: data/registros/medios/publicar.log.
set -euo pipefail
cd "$(dirname "$(readlink -f "$0")")/../.."
exec 9> data/.publicar.lock
flock -n 9 || {
    echo "$(date -Is) otra publicación en marcha: salto"
    exit 0
}
echo "--- $(date -Is) ---"
# lenguajes del código: con caché por firma, barato; mantiene al día la barra
# y la foto diaria del histórico
Rscript procesos/40_publicar/lenguajes_generar.R \
    || echo "lenguajes: fallo (sigo)"
copiar() {
    rsync -a --exclude-from procesos/40_publicar/excluir.txt "$@" \
        web/datos/ web/_site/datos/ \
        || echo "AVISO: la copia de web/datos falló (sigo)"
}
# hechos/t/ con --delete: una transcripción que la exportación retira (medio
# en «solo citas», retirado u oculto) también desaparece de la copia
# publicada; el resto de datos/ se copia sin borrar. Con 1000 archivos o
# menos en origen se supone una exportación rota y no se borra nada.
sincronizar_t() {
    if [ "$(find web/datos/hechos/t -maxdepth 1 -type f | wc -l)" -le 1000 ]
    then
        echo "AVISO: hechos/t con 1000 archivos o menos: no se sincroniza"
    elif ! rsync -a --delete web/datos/hechos/t/ web/_site/datos/hechos/t/
    then
        echo "AVISO: hechos/t sin sincronizar (falló rsync): puede quedar" \
            "publicada una transcripción retirada"
    fi
}
# fichas de HACEN (p/) y parquet de primer nivel, en espejo: la ficha de una
# persona excluida o retirada, o el parquet de una tabla que ya no se
# escribe, también desaparece de la copia publicada (revisión jurídica 18).
# exportar_publico() cambia p/ de golpe al acabar; con 3000 fichas o menos,
# o menos de 10 parquet, se supone una exportación rota y no se borra nada.
sincronizar_espejo() {
    if [ "$(find web/datos/p -maxdepth 1 -type f -name '*.json' 2>/dev/null |
        wc -l)" -le 3000 ]; then
        echo "AVISO: p/ con 3000 fichas o menos: no se sincroniza"
    elif ! rsync -a --delete web/datos/p/ web/_site/datos/p/; then
        echo "AVISO: p/ sin sincronizar (falló rsync): puede quedar" \
            "publicada una ficha retirada"
    fi
    if [ "$(find web/datos -maxdepth 1 -name '*.parquet' | wc -l)" -lt 10 ]
    then
        echo "AVISO: menos de 10 parquet: no se sincronizan"
    elif ! rsync -a --delete --include='/*.parquet' --exclude='*' \
        web/datos/ web/_site/datos/; then
        echo "AVISO: parquet sin sincronizar (falló rsync)"
    fi
}
# el cerrojo de HECHOS se espera como mucho 20 s (la exportación es
# incremental y suele soltarlo enseguida)
exec 8> data/.hechos_exportar.lock
if flock -w 20 8; then
    copiar
    sincronizar_t
    sincronizar_espejo
    flock -u 8
else
    echo "HECHOS exportando: se publica todo menos hechos/"
    copiar --exclude /hechos/
    sincronizar_espejo
fi
exec 8>&-
procesos/40_publicar/beta_construir.sh
# si la subida falla, el registro lo dice y la tarea acaba con código 1
if ! procesos/40_publicar/publicar_minipc.sh; then
    echo "$(date -Is) NO PUBLICADO: falló la subida al servidor"
    exit 1
fi
echo "$(date -Is) publicado"
