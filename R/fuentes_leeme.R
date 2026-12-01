# fuentes_leeme.R  —  Ficha de cada carpeta de fuentes/
#
# Un solo catálogo, modelo/fuentes/carpetas.csv, del que salen:
#   - fuentes/<CARPETA>/LEEME.md: qué es, de dónde viene, qué código la llena
#     o la lee y su estado;
#   - fuentes/LEEME.md: el índice de todas.
# Los orígenes (URL, acceso, condiciones de uso) se toman de
# modelo/origenes/origenes.csv.
# Los LEEME son generados: se cambia el CSV, no el LEEME.

#' Genera los LEEME de fuentes/ desde modelo/fuentes/carpetas.csv
#'
#' Avisa de carpetas sin fila, filas sin carpeta, código que no existe y
#' orígenes desconocidos. Solo reescribe un archivo si su contenido cambia.
#'
#' @param dir Carpeta de fuentes.
#' @param catalogo CSV de carpetas.
#' @param origenes CSV de orígenes.
#' @return Invisible: vector de avisos.
#' @export
fuentes_leeme <- function(dir = "fuentes",
                          catalogo = "modelo/fuentes/carpetas.csv",
                          origenes = "modelo/origenes/origenes.csv") {
    leer <- function(f) {
        utils::read.csv(f, colClasses = "character", na.strings = NULL,
                        encoding = "UTF-8")
    }
    cat_ <- leer(catalogo)
    ori <- leer(origenes)
    hay <- setdiff(basename(list.dirs(dir, recursive = FALSE)), "")
    hay <- hay[!grepl("^[_.]", hay) & hay != "PETICIONES"]
    partir <- function(x) {
        if (!nzchar(x)) character(0) else strsplit(x, "|", fixed = TRUE)[[1]]
    }

    avisos <- c(
        sprintf("carpeta sin fila en el catálogo: %s",
                setdiff(hay, cat_$carpeta)),
        sprintf("fila sin carpeta: %s", setdiff(cat_$carpeta, hay)),
        unlist(lapply(seq_len(nrow(cat_)), function(i) {
            falta <- Filter(Negate(file.exists), partir(cat_$codigo[i]))
            raro <- setdiff(partir(cat_$origenes[i]), ori$id)
            c(sprintf("%s: no existe el código %s", cat_$carpeta[i], falta),
              sprintf("%s: origen desconocido %s", cat_$carpeta[i], raro))
        }))
    )

    TIPO <- c(primaria = "Fuente primaria",
              referencia = "Conjunto de referencia (de terceros)")
    escribir <- function(ruta, txt) {
        igual <- file.exists(ruta) &&
            identical(readLines(ruta, warn = FALSE, encoding = "UTF-8"), txt)
        if (!igual) writeLines(txt, ruta, useBytes = TRUE)
    }
    enlace_cod <- function(x, sube) {
        if (!length(x)) return("—")
        paste(sprintf("[`%s`](%s%s)", x, sube, x), collapse = " · ")
    }
    cab <- paste(
        "<!-- Generado por fuentes_leeme() desde modelo/fuentes/carpetas.csv.",
        "No editar a mano. -->"
    )
    pie <- paste(
        "Los archivos de esta carpeta no se publican en el repositorio.",
        "Las descargas se archivan con su sha256, fecha y URL, respetando",
        "`robots.txt` y con pausas entre peticiones."
    )

    # una ficha por carpeta
    for (i in which(cat_$carpeta %in% hay)) {
        f <- cat_[i, ]
        o <- ori[match(partir(f$origenes), ori$id), , drop = FALSE]
        o <- o[!is.na(o$id), , drop = FALSE]
        lin_o <- character(0)
        if (nrow(o)) {
            nombre <- ifelse(nzchar(o$url),
                             sprintf("[%s](%s)", o$nombre, o$url), o$nombre)
            acceso <- ifelse(nzchar(o$acceso),
                             paste0(" · acceso: ", o$acceso), "")
            uso <- ifelse(nzchar(o$terminos_url),
                          sprintf(" · [condiciones de uso](%s)",
                                  o$terminos_url), "")
            lin_o <- c("", "## Origen", "",
                       sprintf("- %s%s%s", nombre, acceso, uso))
        }
        txt <- c(
            cab, "", paste0("# fuentes/", f$carpeta), "",
            paste0(f$que_es, "."), "", "| | |", "|---|---|",
            paste0("| Tipo | ", TIPO[[f$tipo]], " |"),
            paste0("| Estado | ", f$estado, " |"),
            paste0("| Código | ", enlace_cod(partir(f$codigo), "../../"), " |"),
            if (nzchar(f$mas)) sprintf("| Más | [%s](%s) |", f$mas, f$mas),
            lin_o, "", pie
        )
        escribir(file.path(dir, f$carpeta, "LEEME.md"), txt)
    }

    # el índice
    filas <- function(t) {
        s <- cat_[cat_$tipo == t & cat_$carpeta %in% hay, ]
        c("", paste0("## ", TIPO[[t]]), "",
          "| Carpeta | Qué es | Estado |", "|---|---|---|",
          sprintf("| [%s](%s/LEEME.md) | %s | %s |",
                  s$carpeta, s$carpeta, s$que_es, s$estado))
    }
    indice <- c(
        cab, "", "# fuentes/ (antes data-raw/)", "",
        paste(
            "Solo datos: las fuentes primarias archivadas, con sus registros",
            "y marcadores. El código que las llena está en `R/` y",
            "`procesos/`. Cada carpeta tiene su `LEEME.md` con qué es, de",
            "dónde viene, qué código la llena o la lee y su estado."
        ),
        "",
        paste("- `data-raw` es un enlace de compatibilidad, porque el",
              "historial guarda rutas antiguas."),
        paste("- Para añadir o cambiar una carpeta se edita",
              "`modelo/fuentes/carpetas.csv` y se ejecuta `fuentes_leeme()`;",
              "el diario lo hace solo y avisa de las carpetas sin ficha."),
        paste("- Los orígenes (URL, acceso, condiciones de uso) están en",
              "`modelo/origenes/origenes.csv`."),
        paste("- Lo que no es fuente (registros, resultados intermedios,",
              "colas, lo archivado) vive en `data/` (ver `data/LEEME.md`)."),
        "- **Estado:** `vivo` (se actualiza solo), `a mano` o `cerrado`.",
        filas("primaria"), filas("referencia"), "",
        paste("Las carpetas de propuestas (`PETICIONES/`) y todo lo privado",
              "viven fuera del repositorio, en `$REALIDAD_PRIVADO`.")
    )
    escribir(file.path(dir, "LEEME.md"), indice)
    for (a in avisos) message("fuentes_leeme: ", a)
    invisible(avisos)
}
