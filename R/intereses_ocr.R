# =============================================================================
# intereses_ocr.R — Lectura por OCR del apartado I de las Declaraciones de
# Intereses Económicos del Congreso
# =============================================================================

#' Lee por OCR el apartado I de las Declaraciones de Intereses Económicos
#'
#' «Actividades desarrolladas en los cinco años anteriores a la obtención
#' del mandato»: período, empleador, sector y breve descripción. Son
#' formularios escaneados. Para cada PDF: páginas 1 y 2 a 300 ppp
#' (`pdftoppm`); tesseract (paquete `tesseract`, castellano) sobre la página
#' entera para situar el apartado I (desde «Actividades desarrolladas» hasta
#' «II.» o «Donaciones»); dentro de esa franja, las líneas de la tabla se
#' detectan por píxeles oscuros y cada celda se lee por separado, para que
#' una columna no se mezcle con otra. La primera fila es la cabecera; las
#' filas vacías se descartan. Nada de modelos de lenguaje: solo OCR.
#'
#' Escribe un JSON por PDF en `salida` (`<pdf>.json`, con las filas y la
#' confianza media de tesseract) y salta los que ya existen. Lo llama
#' `intereses_cargar()`.
#' @param pdfs rutas de los PDF
#' @param salida carpeta de los JSON
#' @param procesos procesos en paralelo
#' @return rutas de los JSON, invisible
#' @export
intereses_ocr <- function(pdfs, salida,
                          procesos = max(1, parallel::detectCores() - 2)) {
    for (p in c("png", "tesseract")) {
        if (!requireNamespace(p, quietly = TRUE)) stop("Falta el paquete ", p)
    }
    dir.create(salida, showWarnings = FALSE, recursive = TRUE)
    r <- parallel::mclapply(pdfs, .io_procesar, salida = salida,
                            mc.cores = procesos, mc.preschedule = FALSE)
    message("OCR: ", length(pdfs), " declaraciones")
    invisible(unlist(r))
}

.io_env <- new.env(parent = emptyenv())

# Motor de tesseract por proceso y modo de página
.io_motor <- function(psm) {
    k <- paste(Sys.getpid(), psm)
    if (is.null(.io_env[[k]])) {
        .io_env[[k]] <- tesseract::tesseract(
            "spa", options = list(tessedit_pageseg_mode = as.character(psm))
        )
    }
    .io_env[[k]]
}

# Palabras de tesseract (como su salida TSV): x, y, w, h, conf (con 6
# decimales) y texto, sin las vacías
.io_tsv <- function(img, psm = 3) {
    d <- tesseract::ocr_data(img, engine = .io_motor(psm))
    d <- d[nzchar(.py_strip(d$word)), ]
    bb <- matrix(as.integer(unlist(strsplit(d$bbox, ",", fixed = TRUE))),
                 ncol = 4, byrow = TRUE)
    data.frame(x = bb[, 1], y = bb[, 2], w = bb[, 3] - bb[, 1],
               h = bb[, 4] - bb[, 2],
               conf = as.numeric(sprintf("%.6f", d$confidence)), t = d$word,
               stringsAsFactors = FALSE)
}

# Imagen RGB (0-255, alto × ancho × 3) → gris como `convert("L")` de PIL
.io_gris <- function(a) {
    (19595 * a[, , 1] + 38470 * a[, , 2] + 7471 * a[, , 3] + 32768) %/% 65536
}

# PNG → RGB 0-255 (alto × ancho × 3); el gris se repite en los tres canales
.io_leer_png <- function(ruta) {
    im <- png::readPNG(ruta)
    if (length(dim(im)) == 2) im <- array(im, c(dim(im), 3))
    array(as.integer(round(im[, , 1:3, drop = FALSE] * 255)),
          c(dim(im)[1:2], 3L))
}

# `Image.crop()` de PIL (fuera de la imagen, negro)
.io_crop <- function(a, x0, y0, x1, y1) {
    if (y1 < y0) stop("Coordinate 'lower' is less than 'upper'")
    if (x1 < x0) stop("Coordinate 'right' is less than 'left'")
    out <- array(0L, c(y1 - y0, x1 - x0, 3))
    ys <- seq_len(y1 - y0) + y0
    xs <- seq_len(x1 - x0) + x0
    oy <- ys >= 1 & ys <= dim(a)[1]
    ox <- xs >= 1 & xs <= dim(a)[2]
    if (any(oy) && any(ox)) out[oy, ox, ] <- a[ys[oy], xs[ox], , drop = FALSE]
    out
}

# Posiciones de líneas de tabla: filas (eje 0) o columnas (eje 1) con una
# fracción alta de píxeles oscuros; centros agrupados
.io_lineas <- function(a, eje, frac = 0.45, ancho_min = 2, umbral = 140) {
    g <- .io_gris(a)
    hh <- nrow(g)
    ww <- ncol(g)
    if (!hh || !ww) return(integer(0))
    pos <- if (eje == 0) {
        which(rowSums(g[, seq(1, ww, by = 2), drop = FALSE] < umbral) >
                  frac * ww / 2) - 1L
    } else {
        which(colSums(g[seq(1, hh, by = 2), , drop = FALSE] < umbral) >
                  frac * hh / 2) - 1L
    }
    grupos <- integer(0)
    act <- integer(0)
    for (p in pos) {
        if (length(act) && p - act[length(act)] > ancho_min + 2) {
            grupos <- c(grupos, sum(act) %/% length(act))
            act <- integer(0)
        }
        act <- c(act, p)
    }
    if (length(act)) grupos <- c(grupos, sum(act) %/% length(act))
    grupos
}

# Tramo oscuro más largo de una línea, admitiendo cortes de hasta `hueco` px
# (líneas escaneadas): c(y, inicio, fin)
.io_tramo <- function(g, y, hueco = 45) {
    hh <- nrow(g)
    ww <- ncol(g)
    filas <- c(y - 1L, y, y + 1L)
    if (ww > 0 && any(filas >= hh)) stop("image index out of range")
    filas[filas < 0] <- filas[filas < 0] + hh
    xs <- which(apply(g[filas + 1L, , drop = FALSE], 2, min) < 140) - 1L
    mejor <- c(y, 0L, -1L)
    ini <- ant <- NA_integer_
    for (x in c(xs, NA_integer_)) {
        if (!is.na(x) && !is.na(ant) && x - ant <= hueco) {
            ant <- x
            next
        }
        if (!is.na(ini) && ant - ini > mejor[3] - mejor[2]) {
            mejor <- c(y, ini, ant)
        }
        ini <- ant <- x
    }
    mejor
}

.io_celda <- function(a, caja, tmp) {
    x0 <- caja[1]
    y0 <- caja[2]
    x1 <- caja[3]
    y1 <- caja[4]
    if (x1 - x0 < 20 || y1 - y0 < 15) return(list(t = "", conf = NULL))
    p <- file.path(tmp, "celda.png")
    png::writePNG(.io_crop(a, x0 + 4, y0 + 4, x1 - 4, y1 - 4) / 255, p)
    ws <- .io_tsv(p, psm = 6)
    ws <- ws[ws$conf >= 0, ]
    texto <- .py_strip(paste(ws$t, collapse = " "))
    list(t = .py_espacios(texto),
         conf = if (nrow(ws)) Reduce(`+`, ws$conf) / nrow(ws) else NULL)
}

.io_procesar <- function(pdf, salida) {
    dest <- file.path(salida, paste0(basename(pdf), ".json"))
    if (file.exists(dest)) return(dest)
    res <- list(pdf = pdf, filas = list(), estado = "sin_tabla")
    cols <- NULL
    tmp <- tempfile("ocr_")
    dir.create(tmp)
    on.exit(unlink(tmp, recursive = TRUE))
    res <- tryCatch({
        args <- c("-r", "300", "-png", "-f", "1", "-l", "2", shQuote(pdf),
                  shQuote(file.path(tmp, "p")))
        st <- system2("pdftoppm", args, stdout = FALSE, stderr = FALSE)
        if (st != 0) {
            stop(sprintf("Command '[%s]' returned non-zero exit status %d.",
                         paste0("'", c("pdftoppm", args), "'",
                                collapse = ", "), st))
        }
        paginas <- .orden_c(list.files(tmp, "^p.*\\.png$"))
        dentro <- FALSE
        for (pg in paginas) {
            ruta <- file.path(tmp, pg)
            im <- .io_leer_png(ruta)
            alto <- dim(im)[1]
            ancho <- dim(im)[2]
            ws <- .io_tsv(ruta)
            y_ini <- if (dentro) 0L else NA_integer_
            y_fin <- alto
            tl <- stringi::stri_trans_tolower(ws$t)
            for (i in seq_len(nrow(ws))) {
                t <- tl[i]
                if (!dentro && startsWith(t, "actividades") &&
                        i < nrow(ws) && startsWith(tl[i + 1], "desarrollad")) {
                    y_ini <- ws$y[i] + ws$h[i]
                    dentro <- TRUE
                } else if (dentro && !is.na(y_ini) && ws$y[i] > y_ini &&
                               (startsWith(t, "donaciones") ||
                                    grepl("^(?:ii\\.?|il\\.?|11\\.)$", t,
                                          perl = TRUE))) {
                    y_fin <- ws$y[i] - 10L
                    break
                }
            }
            if (is.na(y_ini)) next
            franja <- .io_crop(im, 0, y_ini, ancho, y_fin)
            # 1) líneas horizontales largas: arriba y abajo de la tabla
            hs <- .io_lineas(franja, 0, frac = 0.3)
            if (length(hs) < 2) next
            # 2) extensión de la tabla: el tramo oscuro continuo más largo de
            #    esas líneas; arriba y abajo, las que lo cubren casi entero
            g <- .io_gris(franja)
            tramos <- lapply(hs, function(y) .io_tramo(g, y))
            lg <- vapply(tramos, function(t) t[3] - t[2], 0)
            mx <- tramos[[which.max(lg)]]
            x_min <- mx[2]
            x_max <- mx[3]
            bordes <- vapply(tramos, `[`, 0, 1)[lg > 0.9 * (x_max - x_min)]
            if (length(bordes) < 2) next
            tabla <- .io_crop(franja, x_min, bordes[1], x_max + 1,
                              bordes[length(bordes)] + 1)
            # 3) dentro del rectángulo: columnas y filas
            vs <- .io_lineas(tabla, 1, frac = 0.5)
            hs <- .io_lineas(tabla, 0, frac = 0.33)
            franja <- tabla
            vs <- sort(unique(c(0L, vs, dim(tabla)[2] - 1L)))
            vs <- vs[c(TRUE, diff(vs) > 15)]
            if (length(hs) < 2 || length(vs) < 3) next
            for (k in seq_len(length(hs) - 1L)) {
                ya <- hs[k]
                yb <- hs[k + 1L]
                if (yb - ya < 25) next
                celdas <- lapply(seq_len(length(vs) - 1L), function(j) {
                    .io_celda(franja, c(vs[j], ya, vs[j + 1L], yb), tmp)
                })
                textos <- vapply(celdas, function(x) x$t, "")
                if (!any(nzchar(textos))) next
                if (grepl("(*UCP)(?i)per[ií]odo|empleador",
                          paste(textos, collapse = " "), perl = TRUE)) {
                    res$cabecera <- as.list(textos)
                    cols <- .io_columnas(textos)
                    next
                }
                if (is.null(cols)) next
                confs <- unlist(lapply(celdas, function(x) x$conf))
                fila <- as.list(textos[cols])
                names(fila) <- names(cols)
                if (!any(nzchar(unlist(fila[names(fila) != "periodo"])))) {
                    next
                }
                fila$confianza <- if (length(confs)) {
                    as.numeric(sprintf("%.1f", Reduce(`+`, confs) /
                                           length(confs)))
                } else NULL
                if (is.null(fila$confianza)) fila["confianza"] <- list(NULL)
                res$filas[[length(res$filas) + 1L]] <- fila
            }
            res$estado <- "leida"
            if (y_fin < alto) break
        }
        res
    }, error = function(e) {
        res$estado <- "error"
        res$error <- substr(conditionMessage(e), 1, 300)
        res
    })
    .escribir_lineas(.py_json(res), dest, eol = "")
    dest
}

# Columnas por su cabecera (lo demás, como el sello del margen, no cuenta):
# nombre → posición, en el orden en que las encontraba el Python
.io_columnas <- function(textos) {
    rx <- c(periodo = "per[ií]odo", empleador = "empleador",
            sector = "sector", descripcion = "breve|descrip")
    cols <- integer(0)
    for (i in seq_along(textos)) {
        for (k in names(rx)) {
            if (grepl(paste0("(*UCP)(?i)", rx[[k]]), textos[i], perl = TRUE)) {
                cols[k] <- i
            }
        }
    }
    cols
}
