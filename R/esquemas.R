# esquemas.R  —  Esquemas del README generados desde la documentación
#
# «Estos esquemas deben generarse desde algún archivo de documentación […]
# así los cambios se aplican sobre código cuando sucedan». Dos imágenes SVG
# en docs/img/, con el estilo de la web (Oswald, blanco y negro, sin esquinas
# redondeadas, tema oscuro automático):
#   - esquema_procesos.svg: el flujo por etapas. Sale de procesos/LEEME.md
#     (cada etapa, sus scripts y quién los llama), modelo/fuentes/carpetas.csv
#     (fuentes), inst/sql/ (migraciones) y web/_quarto.yml (pestañas).
#   - esquema_estructura.svg: carpetas y funciones. Sale de
#     docs/esquemas/carpetas.csv (qué es cada carpeta) y de lo que hay en el
#     repositorio (familias de funciones de R/, etapas, fuentes, páginas…).
# Graphviz (dot) coloca las cajas; .esq_estilo() incrusta la letra
# (docs/esquemas/oswald_*.woff2, Oswald recortada una sola vez al alfabeto
# latino, licencia OFL en docs/esquemas/OFL.txt) y el tema claro u oscuro.
# Para cambiar un esquema se cambia su documentación, nunca el SVG.

.ESQ <- list(
    tinta = "#161616", gris = "#6b6b6b", linea = "#e4e4e4", fondo = "#ffffff",
    ok = "#2e8b57"
)

.esq_html <- function(x) {
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    gsub(">", "&gt;", x, fixed = TRUE)
}

.esq_limpio <- function(x) trimws(gsub("\\*\\*|`|\\[|\\]\\([^)]*\\)", "", x))

# texto partido en líneas de como mucho n caracteres, para una celda de
# Graphviz
.esq_partir <- function(x, n = 46) {
    if (!length(x) || !nzchar(x)) return("")
    paste(.esq_html(strwrap(x, width = n)), collapse = "<BR ALIGN=\"LEFT\"/>")
}

# etapas, scripts y quién los llama, leídos de procesos/LEEME.md
.esq_etapas <- function(leeme = "procesos/LEEME.md") {
    x <- readLines(leeme, encoding = "UTF-8", warn = FALSE)
    h <- grep("^## [0-9]{2}_", x)
    fin <- c(h[-1] - 1, length(x))
    filas <- list()
    for (i in seq_along(h)) {
        etapa <- sub("^## ([0-9]{2}_[a-z]+).*$", "\\1", x[h[i]])
        titulo <- ""
        if (grepl("·", x[h[i]], fixed = TRUE)) {
            titulo <- trimws(sub("^[^·]*·", "", x[h[i]]))
        }
        cuerpo <- x[seq(h[i] + 1, fin[i])]
        tab <- grep("^\\| *`", cuerpo, value = TRUE)
        if (!length(tab)) {
            filas[[length(filas) + 1]] <- data.frame(
                etapa, titulo, archivos = NA, que = NA, quien = NA
            )
            next
        }
        for (t in tab) {
            celdas <- strsplit(sub("^\\|", "", sub("\\|\\s*$", "", t)), "|",
                               fixed = TRUE)[[1]]
            c_ <- trimws(celdas)
            a <- regmatches(c_[1], gregexpr("`[^`]+`", c_[1]))[[1]]
            filas[[length(filas) + 1]] <- data.frame(
                etapa, titulo,
                archivos = paste(gsub("`", "", a), collapse = ", "),
                que = .esq_limpio(c_[2]),
                quien = if (length(c_) >= 3) .esq_limpio(c_[3]) else NA
            )
        }
    }
    d <- do.call(rbind, filas)
    d$disparo <- ifelse(
        is.na(d$quien) | grepl("^(a mano|parado|—|-)", d$quien), "a mano",
        ifelse(grepl("servicio", d$quien), "servicio",
        ifelse(grepl("cron", d$quien), "cron",
        ifelse(grepl("diario", d$quien), "diario", "lo llama otro")))
    )
    attr(d, "texto") <- paste(x, collapse = "\n")
    d
}

# scripts de cada etapa que el LEEME no menciona (para avisar)
.esq_sin_documentar <- function(d, dir = "procesos") {
    txt <- attr(d, "texto")
    etapas <- setdiff(unique(d$etapa), "99_archivo")
    f <- unlist(lapply(etapas, function(e) {
        list.files(file.path(dir, e), pattern = "\\.(R|py|sh|qmd|js|html)$")
    }))
    citado <- vapply(f, function(z) grepl(z, txt, fixed = TRUE), TRUE)
    unique(f[!citado])
}

# las pestañas son los enlaces del menú antes de «About»
.esq_pestanas <- function(q = "web/_quarto.yml") {
    x <- readLines(q, encoding = "UTF-8", warn = FALSE)
    fin <- grep("text: About", x)[1]
    i <- grep("^\\s*- href: [a-z-]+\\.qmd\\s*$", x)
    i <- i[i < fin]
    toupper(trimws(sub("^\\s*text:\\s*", "", x[i + 1])))
}

.esq_caja <- function(cab, sub, filas = character(0), pie = NULL,
                      borde = .ESQ$tinta, discontinua = FALSE, ancho = 46,
                      px = 0) {
    tabla <- paste0(
        '<TABLE BORDER="1" CELLBORDER="0" CELLSPACING="0" CELLPADDING="2" ',
        'COLOR="%s" BGCOLOR="%s"%s%s>'
    )
    titulo <- paste0(
        '<TR><TD ALIGN="LEFT" BALIGN="LEFT" CELLPADDING="5">',
        '<FONT POINT-SIZE="17"><B>%s</B></FONT>%s</TD></TR>'
    )
    subtitulo <- '<BR ALIGN="LEFT"/><FONT POINT-SIZE="12" COLOR="%s">%s</FONT>'
    linea_pie <- paste0(
        '<TR><TD ALIGN="LEFT" BALIGN="LEFT" CELLPADDING="5">',
        '<FONT POINT-SIZE="11" COLOR="%s">%s</FONT></TD></TR>'
    )
    c(
        sprintf(tabla, borde, .ESQ$fondo,
                if (discontinua) ' STYLE="dashed"' else "",
                if (px > 0) sprintf(' WIDTH="%d"', px) else ""),
        sprintf(titulo, .esq_html(cab),
                if (nzchar(sub)) {
                    sprintf(subtitulo, .ESQ$gris, .esq_partir(sub, ancho))
                } else {
                    ""
                }),
        filas, if (!is.null(pie)) sprintf(linea_pie, .ESQ$gris, pie),
        if (is.null(pie) && length(filas)) '<TR><TD HEIGHT="4"></TD></TR>',
        "</TABLE>"
    )
}

.esq_fila_script <- function(archivos, disparo, quien) {
    # quién lo llama: el primer script citado (solo su nombre) o, si no hay,
    # el texto tal cual, corto
    s <- regmatches(quien, regexpr("[A-Za-z0-9_./-]+\\.(R|py|sh)", quien))
    otro <- if (length(s)) {
        basename(s)
    } else {
        substr(sub("[,;].*$", "", quien), 1, 28)
    }
    marca <- switch(disparo,
                    servicio = "servicio", cron = "cron", diario = "diario",
                    paste("←", otro))
    fila <- paste0(
        '<TR><TD ALIGN="LEFT" BALIGN="LEFT" CELLPADDING="5">',
        '<FONT POINT-SIZE="13">%s</FONT>  ',
        '<FONT POINT-SIZE="11" COLOR="%s">%s</FONT></TD></TR>'
    )
    color <- if (disparo %in% c("servicio", "cron")) .ESQ$ok else .ESQ$gris
    sprintf(fila, .esq_partir(archivos, 44), color, .esq_html(marca))
}

# letra y tema de la web sobre el SVG de Graphviz. Las reglas de CSS mandan
# sobre los atributos de color que escribe Graphviz, así que cada color de
# .ESQ pasa a una variable que @media cambia en tema oscuro.
.esq_estilo <- function(ent, sal, dir_fuente = "docs/esquemas") {
    svg <- paste(readLines(ent, warn = FALSE, encoding = "UTF-8"),
                 collapse = "\n")
    # comentarios de Graphviz (versión, nombre) y títulos internos de nodos
    svg <- gsub("(?s)<!--.*?-->\n?", "", svg, perl = TRUE)
    svg <- gsub("<title>[^<]*</title>\n?", "", svg, perl = TRUE)
    b64 <- function(peso) {
        f <- file.path(dir_fuente, sprintf("oswald_%d.woff2", peso))
        jsonlite::base64_enc(readBin(f, "raw", file.size(f)))
    }
    var <- c(tinta = "ink", gris = "sec", linea = "line", fondo = "bg",
             ok = "ok")
    reglas <- paste(sprintf(
        '[fill="%1$s"]{fill:var(--%2$s)}[stroke="%1$s"]{stroke:var(--%2$s)}',
        unlist(.ESQ[names(var)]), var
    ), collapse = "")
    fuente <- paste0(
        '@font-face{font-family:"OswaldR";font-weight:%d;',
        'src:url(data:font/woff2;base64,%s) format("woff2")}'
    )
    css <- paste0(
        "<style>",
        paste(sprintf(fuente, c(300, 500), c(b64(300), b64(500))),
              collapse = ""),
        "svg{--bg:#ffffff;--ink:#161616;--sec:#6b6b6b;--line:#e4e4e4;",
        "--ok:#2e8b57}",
        "@media (prefers-color-scheme:dark){svg{--bg:#121212;--ink:#ececec;",
        "--sec:#9a9a9a;--line:#2a2a2a;--ok:#4cae7c}}",
        'text{font-family:"OswaldR","Oswald","Arial Narrow",sans-serif;',
        'font-weight:300}text[font-weight="bold"]{font-weight:500}',
        reglas, "</style>"
    )
    sustituto <- paste0("\\1", gsub("\\", "\\\\", css, fixed = TRUE))
    svg <- sub("(<svg\\b[^>]*>)", sustituto, svg, perl = TRUE)
    writeLines(svg, sal, useBytes = TRUE)
}

#' Texto DOT del esquema de procesos
#' @param d Etapas de `.esq_etapas()`.
#' @return Cadena DOT.
#' @keywords internal
esquema_procesos_dot <- function(d = .esq_etapas()) {
    cat_ <- utils::read.csv("modelo/fuentes/carpetas.csv",
                            colClasses = "character", encoding = "UTF-8")
    pri <- cat_[cat_$tipo == "primaria", ]
    migraciones <- list.files("inst/sql", pattern = "^[0-9]{3}_.*\\.sql$")
    v_bd <- max(as.integer(substr(migraciones, 1, 3)))
    # columna central, recta (group)
    principal <- c("fuentes", "e10", "e20", "e30", "e40", "web", "servidor")
    nodo <- function(id, cuerpo) {
        sprintf("  %s [%slabel=<%s>];", id,
                if (id %in% principal) "group=m, " else "",
                paste(cuerpo, collapse = ""))
    }
    etapas <- unique(d$etapa)
    linea <- intersect(
        c("10_recoger", "20_transcribir", "30_analizar", "40_publicar"), etapas
    )
    lados <- intersect(c("00_cuadernos", "80_atender", "90_mantener"), etapas)
    etapa_nodo <- function(e) {
        s <- d[d$etapa == e, ]
        vivo <- s[!is.na(s$archivos) & s$disparo != "a mano", ]
        n_mano <- sum(!is.na(s$archivos) & s$disparo == "a mano")
        cab <- toupper(sub("^([0-9]{2})_(.*)$", "\\1 · \\2", e))
        .esq_caja(
            cab, s$titulo[1],
            unlist(Map(.esq_fila_script, vivo$archivos, vivo$disparo,
                       vivo$quien)),
            pie = if (n_mano) {
                sprintf("y %d más que se lanzan a mano", n_mano)
            },
            discontinua = e %in% c("00_cuadernos", "80_atender", "90_mantener"),
            px = if (e %in% linea) 360 else 250
        )
    }
    id <- function(e) paste0("e", substr(e, 1, 2))
    gris <- function(desde, hasta) {
        sprintf('  %s -> %s [style=dashed, color="%s", weight=0];',
                desde, hasta, .ESQ$gris)
    }

    fuentes_fila <- sprintf(paste0(
        '<TR><TD ALIGN="LEFT" BALIGN="LEFT" CELLPADDING="5">',
        '<FONT POINT-SIZE="13"><B>%d carpetas</B> · %d se actualizan solas',
        " · %d conjuntos de referencia</FONT>",
        '<BR ALIGN="LEFT"/><FONT POINT-SIZE="11" COLOR="%s">%s</FONT>',
        "</TD></TR>"
    ),
    nrow(pri), sum(pri$estado == "vivo"), sum(cat_$tipo == "referencia"),
    .ESQ$gris, .esq_partir(paste(pri$carpeta, collapse = " · "), 64))
    web_fila <- sprintf(paste0(
        '<TR><TD ALIGN="LEFT" CELLPADDING="5">',
        '<FONT POINT-SIZE="13">%s</FONT></TD></TR>'
    ), .esq_html(paste(.esq_pestanas(), collapse = " · ")))

    c(
        sprintf(paste0(
            "digraph procesos {\n",
            '  graph [rankdir=TB, bgcolor="%s", nodesep=0.5, ranksep=0.45, ',
            'fontname="Oswald", pad=0.3];'
        ), .ESQ$fondo),
        sprintf(paste0(
            '  node [shape=plain, fontname="Oswald", fontcolor="%s"];\n',
            '  edge [color="%s", arrowsize=0.7, penwidth=1.3, weight=10];'
        ), .ESQ$tinta, .ESQ$tinta),
        nodo("fuentes", .esq_caja(
            "FUENTES",
            paste("Fuentes primarias archivadas con sha256 y fecha,",
                  "respetando robots.txt"),
            fuentes_fila, px = 360
        )),
        vapply(c(linea, lados), function(e) nodo(id(e), etapa_nodo(e)), ""),
        nodo("base", .esq_caja(
            "BASE SQLITE",
            sprintf(paste(
                "data/realidad.sqlite · esquema v%d (inst/sql/). Recoger,",
                "transcribir y analizar escriben; publicar lee. Todo entra",
                "como candidato y deja rastro"
            ), v_bd),
            ancho = 40, px = 250
        )),
        nodo("web", .esq_caja(
            "WEB ESTÁTICA",
            paste("Quarto: solo lo que sale de las vistas públicas,",
                  "en JSON y Parquet"),
            web_fila, px = 360
        )),
        nodo("servidor", .esq_caja(
            "SERVIDOR APARTE",
            paste("Recibe la web cada hora; el equipo de trabajo no sirve",
                  "nada a internet"),
            ancho = 70, px = 360
        )),
        sprintf("  fuentes -> %s;", id(linea[1])),
        sprintf("  %s -> %s;", id(linea[-length(linea)]), id(linea[-1])),
        sprintf("  %s -> web -> servidor;", id(linea[length(linea)])),
        gris("e30", "base"), gris("base", "e40"),
        if ("00_cuadernos" %in% lados) gris("e00", "base"),
        if ("80_atender" %in% lados) gris("web", "e80"),
        "  { rank=same; e30; base; }",
        if ("00_cuadernos" %in% lados) "  { rank=same; e10; e00; }",
        if ("90_mantener" %in% lados) "  { rank=same; e40; e90; }",
        if ("80_atender" %in% lados) "  { rank=same; web; e80; }",
        "}"
    ) |> paste(collapse = "\n")
}

# archivos de una carpeta que entran en el repositorio (los que git no
# ignora)
.esq_git <- function(carpeta) {
    f <- suppressWarnings(system2(
        "git",
        c("ls-files", "-co", "--exclude-standard", "--", shQuote(carpeta)),
        stdout = TRUE, stderr = FALSE
    ))
    if (length(f)) f else list.files(carpeta, recursive = TRUE,
                                     full.names = TRUE)
}

# lo que hay dentro de cada carpeta, contado del repositorio
.esq_dentro <- function(carpeta, publica = TRUE) {
    switch(
        carpeta,
        R = {
            f <- sub("\\.R$", "", list.files("R", pattern = "\\.R$"))
            fam <- sort(table(sub("_.*$", "", f)), decreasing = TRUE)
            ex <- readLines("NAMESPACE", warn = FALSE)
            sprintf(
                "%d archivos · %d funciones exportadas. Familias: %s",
                length(f), sum(grepl("^export\\(", ex)),
                paste(sprintf("%s %d", names(fam)[fam >= 3], fam[fam >= 3]),
                      collapse = " · ")
            )
        },
        procesos = {
            e <- list.dirs("procesos", recursive = FALSE, full.names = FALSE)
            e <- sort(e[grepl("^[0-9]{2}_", e)])
            n <- vapply(e, function(z) {
                sum(grepl("\\.(R|py|sh|qmd)$",
                          .esq_git(file.path("procesos", z))))
            }, 0L)
            paste(sprintf("%s (%d)", e, n), collapse = " · ")
        },
        fuentes = {
            c_ <- utils::read.csv("modelo/fuentes/carpetas.csv",
                                  colClasses = "character",
                                  encoding = "UTF-8")
            sprintf(
                "%d primarias y %d de referencia, cada una con su %s",
                sum(c_$tipo == "primaria"), sum(c_$tipo == "referencia"),
                "LEEME.md generado"
            )
        },
        data = {
            x <- grep("^\\| `[a-z_]+/` ",
                      readLines("data/LEEME.md", warn = FALSE,
                                encoding = "UTF-8"),
                      value = TRUE)
            paste("realidad.sqlite ·",
                  paste(sub("^\\| `([a-z_]+/)`.*$", "\\1", x),
                        collapse = " · "))
        },
        web = sprintf(
            "%d páginas .qmd · pestañas: %s",
            length(list.files("web", pattern = "\\.qmd$")),
            paste(.esq_pestanas(), collapse = " · ")
        ),
        inst = {
            m <- list.files("inst/sql", pattern = "^[0-9]{3}_")
            sprintf("%d migraciones en sql/, hasta la %s",
                    length(m), max(substr(m, 1, 3)))
        },
        man = sprintf("%d páginas de ayuda",
                      length(list.files("man", pattern = "\\.Rd$"))),
        {
            f <- if (publica) {
                .esq_git(carpeta)
            } else {
                list.files(carpeta, recursive = TRUE, full.names = TRUE)
            }
            rel <- sub(paste0("^", carpeta, "/"), "", f)
            sub <- sort(unique(sub("/.*$", "", rel[grepl("/", rel)])))
            sub <- sub[!grepl("^[_.]", sub)]
            if (length(sub)) {
                sprintf("%d archivos · %s", length(f),
                        paste(sub, collapse = " · "))
            } else {
                sprintf("%d archivos", length(f))
            }
        }
    )
}

#' Texto DOT del esquema de estructura
#' @param catalogo CSV con una fila por carpeta de la raíz.
#' @return Cadena DOT.
#' @keywords internal
esquema_estructura_dot <- function(catalogo = "docs/esquemas/carpetas.csv") {
    c_ <- utils::read.csv(catalogo, colClasses = "character",
                          encoding = "UTF-8")
    c_ <- c_[c_$mostrar == "si" & dir.exists(c_$carpeta), ]
    br <- '<BR ALIGN="LEFT"/>'
    plantilla <- paste0(
        '<TABLE BORDER="1" CELLBORDER="0" CELLPADDING="8" COLOR="%s" ',
        'BGCOLOR="%s" WIDTH="250"%s><TR>',
        '<TD ALIGN="LEFT" BALIGN="LEFT" VALIGN="TOP">',
        '<FONT POINT-SIZE="17"><B>%s/</B></FONT>%s',
        '<FONT POINT-SIZE="12" COLOR="%s">%s</FONT>%s%s',
        '<FONT POINT-SIZE="11" COLOR="%s">%s</FONT>%s</TD></TR></TABLE>'
    )
    privada <- paste0(
        '%s%s<FONT POINT-SIZE="11" COLOR="%s">',
        "<I>solo en local, no se publica</I></FONT>"
    )
    tarjeta <- function(i) {
        pub <- c_$publica[i] == "si"
        sprintf(
            plantilla,
            .ESQ$tinta, .ESQ$fondo, if (pub) "" else ' STYLE="dashed"',
            .esq_html(c_$carpeta[i]), br,
            .ESQ$gris, .esq_partir(c_$resumen[i], 44), br, br,
            .ESQ$gris, .esq_partir(.esq_dentro(c_$carpeta[i], pub), 52),
            if (pub) "" else sprintf(privada, br, br, .ESQ$gris)
        )
    }
    t <- vapply(seq_len(nrow(c_)), tarjeta, "")
    ncol <- 3
    filas <- split(t, ceiling(seq_along(t) / ncol))
    celda <- '<TD VALIGN="TOP" ALIGN="LEFT" HEIGHT="1">%s</TD>'
    celdas <- vapply(filas, function(r) {
        paste0("<TR>", paste(sprintf(celda, r), collapse = ""), "</TR>")
    }, "")
    sprintf(paste0(
        "digraph estructura {\n",
        '  graph [bgcolor="%s", pad=0.3];\n',
        '  node [shape=plain, fontname="Oswald", fontcolor="%s"];\n',
        '  todo [label=<<TABLE BORDER="0" CELLSPACING="14" CELLPADDING="0">',
        "%s</TABLE>>];\n",
        "}"
    ), .ESQ$fondo, .ESQ$tinta, paste(celdas, collapse = ""))
}

#' Genera los esquemas del README (procesos y estructura)
#'
#' Escribe `docs/img/esquema_procesos.svg` y `docs/img/esquema_estructura.svg`
#' desde la documentación (`procesos/LEEME.md`, `docs/esquemas/carpetas.csv`,
#' fichas de fuentes, migraciones y pestañas). Solo reescribe un SVG si
#' cambia. Avisa de scripts que el LEEME de procesos no menciona y de
#' carpetas de la raíz que faltan en `docs/esquemas/carpetas.csv`.
#' @param dir Carpeta de salida.
#' @return Invisible: vector de avisos.
#' @export
esquemas_generar <- function(dir = "docs/img") {
    stopifnot(nzchar(Sys.which("dot")))
    d <- .esq_etapas()
    c_ <- utils::read.csv("docs/esquemas/carpetas.csv",
                          colClasses = "character", encoding = "UTF-8")
    raiz <- list.dirs(".", recursive = FALSE, full.names = FALSE)
    raiz <- raiz[!grepl("^\\.", raiz)]
    avisos <- c(
        sprintf("script sin documentar en procesos/LEEME.md: %s",
                .esq_sin_documentar(d)),
        sprintf("carpeta de la raíz sin fila en docs/esquemas/carpetas.csv: %s",
                setdiff(raiz, c_$carpeta))
    )
    esquemas <- list(
        c("esquema_procesos", esquema_procesos_dot(d)),
        c("esquema_estructura", esquema_estructura_dot())
    )
    for (e in esquemas) {
        tmp <- tempfile(fileext = ".dot")
        svg0 <- tempfile(fileext = ".svg")
        svg1 <- tempfile(fileext = ".svg")
        writeLines(e[2], tmp, useBytes = TRUE)
        st <- system2("dot", c("-Tsvg", shQuote(tmp), "-o", shQuote(svg0)))
        if (st != 0) {
            stop("dot falló con ", e[1])
        }
        .esq_estilo(svg0, svg1)
        dest <- file.path(dir, paste0(e[1], ".svg"))
        igual <- file.exists(dest) &&
            identical(unname(tools::md5sum(dest)), unname(tools::md5sum(svg1)))
        if (!igual) file.copy(svg1, dest, overwrite = TRUE)
        unlink(c(tmp, svg0, svg1))
    }
    for (a in avisos) message("esquemas_generar: ", a)
    invisible(avisos)
}
