# Web sin terceros (2026-11-17, encargo del usuario; asistente:claude, sin
# verificar). Pasado de _sin_terceros.py a R el 2026-11-25 (usuario: «pasa a R
# los scripts de Python»), con el mismo resultado comprobado.
#
# Lo llama Quarto al acabar cada render (`post-render` de web/_quarto.yml),
# también el de una sola página. Trabaja solo sobre la salida (_site, o
# QUARTO_PROJECT_OUTPUT_DIR); nunca toca las fuentes.
#
# 1. Comprueba el sha256 de las copias locales de terceros (estilo/terceros/:
#    d3, htl, marked, Inputs, MathJax y Oswald). Si alguno no coincide, falla:
#    mejor una página sin gráficos que código cambiado.
# 2. Hace que el runtime de OJS (site_libs/quarto-ojs/quarto-ojs-runtime.js,
#    que Quarto vuelve a copiar en cada render) busque las bibliotecas en
#    estilo/terceros/npm/ en vez de en cdn.jsdelivr.net y unpkg.com.
# 3. Quita el polyfill de cdnjs que la plantilla de Quarto pone junto a
#    MathJax (MathJax 3 no lo necesita).
# 4. Quita cualquier @import remoto de las hojas de site_libs (segunda barrera:
#    la primera es $web-font-path en estilo/fuentes.scss).
# 5. Cambia los onclick en línea de Quarto (menú y modo oscuro) por
#    data-onclick-quitado (estilo/seguridad.html los atiende).
# 6. Comprueba que ninguna página renderizada carga scripts, hojas o fuentes
#    de otro origen. Si alguno queda, falla.
# 7. Quita el código fuente oculto de las celdas OJS con `echo: false`
#    (<div class="sourceCode cell-code hidden">): Quarto lo escribe igual y
#    el runtime no lo usa (ejecuta ojs-module-contents). Eran ~1 MB por
#    página en HACEN y DICEN (2026-11-30, revisión de web/; comprobado con
#    render y captura).
# 8. Si este render incluye about.html, escribe datos/bienvenida.json (en
#    web/datos y en la salida) con el bloque #mensaje de About y su huella:
#    el aviso de bienvenida (estilo/bienvenida.html) lee ese JSON de 3 KB en
#    vez de about.html entero (263 KB). 2026-11-30, revisión de web/.
# Las imágenes de terceros (fotos de Commons, del Congreso…) no se tocan aquí:
# van en los datos.

salida <- Sys.getenv("QUARTO_PROJECT_OUTPUT_DIR", "_site")
if (!nzchar(salida)) salida <- "_site"
terceros <- "estilo/terceros"
# copias sin modificar, versión fija (LEEME.txt de estilo/terceros)
sha256 <- c(
    "npm/d3@7.8.5/dist/d3.min.js" =
        "d6b03aefc9f6c44c7bc78713679c78c295028fa914319119e5cc4b4954855b1c",
    "npm/htl@0.3.1/dist/htl.min.js" =
        "87517615f7162564c1faf09ed4a06384d15584bb2e1b4fe5153025d35afbee0d",
    "npm/marked@0.3.12/marked.min.js" =
        "fb396bdc7fd07201ced045f8b489eac118f267d1194d55dfb97189685a16c82b",
    "npm/@observablehq/inputs@0.10.6/dist/inputs.min.js" =
        "c2904b57007c2f75c6668e14d1801bf1c20ae76889abf3238dee13ed1e504bd5",
    "mathjax/tex-svg-full.js" =
        "a4354ff94fd868aea0cc6eaaa79a57fda0588646fc46ee3700a349ee0a11cbe6",
    "fuentes/Oswald-wght.ttf" =
        "5b38c246e255a12f5712d640d56bcced0472466fc68983d2d0410ec0457c2817"
)
# runtime de OJS: origen de los módulos (d3-require) y del `require` de la
# biblioteca estándar
local <- 'new URL("../../estilo/terceros/npm/", import.meta.url).href'
parches <- list(
    c('function resolveFrom(origin = "https://cdn.jsdelivr.net/npm/"',
      paste0("function resolveFrom(origin = ", local)),
    c('return "https://unpkg.com/" + name;',
      paste0("return ", local, " + name;"))
)
# onclick en línea que escribe Quarto (menú móvil y modo oscuro): con
# script-src-attr 'none' el navegador avisa ya al leer la página
onclick_quarto <- paste0(
    '(<(?:button|a)\\b[^>]*\\bclass="[^"]*\\b',
    '(?:navbar-toggler|quarto-color-scheme-toggle)\\b[^"]*"[^>]*?)',
    '\\s+onclick="[^"]*"'
)
oculto <- paste0('(?s)<div class="sourceCode cell-code hidden"[^>]*>',
                 '.*?</pre></div>\\n?')
polyfill <- paste0('[ \\t]*<script src="https://cdnjs\\.cloudflare\\.com/',
                   'polyfill/[^"]*"></script>\\n?')
# @import "https://…"; @import url("https://…"); @import url(https://…);
# (las URL de Google Fonts llevan «;» dentro)
import_remoto <- paste0(
    "@import\\s*(?:url\\(\\s*)?(?:\"(?:https?:)?//[^\"]*\"|",
    "'(?:https?:)?//[^']*'|(?:https?:)?//[^)\\s]*)\\s*\\)?[^;]*;"
)
tercero_html <- paste0('(?i)<(?:script|link)\\b[^>]*\\b(?:src|href)=',
                       '"(?:https?:)?//[^"]+"[^>]*>')
cdn <- paste0("https?://(?:cdn\\.jsdelivr\\.net|cdnjs\\.cloudflare\\.com|",
              "unpkg\\.com|fonts\\.(?:googleapis|gstatic)\\.com|esm\\.sh|",
              "cdn\\.skypack\\.dev)")

errores <- character()
# como Python en modo texto: saltos de línea \r\n y \r leídos como \n
leer <- function(p) {
    s <- rawToChar(readBin(p, "raw", file.size(p)))
    Encoding(s) <- "UTF-8"
    gsub("\r\n?", "\n", s, useBytes = TRUE)
}
escribir <- function(p, s) {
    tmp <- paste0(p, ".tmp_sin_terceros")
    writeBin(charToRaw(enc2utf8(s)), tmp)
    invisible(file.rename(tmp, p))
}
rel <- function(p) sub(paste0("^", salida, "/"), "", p)

# 1. integridad (en la salida, que es lo que se sirve; si no se copió, en la
# fuente)
for (r in names(sha256)) {
    ps <- file.path(c(file.path(salida, terceros), terceros), r)
    p <- ps[file.exists(ps)][1]
    if (is.na(p)) {
        errores <- c(errores, paste0("falta ", terceros, "/", r))
    } else if (digest::digest(file = p, algo = "sha256") != sha256[[r]]) {
        errores <- c(errores, paste0("sha256 distinto: ", p))
    }
}

# 2. runtime de OJS
rt <- file.path(salida, "site_libs", "quarto-ojs", "quarto-ojs-runtime.js")
if (file.exists(rt)) {
    s <- leer(rt)
    s2 <- s
    for (pp in parches) {
        if (grepl(pp[1], s2, fixed = TRUE)) {
            s2 <- gsub(pp[1], pp[2], s2, fixed = TRUE)
        } else if (!grepl(pp[2], s2, fixed = TRUE)) {
            errores <- c(errores, paste0(
                "el runtime de OJS cambió (¿otra versión de Quarto?); ",
                "no encuentro: ", substr(pp[1], 1, 50)
            ))
        }
    }
    if (!identical(s2, s)) escribir(rt, s2)
}

# 3 y 5. páginas: las de este render (o todas si no se sabe cuáles)
lista <- Sys.getenv("QUARTO_PROJECT_OUTPUT_FILES", NA)
fl <- Sys.getenv("QUARTO_USE_FILE_FOR_PROJECT_OUTPUT_FILES")
if (is.na(lista) && nzchar(fl)) lista <- leer(fl)
if (!is.na(lista) && nzchar(lista)) {
    paginas <- grep("\\.html$", strsplit(lista, "\r?\n")[[1]], value = TRUE)
} else {
    paginas <- list.files(salida, "\\.html$", recursive = TRUE,
                          full.names = TRUE, all.files = TRUE)
    paginas <- paginas[!grepl("^(datos|site_libs)", rel(dirname(paginas)))]
}
n_poly <- 0
n_oculto <- 0
for (p in paginas) {
    if (!file.exists(p)) next
    s <- leer(p)
    k <- lengths(regmatches(s, gregexpr(polyfill, s, perl = TRUE)))
    s2 <- gsub(polyfill, "", s, perl = TRUE)
    t0 <- nchar(s2, "bytes")
    s2 <- gsub(oculto, "", s2, perl = TRUE)
    n_oculto <- n_oculto + t0 - nchar(s2, "bytes")
    s2 <- gsub(onclick_quarto, '\\1 data-onclick-quitado="1"', s2, perl = TRUE)
    if (!identical(s2, s)) {
        escribir(p, s2)
        n_poly <- n_poly + k
    }
    for (et in regmatches(s2, gregexpr(tercero_html, s2, perl = TRUE))[[1]]) {
        if (grepl('rel="(?:canonical|alternate)"', et, perl = TRUE)) next
        errores <- c(errores, paste0(rel(p), ": recurso de otro origen: ",
                                     substr(et, 1, 120)))
    }
}

# 4 y 5. hojas y scripts de site_libs
for (p in list.files(file.path(salida, "site_libs"), recursive = TRUE,
                     full.names = TRUE, all.files = TRUE)) {
    if (endsWith(p, ".css")) {
        s <- leer(p)
        s2 <- gsub(import_remoto, "", s, perl = TRUE)
        if (!identical(s2, s)) escribir(p, s2)
        if (grepl(paste0("url\\(\\s*[\"']?(?:https?:)?//|",
                         "@import\\s*[\"']?(?:https?:)?//"), s2, perl = TRUE)) {
            errores <- c(errores,
                         paste0(rel(p), ": url() o @import de otro origen"))
        }
    } else if (endsWith(p, ".js") && grepl(cdn, leer(p), perl = TRUE)) {
        errores <- c(errores, paste0(rel(p), ": nombra un CDN de terceros"))
    }
}

# 8. aviso de bienvenida
ab <- file.path(salida, "about.html")
if (file.exists(ab) && "about.html" %in% basename(paginas)) {
    nodo <- xml2::xml_find_first(xml2::read_html(ab), "//*[@id='mensaje']")
    if (inherits(nodo, "xml_missing")) {
        errores <- c(errores, "about.html sin bloque #mensaje (bienvenida)")
    } else {
        texto <- trimws(xml2::xml_text(nodo))
        bv <- jsonlite::toJSON(list(
            huella = substr(digest::digest(texto, "sha256",
                                           serialize = FALSE), 1, 12),
            html = paste(vapply(xml2::xml_contents(nodo), as.character, ""),
                         collapse = "")
        ), auto_unbox = TRUE)
        for (d in c("datos", file.path(salida, "datos"))) {
            dir.create(d, showWarnings = FALSE, recursive = TRUE)
            escribir(file.path(d, "bienvenida.json"), bv)
        }
    }
}

if (length(errores)) {
    for (e in utils::head(errores, 30)) message("sin_terceros: ", e)
    stop("sin_terceros: la web cargaría código o estilos de terceros ",
         "(ver arriba)", call. = FALSE)
}
cat("sin_terceros: ", length(paginas), " páginas sin recursos de terceros",
    if (n_poly) paste0(" (", n_poly, " polyfill quitados)"),
    if (n_oculto) paste0("; ", round(n_oculto / 1024), " KB de código OJS ",
                         "oculto quitados"),
    "; OJS, MathJax y Oswald desde la propia web\n", sep = "")
