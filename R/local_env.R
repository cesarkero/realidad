# Valores de este equipo (notas/plan_repositorio.md, «Parámetros locales
# centralizados»).
# Lee procesos/local.env.sh (fuera de git; plantilla documentada en
# procesos/local.env.ejemplo.sh): rutas, IP, puertos, alias ssh y carpetas
# remotas, nunca claves (esas siguen en $REALIDAD_PRIVADO/.env).
#
# Formato: NOMBRE="valor", una por línea, sin órdenes; lo leen igual el
# shell (con «.»), Python (como texto, p. ej. vigia.py) y R (aquí). Como en
# vigia.py, una variable del entorno manda sobre el archivo.
#
# Solo R base: los scripts que no cargan el paquete (p. ej.
# procesos/90_mantener/aligerar.R) lo usan con source("R/local_env.R").

# Valor de `nombre`; `defecto` si no está o está vacío. Sin `nombre`,
# todos los del archivo como vector con nombres.
.local_env <- function(nombre = NULL, defecto = "",
                       raiz = getOption("realidad.raiz", getwd())) {
    f <- file.path(raiz, "procesos", "local.env.sh")
    v <- character(0)
    if (file.exists(f)) {
        l <- trimws(readLines(f, warn = FALSE, encoding = "UTF-8"))
        l <- l[grepl("^[A-Za-z_][A-Za-z0-9_]*=", l)]
        k <- sub("=.*$", "", l)
        x <- sub("^[^=]*=", "", l)
        # comentario al final solo fuera de comillas: VAR="a#b"  # nota
        x <- ifelse(grepl("^\"", x), sub("^\"([^\"]*)\".*$", "\\1", x),
             ifelse(grepl("^'", x), sub("^'([^']*)'.*$", "\\1", x),
                    trimws(sub("\\s#.*$", "", x))))
        v <- stats::setNames(x, k)
    }
    if (is.null(nombre)) return(v)
    e <- Sys.getenv(nombre)
    if (nzchar(e)) return(e)
    r <- unname(v[nombre])
    if (length(r) && !is.na(r) && nzchar(r)) r else defecto
}
