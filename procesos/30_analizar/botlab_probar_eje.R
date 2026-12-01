# Probar un cambio de eje de SOCIESCORE en minutos, sin escribir nada publicado
# (2026-11-21, usuario; asistente:claude, sin verificar). Recalcula solo la
# huella (ejes y nota) con
# `botlab_exportar_perfiles(solo_huella = TRUE, cache = NULL)` y la compara con
# la base (la misma exportación sin opciones). Primera vez ~2-3 min; con la
# caché auxiliar (normalizado, argumentario, datos personales) ~1 min.
#
# Uso (desde la raíz del proyecto):
#   Rscript procesos/30_analizar/botlab_probar_eje.R --nombre=v48_tono
#   [--opciones=ruta.R] [--raiz=dir] [--casos=Perfil-XXXXXX,Perfil-YYYYYY]
#   [--nucleos=10] [--rehacer-base]
#   --nombre     etiqueta de la variante (carpeta
#                data/botlab/prueba_eje/<nombre>/). Sin ella, «prueba».
#   --opciones   fichero R que se ejecuta antes de calcular: aquí van los
#                parámetros del eje, p. ej.
#                  options(botlab.v40 = list(tono_u = 0.4)); options(botlab.v35
#                  = list(dial_host = 0)) options(botlab.peso_cpu =
#                  "ruta/peso_cpu.tsv"); options(botlab.lenguaje =
#                  "ruta/mensajes.tsv")
#                (más las de `.BL40()`/`.BL35()` en R/botlab.R). Varias
#                variantes = varios ficheros y varios --nombre.
#   --raiz       árbol alternativo (copia de R/ y modelo/ con enlaces a data/)
#                para probar código o léxicos nuevos sin tocar el paquete; por
#                defecto, el actual.
#   --casos      seudónimos que se imprimen antes/después.
#   --umbral=0.5 puntos de eje que cuentan como cambio; --comparar: no
#   recalcula, vuelve a comparar con el hu.rds guardado.
#   --contra=<variante>  compara con el hu.rds de esa variante en vez de con la
#                        base (efecto de añadir un cambio a un paquete).
#   --rehacer-base  vuelve a calcular la base (hazlo si cambian los mensajes, el
#                   código o las reglas definitivas).
# Salida (solo en data/botlab/prueba_eje/): base.rds (la base),
# <nombre>/{hu.rds, prueba_eje.tsv, resumen.txt}. `prueba_eje.tsv`: una fila por
# cuenta cuyo eje, nota o letra cambia (seudónimo, antes y después por eje, nota
# y letra). No toca web/datos, el caché de perfiles ni la base de datos
# (lectura).
suppressMessages(library(data.table))
arg <- commandArgs(TRUE)
val <- function(k,
                def = NA_character_) { z <- grep(paste0("^--", k, "="), arg,
                                                 value = TRUE)
                                                 if (length(z))
                                                 sub(paste0("^--", k, "="), "",
                                                 z[1]) else def }
raiz0 <- normalizePath(".")
nombre <- val("nombre", "prueba"); opc <- val("opciones")
nuc <- as.integer(val("nucleos", "10"))
casos <- strsplit(val("casos", ""), ",")[[1]]
if (is.na(nuc) || nuc < 1L ||
    nuc > 10L) stop("--nucleos entre 1 y 10 (la máquina se satura con más)")
raiz <- val("raiz", raiz0); out <- file.path(raiz0, "data/botlab/prueba_eje")
aux <- file.path(out, "aux")
dir.create(file.path(out, nombre), showWarnings = FALSE, recursive = TRUE)
if (!is.na(opc)) opc <- normalizePath(opc, mustWork = TRUE)
# puntos de eje a partir de los cuales una cuenta «cambia» (el suavizado hacia
# la media mueve a todas unas décimas)
umbral <- as.numeric(val("umbral", "0.5"))
ejes <- c("variedad", "tono", "elaboracion", "participacion", "amplitud")

calcular <- function(opciones) {
  setwd(raiz); on.exit(setwd(raiz0))
  suppressMessages(devtools::load_all(".", quiet = TRUE))
  options(botlab.cache_aux = aux)
  if (!is.na(opciones)) source(opciones, local = FALSE, encoding = "UTF-8")
  con <- DBI::dbConnect(RSQLite::SQLite(), "data/realidad.sqlite",
                        flags = RSQLite::SQLITE_RO)
                        on.exit(DBI::dbDisconnect(con), add = TRUE)
  t0 <- Sys.time()
  hu <- botlab_exportar_perfiles(con, dir = file.path(tempdir(), "bl"),
                                 nucleos = nuc, cache = NULL,
                                 solo_huella = TRUE)
  message(sprintf("PRUEBA huella calculada en %.0f s",
                  as.numeric(Sys.time() - t0, units = "secs")))
  as.data.table(hu)
}
f_base <- file.path(out, "base.rds")
if ("--rehacer-base" %in% arg ||
    !file.exists(f_base)) { message(paste0("PRUEBA: calculando la base (sin ",
                                           "opciones)"))
                                           saveRDS(calcular(NA_character_),
                                                   f_base)
                                                   options(botlab.v40 = NULL,
                                                   botlab.v35 = NULL,
                                                   botlab.peso_cpu = NULL,
                                                   botlab.lenguaje = NULL) }
# comparar con otra variante ya calculada en vez de con la base (efecto de
# añadir un cambio a un paquete)
contra <- val("contra")
A <- if (!is.na(contra)) readRDS(file.path(out, contra,
                                           "hu.rds")) else readRDS(f_base)
f_hu <- file.path(out, nombre, "hu.rds")
if ("--comparar" %in% arg &&
    file.exists(f_hu)) B <- readRDS(f_hu) else if (!identical(nombre,
    "base")) { B <- calcular(opc); saveRDS(B, f_hu) } else B <- A

sdt <- fread(file.path(raiz0, "data/botlab/seudonimos.tsv"), encoding = "UTF-8",
             colClasses = "character")
seud <- setNames(sdt$seudonimo, sdt$id_red)
cols <- c(ejes, "puntos", "nota", "n_texto")
m <- merge(A[, c("autor", cols), with = FALSE],
           B[, c("autor", cols), with = FALSE], by = "autor",
           suffixes = c("_antes", "_despues"), all = TRUE)
m[, seudonimo := unname(seud[autor])]
cambia <- function(a, b) !(is.na(a) & is.na(b)) &
    (is.na(a) != is.na(b) | abs(a - b) >= umbral)
for (e in c(ejes, "puntos")) m[, (paste0("d_", e)) := get(paste0(e,
            "_despues")) - get(paste0(e, "_antes"))]
m[, algo := Reduce(`|`,
                   lapply(c(ejes, "puntos"),
                          function(e) cambia(get(paste0(e, "_antes")),
                                             get(paste0(e, "_despues")))))
   | (nota_antes %in% NA) != (nota_despues %in% NA) |
       (!is.na(nota_antes) & nota_antes != nota_despues)]
m[, letra := fifelse(nota_antes == nota_despues | is.na(nota_antes) |
                     is.na(nota_despues), "",
                     paste0(nota_antes, ">", nota_despues))]
ch <- m[algo %in% TRUE][order(puntos_despues - puntos_antes)]
sal <- c("seudonimo", "autor", "n_texto_antes",
         unlist(lapply(c(ejes, "puntos"),
                       function(e) paste0(e, c("_antes", "_despues")))),
         "nota_antes", "nota_despues", "letra")
for (c in setdiff(sal, names(ch))) ch[[c]] <- NA
sc <- intersect(sal, names(ch)); tsv <- ch[, sc, with = FALSE]
for (c in sc) if (is.numeric(tsv[[c]])) tsv[[c]] <- round(tsv[[c]], 3)
fwrite(tsv, file.path(out, nombre, "prueba_eje.tsv"), sep = "\t", na = "")

# resumen
L <- character(); p <- function(...) L <<- c(L, sprintf(...))
cc <- m[!is.na(nota_antes) | !is.na(nota_despues)]
p("PRUEBA DE EJE «%s»  (%s; base: %s)", nombre,
  format(Sys.time(), "%Y-%m-%d %H:%M"),
  format(file.mtime(f_base), "%Y-%m-%d %H:%M"))
if (!is.na(opc)) p("opciones: %s",
                   paste(readLines(opc, warn = FALSE)[!grepl("^\\s*(#|$)",
                                   readLines(opc, warn = FALSE))],
                         collapse = " ; "))
p("cuentas con huella: base %d, variante %d; con nota en alguna: %d", nrow(A),
  nrow(B), nrow(cc))
p("cuentas con algún cambio (eje ≥ %.1f puntos, nota o letra): %d (%.1f %%)",
  umbral, nrow(ch), 100 * nrow(ch) / nrow(cc))
for (e in ejes) { d <- m[[paste0("d_", e)]]
                  k <- cambia(m[[paste0(e, "_antes")]],
                              m[[paste0(e, "_despues")]])
  p(paste0("  %-13s cambian %5d  (bajan %5d, suben %5d)  Δ medio %+6.2f  ",
           "media %.1f → %.1f"), e, sum(k), sum(k & d < 0, na.rm = TRUE),
               sum(k & d > 0, na.rm = TRUE),
    mean(d[k], na.rm = TRUE), mean(m[[paste0(e, "_antes")]], na.rm = TRUE),
        mean(m[[paste0(e, "_despues")]], na.rm = TRUE)) }
L2 <- cc[nzchar(letra)]
ord <- c(E = 1, D = 2, C = 3, B = 4, A = 5)
bajan <- sum(ord[L2$nota_despues] < ord[L2$nota_antes])
suben <- sum(ord[L2$nota_despues] > ord[L2$nota_antes])
p("cambian de letra: %d (bajan %d, suben %d)", nrow(L2), bajan, suben)
if (nrow(L2)) { tb <- sort(table(L2$letra), decreasing = TRUE)
                p("  %s",
                  paste(sprintf("%s %d", names(tb), tb), collapse = " · ")) }
p("letras A/B/C/D/E: antes %s → después %s",
  paste(table(factor(cc$nota_antes, names(ord)[5:1])), collapse = "/"),
  paste(table(factor(cc$nota_despues, names(ord)[5:1])), collapse = "/"))
if (length(casos) && any(nzchar(casos))) { p("casos:")
  for (s in casos) { r <- m[seudonimo == s]
                     if (!nrow(r)) { p("  %s: no está", s); next }
    p("  %s: %s | nota %.1f %s → %.1f %s", s,
      paste(sprintf("%s %.1f→%.1f", substr(ejes, 1, 4),
                    unlist(r[, paste0(ejes, "_antes"), with = FALSE]),
                    unlist(r[, paste0(ejes, "_despues"), with = FALSE])),
            collapse = " · "),
      r$puntos_antes, r$nota_antes, r$puntos_despues, r$nota_despues) } }
writeLines(L, file.path(out, nombre, "resumen.txt"))
cat(paste(L, collapse = "\n"), "\n")
