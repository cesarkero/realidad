# Baja las 59 páginas de RTVE del Senado (29-N) con las reglas del proyecto
# (robots, pausa 3 s, tope), las archiva con sha256 y las anota en
# fuentes/RESULTADOS_PRENSA/registro_fuentes.csv. Una sola pasada.
devtools::load_all(quiet = TRUE)
base <- "https://resultados-elecciones.rtve.es/generales/2026/senado"
cli <- .fr_cliente(.RP_RAIZ, tope = 150, pausa = 3)
ts <- Sys.time()
ix <- .rp_pedir(cli, base)
stopifnot(ix$estado == "ok")
h <- rawToChar(ix$cuerpo)
sl <- unique(regmatches(h, gregexpr(
    "(?<=href=\"/generales/2026/senado/)[a-z-]+(?=/\")", h, perl = TRUE))[[1]])
# el índice trae un enlace roto (ibiza-y-formentera, 404): son dos páginas
sl <- c(setdiff(sl, "ibiza-y-formentera"), "eivissa-ibiza", "formentera")
cat(length(sl), "circunscripciones\n")
if (!any(grepl("senado_indice", list.files(file.path(.RP_RAIZ, "rtve")))))
    .rp_archivar("rtve", base, ix$cuerpo, ts, "senado_indice", "")
for (s in sl) {
    if (any(grepl(paste0("senado_", s, "\\.gz$"),
        list.files(file.path(.RP_RAIZ, "rtve"))))) next
    r <- .rp_pedir(cli, paste0(base, "/", s, "/"))
    if (r$estado != "ok") { cat("FALLO", s, r$estado, "\n"); next }
    .rp_archivar("rtve", paste0(base, "/", s, "/"), r$cuerpo, ts,
        paste0("senado_", s), "")
}
