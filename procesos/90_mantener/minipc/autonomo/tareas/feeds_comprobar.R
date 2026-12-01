# Lanzador sin lógica: carga el paquete desplegado y llama a
# minipc_caja_feeds() (fase 2). Pasa por la puerta: si el PC de trabajo publicó
# hace menos de 2 h, o publicado.txt falta, sale sin leer nada y lo registra.
# Con el PC apagado deja lo nuevo en ~/autonomo/caja (nunca en el sitio).
# Corre en el mini PC con el código de ~/autonomo/codigo (AUTONOMO_RAIZ).
# PUBLICADO_RUTA solo se usa en pruebas (por defecto, el sitio del mini PC).
raiz <- Sys.getenv("AUTONOMO_RAIZ", file.path(path.expand("~"), "autonomo"))
suppressMessages(pkgload::load_all(file.path(raiz, "codigo"), quiet = TRUE))
ruta <- Sys.getenv("PUBLICADO_RUTA", "/srv/realidad/sitio/datos/publicado.txt")
ahora <- Sys.time()
h <- Sys.getenv("PUERTA_AHORA", "")
if (nzchar(h)) ahora <- as.POSIXct(h, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
# novedades = NULL (2026-11-29, usuario: «No quiero que nadie vea esa
# franja»): no se escribe nada en el sitio público
dir <- minipc_caja_feeds(ruta = ruta, ahora = ahora, raiz = raiz,
                         novedades = NULL)
if (is.null(dir)) {
    cat(format(Sys.time()), "puerta: PC de trabajo encendido, no se lee nada\n")
    quit(status = 0)
}
cat(format(Sys.time()), "feeds_comprobar -> caja", dir, "\n")
if (isTRUE(attr(dir, "bloqueo"))) quit(status = 3)
