# Lanzador sin lógica: carga el paquete desplegado y llama a minipc_pruebas_paquete().
# Corre en el mini PC con el código de ~/autonomo/codigo (AUTONOMO_RAIZ).
raiz <- Sys.getenv("AUTONOMO_RAIZ", file.path(path.expand("~"), "autonomo"))
suppressMessages(pkgload::load_all(file.path(raiz, "codigo"), quiet = TRUE))
dir <- minipc_pruebas_paquete()
cat(format(Sys.time()), "pruebas_paquete ->", dir, "\n")
if (isTRUE(attr(dir, "bloqueo"))) quit(status = 3)
