# Ejecución en seco de regla:promesa-sin-realizar-v1 (2026-12-12;
# asistente:claude, sin verificar). No escribe en la base ni en web/datos/.
# Salida: data/promesas/sin_realizar_seco_<fecha>.csv (estado anterior y nuevo
# por promesa de programa) y las cifras por pantalla.
# Uso: Rscript procesos/30_analizar/promesas_sin_realizar_seco.R [AAAA-MM-DD]
suppressMessages(devtools::load_all(quiet = TRUE))
hoy <- format(Sys.Date())
a <- commandArgs(TRUE)
fecha <- if (length(a)) a[1] else hoy
con <- DBI::dbConnect(RSQLite::SQLite(), "data/realidad.sqlite",
    flags = RSQLite::SQLITE_RO)
r <- promesas_sin_realizar(con, hoy)
f <- sprintf("data/promesas/sin_realizar_seco_%s.csv", fecha)
utils::write.csv(r, f, row.names = FALSE, na = "", fileEncoding = "UTF-8")
cat("promesas:", nrow(r), " fichero:", f, "\n")
cat("\nCambios de estado (todas):\n")
print(table(anterior = r$estado_anterior, nuevo = r$estado_nuevo))
cam <- r[r$estado_anterior != r$estado_nuevo, ]
cat("\nCambian:", nrow(cam), "\n")
cat("\nPor partido y legislatura (solo las que cambian):\n")
print(table(paste(cam$siglas, cam$legislatura), cam$estado_nuevo))
cat("\nDesde no_medible a cada estado, por partido:\n")
print(table(cam$siglas, cam$estado_nuevo))
cat("\nAplican la regla pero siguen igual:", sum(!is.na(r$regla) &
    r$estado_anterior == r$estado_nuevo), "\n")
cat("\nPor norma (cambian):\n")
print(sort(table(cam$norma), decreasing = TRUE))
