# Referencias de la Moncloa por meses (moncloa_historico(),
# R/moncloa_historico.R). Hecho el 2026-11-14 (2018-06 a 2024-12). Relanzar,
# si hace falta, como tarea de systemd:
#   systemd-run --user --collect --unit=realidad-tarea-moncloa \
#       -p WorkingDirectory="$PWD" bash -c 'nice -n 15 Rscript \
#       procesos/10_recoger/moncloa_historico.R 2018-06 2024-12 \
#       >> fuentes/MONCLOA/historico.log 2>&1'
# Parar: touch fuentes/MONCLOA/.parar
a <- commandArgs(TRUE)
suppressMessages(devtools::load_all(here::here(), quiet = TRUE))
source(here::here("procesos", "_params.R"))
con <- db_conectar(DB_SQLITE)
DBI::dbExecute(con, "PRAGMA busy_timeout = 300000")
on.exit(DBI::dbDisconnect(con))
unlink(here::here("fuentes/MONCLOA/.parar"))
moncloa_historico(con, desde = a[1], hasta = a[2],
    dir = here::here("fuentes/MONCLOA"))
message(format(Sys.time()), " · FIN")
