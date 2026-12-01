# Minibase de demostración (2026-11-24, usuario): la base pequeña y los
# datos de la web que salen de ella, empaquetados para una Release.
#
#   Rscript procesos/40_publicar/demo_minibase.R
#
# Escribe en data/demo/ (fuera del repositorio):
#   - demo.sqlite: muestra de la base, según modelo/demo/tablas.csv;
#   - datos/: lo que la web lee (web/datos/), generado desde demo.sqlite;
#   - realidad_demo_<fecha>.tar.gz: los dos, para subir a una Release.
# No se publica nada solo: subir el paquete lo decide una persona, después
# de la revisión jurídica (notas/plan_juridico.md).
raiz <- normalizePath(file.path(dirname(normalizePath(sub(
    "^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]
))), "..", ".."))
setwd(raiz)
suppressMessages(devtools::load_all(raiz, quiet = TRUE))

unlink("data/demo/datos", recursive = TRUE)
n <- demo_base()
r <- demo_datos()
if (any(r != "ok")) stop("demo_datos: ", paste(names(r)[r != "ok"],
                                               collapse = ", "))

# la base lleva exactamente la transcripción que publica la web
demo_transcripcion_web()
demo_comprobar()

# aviso y licencia dentro del paquete (revisión jurídica 11)
writeLines(c(
    paste0("# Minibase de demostración de realidad · muestra congelada del ",
           format(Sys.Date(), "%d-%m-%Y")),
    "",
    paste(
        "Sirve para probar el programa y la web, no para informarse: no se",
        "actualiza y la versión viva está en realidad.eu. Contiene datos",
        "reales de personas públicas en su papel público y el nombre de los",
        "cargos citados. Las transcripciones y afirmaciones son automáticas,",
        "**sin verificar** por una persona, y van solo en los tramos que",
        "publica la web, cada una con su fuente primaria. SOCIAL-LAB lleva",
        "una muestra de perfiles con seudónimo y mensajes recortados a cita",
        "breve, sin nombre, usuario, foto ni contacto. Parentescos, solo",
        "entre personas públicas y con fuente; sin familiares sin vida",
        "pública."
    ),
    "",
    paste(
        "**Licencia:** CC BY 4.0 para la selección y lo elaborado por el",
        "proyecto; lo de terceros conserva su licencia (ver",
        "`LICENSE-datos.md`), y la licencia no autoriza a tratar datos",
        "personales: quien los reutilice necesita su propia base legal",
        "(RGPD)."
    ),
    "",
    paste(
        "**Correcciones y retiradas:** contacto@realidad.eu. Una versión",
        "corregida sustituye a esta y se pide a quien la haya copiado que",
        "use la nueva."
    ),
    "",
    paste(
        "**Quién y para qué:** realidad.eu, como labor divulgativa y para",
        "que se pueda probar el programa. Base legal: interés legítimo e",
        "interés público informativo (arts. 6.1.f y 85 RGPD). Privacidad y",
        "derechos: https://realidad.eu/aviso-legal.html. Si reconoces un",
        "mensaje tuyo, pide su retirada."
    ),
    "", "**Uso:** `demo.sqlite` va en `data/realidad.sqlite`; `datos/` en",
    "`web/datos/`. Después, `cd web && quarto render`."
), "data/demo/LEEME.md")
file.copy("LICENSE-datos.md", "data/demo/LICENSE-datos.md", overwrite = TRUE)

paquete <- sprintf("realidad_demo_%s.tar.gz", format(Sys.Date()))
setwd("data/demo")
utils::tar(paquete,
           files = c("LEEME.md", "LICENSE-datos.md", "demo.sqlite", "datos"),
           compression = "gzip", tar = "internal")
message(sprintf("paquete: data/demo/%s (%.1f MB)",
                paquete, file.size(paquete) / 1e6))
