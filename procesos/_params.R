# =============================================================================
# _params.R  —  Parámetros y rutas del pipeline
# =============================================================================

# --- Rutas raíz --------------------------------------------------------------
ROOT         <- here::here()
DIR_RAW      <- file.path(ROOT, "fuentes")
DIR_DATA     <- file.path(ROOT, "data")
DIR_PROCESOS <- file.path(ROOT, "procesos")
DIR_MODELO   <- file.path(ROOT, "modelo")
options(realidad.raiz = ROOT)   # .venv/ y py/ (captura y transcripción)

# --- Valores de este equipo ---------------------------------------------------
# Rutas, IP, puertos y servidores: procesos/local.env.sh (fuera de git;
# plantilla procesos/local.env.ejemplo.sh). Se leen con .local_env("NOMBRE").
if (!exists(".local_env", mode = "function"))
    source(file.path(ROOT, "R", "local_env.R"))

# --- Base de datos -----------------------------------------------------------
# Prototipo en SQLite. Para PostgreSQL: DB_MOTOR <- "postgres" y credenciales
# REALIDAD_PG_* y demás claves en el .env de la carpeta privada
# (REALIDAD_PRIVADO, fuera de git y de Insync; no se imprime).
DB_MOTOR  <- "sqlite"
DB_SQLITE <- file.path(DIR_DATA, "realidad.sqlite")

# 2026-11-21: claves y datos privados
DIR_PRIVADO <- Sys.getenv("REALIDAD_PRIVADO",
                          path.expand("~/.realidad-privado"))
if (file.exists(file.path(DIR_PRIVADO, ".env")))
    # el aviso copiaría la línea
    suppressWarnings(readRenviron(file.path(DIR_PRIVADO, ".env")))

# --- Exportación web ---------------------------------------------------------
# lo publicable, servido por la web
DIR_EXPORT <- file.path(ROOT, "web", "datos")
# legislatura en curso del Congreso (cambiarla al constituirse la siguiente)
LEGISLATURA <- "XV"
