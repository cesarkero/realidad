# Lo privado no entra en el repositorio (2026-11-24): tras la reorganización por etapas, el .gitignore seguía
# excluyendo las rutas viejas y estos archivos habrían entrado. Criterio: «Qué no está y por qué» del README.
test_that(".gitignore deja fuera la operación del equipo propio, las propuestas y el archivo", {
    raiz <- testthat::test_path("..", "..")
    skip_if(!nzchar(Sys.which("git")) || !dir.exists(file.path(raiz, ".git")), "sin git")
    privados <- c("procesos/local.env.sh", "procesos/90_mantener/minipc/LEEME.md", "procesos/90_mantener/servidor/Caddyfile", "procesos/90_mantener/programacion/crontab.txt",
                  "procesos/40_publicar/beta_construir.sh",
                  "procesos/99_archivo/x.py", "data/realidad.sqlite", "notas/plan_x.md", "fuentes/BOE/x.pdf", ".env")
    ignorado <- vapply(privados, function(p) system2("git", c("-C", shQuote(raiz), "check-ignore", "-q", "--no-index", p)) == 0, TRUE)
    expect_true(all(ignorado), info = paste("entrarían en el repositorio:", paste(privados[!ignorado], collapse = ", ")))
})
