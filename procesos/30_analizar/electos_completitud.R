# electos_completitud.R — Matriz de completitud de perfiles de quienes
# tienen escaño (Congreso, electos provisionales del 29-N) o son senadores
# vigentes (XV). Solo lectura (base en ro, JSON locales), sin red.
# Salida: fuentes/FUENTES/electos_completitud_<fecha>.csv y totales por
# consola. regla:fuentes-electos-completitud-v1 (asistente:claude, sin
# verificar). Uso: Rscript procesos/30_analizar/electos_completitud.R [etiqueta]
suppressMessages({library(DBI); library(RSQLite); library(jsonlite)})
et <- commandArgs(TRUE)[1]; if (is.na(et)) et <- format(Sys.Date())
db <- dbConnect(SQLite(), "data/realidad.sqlite", flags = SQLITE_RO)
q <- function(s) dbGetQuery(db, s)
# --- universo -------------------------------------------------------------
r <- read_json("web/datos/resultados.json", simplifyVector = FALSE)
cg <- do.call(rbind, lapply(r$convocatorias[[1]]$partidos, function(p)
    do.call(rbind, lapply(p$electos %||% list(), function(e) data.frame(
        camara = "congreso", partido = p$clave, nombre = e$n,
        circ = e$k, id = NA_character_, ficha_min = !isTRUE(e$f),
        h = as.character(e$h %||% NA)
        )))))
en <- q("select id,nombre,wikidata_qid from ente where tipo='persona'")
en_p <- en$id[match(cg$h, en$nombre)]
cg$cand <- ifelse(startsWith(cg$h, "cand_"), cg$h, NA)
ci <- q("select valor, ente_id from ente_identificador where
    sistema='candidato_2026'")
# con alta de ente (candidato_2026) la persona deja de ser ficha mínima
cg$id <- ifelse(cg$ficha_min, ci$ente_id[match(cg$cand, ci$valor)], en_p)
cg$ficha_min <- is.na(cg$id)
cands <- setNames(read_json("web/datos/candidatos.json")$personas, NULL)
names(cands) <- vapply(cands, function(z) z$id, "")
cg$h <- NULL
sn <- q("select v.ente_a id, e.nombre, v.detalle,
    (select g.nombre from ente_vinculo m join ente g on g.id=m.ente_b
     where m.ente_a=v.ente_a and m.tipo='miembro_grupo' and m.hasta is null
     limit 1) partido
    from ente_vinculo v join ente e on e.id=v.ente_a
    where v.tipo='senador' and v.hasta is null")
gs <- c(Popular = "GP Popular", Socialista = "GP Socialista",
    Mixto = "GP Mixto", Plural = "GP Plural", Confederal = "GP Izq.Confed.",
    Independencia = "GP Izq.Independencia", Vasco = "GP Vasco")
sn$partido <- vapply(sn$partido, function(x) {
    k <- names(gs)[vapply(names(gs), grepl, TRUE, x = x)]
    if (length(k)) gs[[k[1]]] else x }, "")
sn <- data.frame(camara = ifelse(grepl("Designad", sn$detalle),
    "senado_designado", "senado_electo_vigente"), partido = sn$partido,
    nombre = sn$nombre, circ = sub(".*· ", "", sn$detalle), id = sn$id,
    ficha_min = FALSE, cand = NA_character_)
U <- rbind(cg, sn)
# --- campos ---------------------------------------------------------------
ids <- unique(na.omit(U$id))
inl <- paste0("'", ids, "'", collapse = ",")
tiene <- function(s) U$id %in% q(s)$x
qid <- en$wikidata_qid[match(U$id, en$id)]
wd <- function(tipos) {
    t <- paste0("'", tipos, "'", collapse = ",")
    x <- q(sprintf("select distinct e.id x from ente e join wd_enlace l on
        l.qid=e.wikidata_qid where l.tipo in (%s)", t)); U$id %in% x$x }
pf <- function(tipos) {
    t <- paste0("'", tipos, "'", collapse = ",")
    x <- q(sprintf("select distinct persona_ref x from persona_fuente where
        estado!='posible' and tipo in (%s)", t))
    (U$id %in% x$x) | (U$cand %in% x$x) }
tr <- function(a) {
    t <- paste0("'", a, "'", collapse = ",")
    tiene(sprintf("select distinct ente_id x from trayectoria where ambito
        in (%s)", t)) }
wdt <- U$id %in% q("select distinct e.id x from ente e join wd_trayectoria
    t on t.qid=e.wikidata_qid")$x
cand_cargos <- vapply(U$cand, function(k) {
    v <- cands[[k]]; if (is.null(k) || is.na(k) || is.null(v)) FALSE else
        length(v$cargos) > 0 }, TRUE)
cand_wd <- vapply(U$cand, function(k) {
    v <- cands[[k]]; if (is.null(k) || is.na(k) || is.null(v)) FALSE else
        !is.null(v$wikidata) }, TRUE)
M <- data.frame(U,
    ficha = !is.na(U$id),
    ficha_minima = !is.na(U$cand) & is.na(U$id),
    foto = tiene("select ente_id x from v_publico_foto_oficial"),
    cargo_actual = tiene("select ente_a x from ente_vinculo where hasta is
        null and tipo in ('diputado','senador','cargo')"),
    cargos = tr(c("publico", "partido")) | wdt | cand_cargos,
    formacion = tiene("select ente_id x from persona_estudio") |
        tr("formacion"),
    experiencia = tr("profesional"),
    web = wd("web") | pf(c("web", "perfil_oficial", "institucion")),
    redes = wd(c("x", "facebook", "instagram", "youtube", "bluesky",
        "linkedin")) | pf(c("x", "facebook", "instagram", "tiktok",
        "youtube")),
    wikidata = !is.na(qid) | cand_wd |
        U$id %in% q("select ente_id x from ente_identificador where
            sistema='wikidata'")$x,
    ficha_oficial = tiene("select ente_id x from ente_identificador where
        sistema in ('congreso_diputado','senado_senador')"),
    declaraciones = tiene("select ente_id x from interes_declaracion"),
    votaciones = tiene("select distinct ente_id x from voto"),
    fuentes_pf = pf(c("boletin", "x", "perfil_oficial", "facebook",
        "instagram", "web", "youtube", "tiktok", "institucion", "partido")),
    stringsAsFactors = FALSE)
cmp <- c("foto", "cargo_actual", "cargos", "formacion", "experiencia", "web",
    "redes", "wikidata", "ficha_oficial", "declaraciones", "votaciones",
    "fuentes_pf")
M$n_campos <- rowSums(M[cmp]); M$vacia <- M$n_campos <= 1
dir.create("fuentes/FUENTES", FALSE)
write.csv(M, sprintf("fuentes/FUENTES/electos_completitud_%s.csv", et),
    row.names = FALSE)
campos <- c("ficha", "ficha_minima", cmp)
tot <- t(sapply(split(M, M$camara), function(d)
    c(n = nrow(d), colSums(d[campos]), vacia = sum(d$vacia))))
options(width = 220); print(tot)
cat("\nPor partido (n, con redes, con web, con wikidata, vacías)\n")
print(do.call(rbind, lapply(split(M, M$partido), function(d) data.frame(
    n = nrow(d), redes = sum(d$redes), web = sum(d$web),
    wikidata = sum(d$wikidata), foto = sum(d$foto), vacia = sum(d$vacia)))))
