# =============================================================================
# contraste_triaje_tramos.R  —  «pendiente» solo significa «en cola»
# (sin verificar)
#
# Para los tramos de debate listados en modelo/contraste/tramos_candidatos.csv
# (pieza, desde_s, hasta_s), toda afirmación de tipo dato o hecho que ninguna
# regla con datos haya resuelto recibe un estado y un «Porque…»:
#
#  1. contraste_sin_serie_oficial()  regla:sin-serie-oficial-v1
#     Patrones de modelo/contraste/sin_serie_oficial.csv (tema, organismo,
#     enlace y «qué haría falta para contrastarla»): sin_dato_oficial (la serie
#     oficial existe pero no está conectada o no se puede traer sola),
#     no_comprobable (propuestas, posiciones, magnitudes sin definir) o
#     descartada (fragmento).
#  2. contraste_triaje_tramos()      regla:triaje-tramo-v1
#     Lo que queda: sin cifra contrastable (argumentación, reproche, fragmento)
#     → descartada; con cifra pero sin regla ni serie identificada →
#     no_comprobable con la lista de lo que falta.
#
# Se lanzan LAS ÚLTIMAS de contrastes_oficiales(), tras las reglas con datos,
# y se liberan al principio de contrastes_indicadores_generales() para que las
# reglas con datos puedan volver a intentarlo en cada tanda.
# Modo seco: options(realidad.cd_seco = TRUE).
# =============================================================================

.TT_AUTORES <- c("regla:sin-serie-oficial-v1", "regla:triaje-tramo-v1")

.tt_tramos <- function() utils::read.csv(
    file.path(.raiz(), "modelo/contraste/tramos_candidatos.csv"),
    stringsAsFactors = FALSE, encoding = "UTF-8"
)

# Dato o hecho pendiente, sin contraste y sin verificar, dentro de un tramo
.tt_cand <- function(con, pieza, desde, hasta) {
    DBI::dbGetQuery(con, "
        SELECT a.id, a.literal, a.t_inicio
        FROM afirmacion a JOIN pieza p ON p.fuente_id = a.fuente_id
        WHERE p.id = ? AND a.t_inicio BETWEEN ? AND ? AND
            a.tipo IN ('dato', 'hecho') AND a.estado = 'pendiente' AND
            a.contrastado_por IS NULL AND a.verificado_por IS NULL",
        params = list(pieza, desde, hasta))
}

.tt_liberar <- function(con) {
    if (isTRUE(getOption("realidad.cd_seco", FALSE))) return(invisible())
    for (a in .TT_AUTORES) .mk_reset(con, a)
}

.tt_w <- function(con, id, estado, nota, autor, cifras = NULL) {
    if (isTRUE(getOption("realidad.cd_seco", FALSE))) return(invisible(FALSE))
    # «descartada» no la admite afirmacion_contrastar(): como la limpieza
    # (afirmaciones_limpiar), se escribe directo con el motivo
    if (estado == "descartada") {
        DBI::dbExecute(con, "UPDATE afirmacion SET estado = 'descartada',
            contrastado_por = ?, nota_contraste = ? WHERE id = ? AND
            verificado_por IS NULL", params = list(autor, nota, id))
        return(invisible(TRUE))
    }
    afirmacion_contrastar(con, id, estado, NA, nota, autor = autor,
        cifras = cifras)
    invisible(TRUE)
}

#' Patrones de «sin serie oficial» aplicados a los tramos de debate
#' @export
contraste_sin_serie_oficial <- function(con,
        autor = "regla:sin-serie-oficial-v1") {
    I <- utils::read.csv(
        file.path(.raiz(), "modelo/contraste/sin_serie_oficial.csv"),
        stringsAsFactors = FALSE, encoding = "UTF-8", na.strings = ""
    )
    n <- 0L
    for (t in seq_len(nrow(.tt_tramos()))) {
        tr <- .tt_tramos()[t, ]
        a <- .tt_cand(con, tr$pieza, tr$desde_s, tr$hasta_s)
        for (k in seq_len(nrow(a))) {
            x <- a$literal[k]
            i <- which(vapply(seq_len(nrow(I)), function(j)
                grepl(I$patron[j], x, perl = TRUE, ignore.case = TRUE) &&
                    (is.na(I$excluye[j]) || !grepl(I$excluye[j], x,
                        perl = TRUE, ignore.case = TRUE)), NA))[1]
            if (is.na(i)) next
            f <- I[i, ]
            nota <- switch(f$estado,
                sin_dato_oficial = sprintf(paste0(
                    "Porque la magnitud «%s» tiene (o debería tener) fuente ",
                    "oficial, %s (%s), pero no está conectada o no se puede ",
                    "traer sola. Para contrastarla haría falta: %s Regla ",
                    "sin-serie-oficial-v1, sin verificar por una persona."),
                    f$tema, f$organismo, if (is.na(f$url)) "sin enlace" else
                        f$url, f$haria_falta),
                no_comprobable = sprintf(paste0(
                    "Porque no es una cifra comprobable con una serie ",
                    "estadística (%s). Qué lo cambiaría: %s Regla ",
                    "sin-serie-oficial-v1, sin verificar por una persona."),
                    f$tema, f$haria_falta),
                sprintf(paste0(
                    "Porque %s. Regla sin-serie-oficial-v1, sin verificar por ",
                    "una persona."), f$haria_falta))
            .tt_w(con, a$id[k], f$estado, nota, autor, if (
                    f$estado == "sin_dato_oficial") list(list(
                cifra_dicha = "(cifra de la frase)", unidad = "",
                magnitud = f$tema, serie = NA,
                medida = paste0(f$organismo),
                veredicto = "sin_dato", seguridad = "baja",
                porque = f$haria_falta)))
            n <- n + 1L
        }
    }
    message(sprintf("Sin serie oficial (tramos): %d frases", n))
    invisible(n)
}

#' Lo que queda en cola tras las reglas: descartada o no_comprobable con porque
#' @export
contraste_triaje_tramos <- function(con, autor = "regla:triaje-tramo-v1") {
    # cifra contrastable: porcentaje, número con separador de miles, «millones»
    # o «mil», o un número de tres cifras o más
    cifra <- paste0("\\d ?%|\\d\\.\\d{3}|\\bmill(?:[óo]n|ones)\\b|\\bmil\\b|",
        "(?<![\\d.,])\\d{3,}(?![\\d])|\\d+ de cada \\d+|",
        # comparativos y duraciones comprobables aunque la cifra sea corta
        "\\bque m[áa]s\\b|\\bla que m[áa]s\\b|\\bhace \\d+ a[ñn]os\\b|",
        "\\bel doble\\b|\\bla mitad\\b")
    n <- c(descartada = 0L, no_comprobable = 0L)
    for (t in seq_len(nrow(.tt_tramos()))) {
        tr <- .tt_tramos()[t, ]
        a <- .tt_cand(con, tr$pieza, tr$desde_s, tr$hasta_s)
        for (k in seq_len(nrow(a))) {
            x <- a$literal[k]
            if (grepl(cifra, x, perl = TRUE, ignore.case = TRUE)) {
                est <- "no_comprobable"
                nota <- paste0(
                    "Porque la frase lleva una cifra, pero ninguna regla con ",
                    "datos la reconoce y no hay una serie oficial ",
                    "identificada para su magnitud en esta tanda. Para ",
                    "contrastarla haría falta: (1) saber qué magnitud, ",
                    "periodo y ámbito mide (la frase suele no decirlo), (2) ",
                    "la serie oficial que la mida, archivada con sha256, y ",
                    "(3) sin serie oficial, tres noticias de grupos ",
                    "editoriales distintos con datos propios. Regla ",
                    "triaje-tramo-v1, sin verificar por una persona.")
            } else {
                est <- "descartada"
                nota <- paste0(
                    "Porque la frase no contiene una cifra contrastable: es ",
                    "argumentación, reproche, pregunta o un fragmento sin ",
                    "magnitud (el extractor la marcó como dato o hecho por ",
                    "otra palabra). Se descarta del contraste de cifras, no ",
                    "del archivo. Regla triaje-tramo-v1, sin verificar por ",
                    "una persona.")
            }
            .tt_w(con, a$id[k], est, nota, autor)
            n[[est]] <- n[[est]] + 1L
        }
    }
    message(sprintf("Triaje de tramos: %d descartadas, %d no comprobables",
        n[["descartada"]], n[["no_comprobable"]]))
    invisible(n)
}
