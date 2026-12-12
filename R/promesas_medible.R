# =============================================================================
# promesas_medible.R - clasificador local de «medible»
# (regla:promesa-medible-v1; asistente:claude, sin verificar)
#
# Una promesa es «medible» si nombra una norma, un acto concreto que se pueda
# crear o una cifra, y no es un fragmento ni un verbo de esfuerzo sin objeto.
# Medible NO es «cumplida»: solo dice que existe un acto que buscar. Reglas
# léxicas, sin API ni GPU; acierto medido en data/promesas/ (plan_programas.md).
# =============================================================================

.PM_ACCION <- paste0("(?i)\\b(reform\\w+|modific\\w+|derog\\w+|derrog\\w+|",
    "elimin\\w+|suprim\\w+|substitu\\w+|sustitu\\w+|aprob\\w+|elabor\\w+|",
    "regul\\w+|ampli\\w+|elev\\w+|prohib\\w+|remit\\w+|present\\w+|",
    "cre[ao]\\w*|establec\\w+|establir\\w*|implant\\w+|pon\\w*\\s+en\\s+marcha|",
    "puesta\\s+en\\s+marcha|reduc\\w+|reduir\\w*|aument\\w+|increment\\w+|",
    "exig\\w+|creaci[oó]n|regulaci[oó]n|establecimiento|supresi[oó]n|",
    "implantaci[oó]n|revis\\w+|actualiz\\w+|endurec\\w+|tipific\\w+)\\b")
.PM_NORMA <- paste0("(?i)(\\b(ley(es)?|llei(s)?|proyecto\\s+de\\s+ley|",
    "c[oó]digo\\s+\\w+|reglamento|reglament|directiva|real\\s+decreto|",
    "estatuto|texto\\s+refundido|art[ií]culo\\s+\\d+|",
    "reforma\\s+constitucional|constituci[oó]n|marco\\s+normativo|",
    "sistema\\s+electoral|impuesto|IVA|IRPF|canon|m[ií]nimo\\s+exento|",
    "recurso\\s+de\\s+alzada|negociaci[oó]n\\s+colectiva|",
    "jornadas?\\s+partidas?|Tribunal\\s+de\\s+Cuentas|",
    "sistema\\s+de\\s+penas|r[eé]gimen\\s+de\\s+\\w+\\s+\\w+)\\b)")
.PM_CREABLE <- paste0("(?i)\\b(plan(es)?|pla|registro|fondo|fons|estrategia|",
    "estrat[eè]gia|centros?|agencia|comisi[oó]n(es)?|programa|ayudas?|",
    "becas?|beques|plazas?|places|redes?|hubs?|observatorio|oficina|",
    "consejo|unidad|base\\s+de\\s+datos|l[ií]nea\\s+de\\s+ayudas|",
    "[eé]tiquetado|estaciones?|gasoducto|gasoducte|ferrocarriles?|",
    "carreteras?|viviendas?|escuelas?|hospitales?)\\b")
.PM_VAGO <- paste0("(?i)^\\W*(en\\s+consecuencia,?\\s+|por\\s+(tanto|ello),?",
    "\\s+|los\\s+socialistas\\s+nos\\s+comprometemos\\s+a\\s+)?",
    "(impuls\\w+|garant\\w+|foment\\w+|promov\\w+|promocion\\w+|apoy\\w+|",
    "mejor\\w+|potenci\\w+|favorec\\w+|defend\\w+|trabaj\\w+|avanz\\w+|",
    "reforz\\w+|fortalec\\w+|aument\\w+|increment\\w+|reduc\\w+|reduir\\w*|",
    "revis\\w+|habilit\\w+|establir\\w*|establec\\w+)\\b")
# Nombre propio: dos o más palabras con mayúscula tras el verbo
.PM_PROPIO <- paste0("(?<=[a-zñáéíóú,] )(?:[A-ZÁÉÍÓÚÑ][\\wáéíóúñ]+\\s+",
    "(?:(?:de|del|la|las|los|el|y)\\s+)*){2,}")
.PM_IMPULSO <- "(?i)\\b(impuls\\w+|propici\\w+)\\b"
.PM_CIFRA <- "(\\d+\\s*(%|por\\s+ciento|millones|euros|€|años|plazas))"
# Texto cortado: acaba en preposición, artículo, dos puntos o coma
.PM_CORTADO <- paste0("(?i)(\\b(de|del|en|a|al|la|el|las|los|y|o|con|para|",
    "por|que|sobre|entre|se|su|sus)\\W*$|[:,;]\\W*$|\\s\\d(\\.\\d)+\\.?\\s*$)")

#' ¿Es medible una promesa? (local, léxico)
#' @return lista: `medible` (lógico) y `por_que` (texto corto).
#' @export
promesa_medible <- function(frase) {
    f <- trimws(gsub("\\s+", " ", frase))
    n <- lengths(strsplit(f, " "))
    r <- function(m, p) list(medible = m, por_que = p)
    acc <- grepl(.PM_ACCION, f, perl = TRUE)
    nor <- grepl(.PM_NORMA, f, perl = TRUE)
    cre <- grepl(.PM_CREABLE, f, perl = TRUE)
    pro <- grepl(.PM_PROPIO, f, perl = TRUE)
    cif <- grepl(.PM_CIFRA, f, perl = TRUE)
    vago <- grepl(.PM_VAGO, f, perl = TRUE)
    imp <- grepl(.PM_IMPULSO, f, perl = TRUE)
    if (nor && (acc || imp)) return(r(TRUE,
        "reforma, crea o deroga una norma o impuesto con nombre"))
    if (cif) return(r(TRUE, "fija una cifra"))
    if (pro && (acc || imp)) return(r(TRUE,
        "nombra un plan, órgano o texto concreto"))
    if (cre && acc && !vago) return(r(TRUE,
        "crea un órgano, plan o ayuda concretos"))
    if (n < 6 || grepl(.PM_CORTADO, f, perl = TRUE))
        return(r(FALSE, "fragmento truncado o sin sentido completo"))
    r(FALSE, if (vago) "verbo de esfuerzo sin norma, cifra ni objeto concreto"
        else "sin norma, cifra ni objeto concreto")
}
