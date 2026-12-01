# =============================================================================
# parentescos.R  —  Árbol genealógico de la política (notas/plan_parentescos.md)
#
# Qué políticos de la base están emparentados entre sí, según Wikidata
# (fuente de menor nivel que las primarias). Propiedades: padre P22, madre
# P25, cónyuge P26, hijo/a P40, hermano/a P3373 y pariente P1038 con su tipo
# en el calificador P1039. Cada afirmación se guarda con sus referencias
# («afirmado en» P248 y URL P854).
#
# Personas: las de la base con QID utilizable (verificado o, si no, su única
# propuesta candidata; la misma regla que la METAPOLÍTICA, .qid_personas()).
#
# Método (desde el extracto del volcado de Wikidata, fuentes/WIKIDATA/extracto,
# con su manifiesto y sha256; el SPARQL y la API están prohibidos a programas
# por su robots.txt):
#   1. afirmaciones que salen de cada persona de la base;
#   2. afirmaciones de otros elementos que apuntan a ella (p. ej. el hijo que
#      dice quién es su padre aunque el padre no lo diga);
#   3. afirmaciones de esos parientes de fuera de la base entre sí o hacia la
#      base, para encontrar intermediarios (dos primos por sus padres
#      hermanos, el suegro común...);
#   4. etiqueta y sexo (P21) de todos los elementos.
# Un pariente de fuera de la base solo se publica si es familiar de primer grado
# de un político de la base o si está en el camino más corto entre dos
# políticos, de sangre o matrimonio, con uno o dos intermediarios («pariente»,
# P1038, y «pareja», P451, no sirven de puente);
# los demás no se muestran.
#
# Sindicalistas: también anclan la red, como los políticos, las
# personas que según Wikidata dirigen o militan en un sindicato español de
# modelo/parentescos/sindicatos.csv (regla:sindicalista_wikidata-v1, ver
# .par_sindicalistas()). Se marcan «sindicalista» con su sindicato y años.
# Empresarios y títulos nobiliarios: igual, con
# regla:empresario_wikidata-v2 (propiedad o fundación) y
# regla:dirigente_empresa-v1 (presidente, consejero delegado,
# director general, consejero o alto directivo) de las empresas privadas de
# modelo/parentescos/empresas.csv (parentescos_empresas_lista()) y de las
# públicas de modelo/parentescos/empresas_publicas.csv (lista a mano), y
# regla:titulo_nobiliario-v1 (modelo/parentescos/titulos.csv). Estos tres
# grupos («rasgos») solo quedan si se unen a un político; entre ellos no se
# tienden caminos, para que una red muy enlazada (la nobleza) no entre entera.
#
# «Documentado»: la afirmación pasa a documentada si la biografía oficial
# (tabla trayectoria) de una de las dos personas nombra a la otra en una
# línea con una palabra de parentesco («Casado con ...», «hijo de ...»).
#
# API pública:
#   parentescos_descargar()   →  extracto de Wikidata → parentesco,
#   parentesco_ref, parentesco_item parentescos_documentar()  →  marca
#   «documentado» con la biografía oficial parentescos_exportar()    →
#   web/datos/parentescos.json
# =============================================================================

.PAR_PROPS <- c(
    P22 = "padre", P25 = "madre", P26 = "cónyuge", P451 = "pareja",
    P40 = "hijo/a", P3373 = "hermano/a", P1038 = "pariente"
)

.PAR_SEXO <- c(Q6581097 = "h", Q6581072 = "m", Q1052281 = "m", Q2449503 = "h")

# Políticos españoles de Wikidata (P106 político, P27 España, nacidos desde
# 1900): amplían la red más allá de la base si tienen algún parentesco
.par_politicos <- function() {
    .wd_jq("personas.jsonl.gz", paste(
        'select((.declaraciones.P106 // []) | map(.v) | index("Q82955"))',
        '| select((.declaraciones.P27 // []) | map(.v) | index("Q29"))',
        paste0('| select((.declaraciones.P569 // []) | map(.v // "" | .[1:5] |',
                ' tonumber? // 0) | max // 0 | . >= 1900)'),
        '| .id'
    ))
}

# Sindicalistas según Wikidata (regla:sindicalista_wikidata-v1), desde
# personas.jsonl.gz. Entra quien cumple una de dos:
#   a) cargo de dirección: un cargo (P39) de la lista de cargos del CSV
#      (secretario general de UGT, CCOO, CNT, ELA, CIG...) o cualquier cargo
#      cuyo calificador «de» (P642), «organización dirigida» (P2389) o
#      «empleador» (P108) sea uno de los sindicatos o federaciones del CSV;
#   b) ocupación sindicalista (P106 = Q15627169) y miembro (P463), empleado
#      (P108), afiliado (P1416) o «partido» (P102) de uno de esos sindicatos.
# Devuelve una fila por persona: sindicatos (siglas), cargo, años y vía.
.par_sindicalistas <- function(
  dir = .WD_EXTRACTO, reglas = "modelo/parentescos/sindicatos.csv"
) {
    r <- utils::read.csv(reglas, colClasses = "character", encoding = "UTF-8")
    u <- r$qid[r$tipo %in% c("sindicato", "federacion")]
    ca <- r$qid[r$tipo == "cargo"]
    js <- function(x) jsonlite::toJSON(x)
    filtro <- paste0(
        '.id as $id | (.declaraciones // {}) as $d | ',
        js(u), ' as $u | ', js(ca), ' as $c | ',
        '(($d.P106 // []) | map(.v) | index("Q15627169") != null) as $sin | ',
        paste0(
            '([($d.P39 // [])[] | . as $s | (if ($c | index($s.v)) != null ',
            'then $s.v '
        ),
        paste0(
            '  else ((($s.q.P642 // []) + ($s.q.P2389 // []) + ($s.q.P108 // ',
            '[])) | map(select(. != null and (. as $x | $u | index($x)) != ',
            'null)) | .[0]) end) as $o '
        ),
        paste0(
            '  | select($o != null) | ["cargo", $o, $s.v, (($s.q.P580 // ',
            '[""])[0] // ""), (($s.q.P582 // [""])[0] // "")]]) as $car | '
        ),
        paste0(
            '([($d.P463 // []), ($d.P108 // []), ($d.P1416 // []), ($d.P102 //',
            ' [])] | add '
        ),
        paste0(
            '  | map(select(.v as $x | $u | index($x) != null) | ',
            '["afiliacion", .v, "", ((.q.P580 // [""])[0] // ""), ((.q.P582 //',
            ' [""])[0] // "")])) as $af | '
        ),
        'select(($car | length) > 0 or ($sin and ($af | length) > 0)) | ',
        '($car + (if $sin then $af else [] end))[] | [$id] + . | @tsv'
    )
    lin <- .wd_jq("personas.jsonl.gz", filtro, dir)
    if (!length(lin)) return(data.frame(
        q = character(), sind = character(), cargo_qid = character(),
        desde = character(), hasta = character(), via = character()
    ))
    d <- as.data.frame(data.table::fread(
        text = lin, sep = "\t", header = FALSE, quote = "",
        colClasses = "character", na.strings = "",
        col.names = c("q", "via", "org", "cargo_qid", "desde", "hasta")
    ))
    sig <- stats::setNames(r$sigla, r$qid)
    d$sigla <- unname(sig[d$org])
    anio <- function(x)
        ifelse(
            is.na(x) | x == "", NA_character_,
            sub("^\\+?(-?[0-9]{1,4}).*$", "\\1", x)
        )
    d$desde <- anio(d$desde)
    d$hasta <- anio(d$hasta)
    d$via <- factor(d$via, c("cargo", "afiliacion"))
    d <- d[order(d$q, d$via, d$desde), ]
    do.call(rbind, lapply(split(d, d$q), function(x) {
        # los años, del cargo si lo hay; si no, de la afiliación
        k <- x[x$via == x$via[1], ]
        data.frame(
            q = x$q[1],
            sind = paste(unique(stats::na.omit(x$sigla)), collapse = " · "),
            cargo_qid = if (x$via[1] == "cargo")
                k$cargo_qid[1] else NA_character_,
            desde = suppressWarnings(
                as.character(min(as.integer(k$desde), na.rm = TRUE))
            ),
            hasta = suppressWarnings(
                as.character(max(as.integer(k$hasta), na.rm = TRUE))
            ),
            via = as.character(x$via[1])
        )
    })) |> (\(z) {
        z$desde[z$desde %in% c("Inf", "-Inf")] <- NA
        z$hasta[z$hasta %in% c("Inf", "-Inf")] <- NA
        z
    })()
}

# Lista de sindicatos guardada por la descarga (la exportación la lee)
.PAR_SINDICALISTAS <- "fuentes/PARENTESCOS/sindicalistas.tsv"
# Los tres grupos («rasgos»), guardados por la descarga: q, det, cargo, desde,
# hasta, via (y clase en los empresarios: empresario, dirigente_publica,
# dirigente_privada)
.PAR_RASGOS <- c(
    sindicalista = "fuentes/PARENTESCOS/sindicalistas.tsv",
    empresario = "fuentes/PARENTESCOS/empresarios.tsv",
    noble = "fuentes/PARENTESCOS/nobles.tsv"
)
.par_rasgos_leer <- function(rutas = .PAR_RASGOS) {
    do.call(rbind, lapply(names(rutas), function(t) {
        if (!file.exists(rutas[[t]])) return(NULL)
        d <- utils::read.delim(
            rutas[[t]], colClasses = "character", na.strings = "",
            encoding = "UTF-8", quote = ""
        )
        if (!nrow(d)) return(NULL)
        if (!"det" %in% names(d)) d$det <- d$sind
        if (!"clase" %in% names(d)) d$clase <- t
        data.frame(
            q = d$q, tipo = t, det = d$det, cargo = d$cargo, desde = d$desde,
            hasta = d$hasta, via = d$via, clase = d$clase
        )
    }))
}
# ---- Empresarios y títulos nobiliarios -------------------------
# Mercados españoles (P414) e índice IBEX 35 (P361); clases de banco y caja
# (P31);
# clases o dueños que hacen pública una empresa (sus presidentes los nombra el
# Gobierno)
.PAR_BOLSAS <- c("Q617426", "Q4202960", "Q4202719", "Q4890307", "Q609159")
.PAR_BANCOS <- c(
    "Q22687", "Q848507", "Q2917176", "Q157963", "Q118719824", "Q3277997",
    "Q745877", "Q29555301"
)
.PAR_PUBLICA_P31 <- c("Q270791", "Q133699310")
# Gobierno de España, España (antes también Q8350440, un convento: errata)
.PAR_PUBLICA_P127 <- c("Q1194749", "Q29")
.PAR_INDICES <- c("Q10366645", "Q938032")
.PAR_EMPRESARIO_OC <- c("Q43845", "Q131524", "Q806798", "Q2961975")

#' Lista revisable de empresas grandes españolas (regla:empresa_grande-v1)
#'
#' Desde `entidades.jsonl.gz`: organizaciones con país (P17) España que
#' cotizan en una bolsa española (P414) o están en el IBEX 35 (P361), o bien,
#' con España como único país, son bancos o cajas (P31) o declaran ingresos
#' (P2139) de al menos 1.000 millones o activos (P2403) de al menos 10.000
#' millones (el extracto no guarda la moneda: es el umbral en la unidad que
#' dé Wikidata, casi siempre euros o dólares). Se excluyen las empresas
#' públicas (P31 empresa estatal o sociedad mercantil estatal, o P127 el
#' Gobierno; sus dirigentes cuentan por
#' modelo/parentescos/empresas_publicas.csv, lista a mano). Escribe `salida` con
#' la columna `incluir`; si el CSV ya existe, se respetan las filas con `manual`
#' rellena.
#' @export
parentescos_empresas_lista <- function(
  dir = .WD_EXTRACTO, salida = "modelo/parentescos/empresas.csv"
) {
    js <- function(x) jsonlite::toJSON(x)
    filtro <- paste0(
        paste0(
            'select((.declaraciones.P17 // []) | map(.v) | index("Q29") != ',
            'null) | (.declaraciones // {}) as $d | '
        ),
        paste0(
            '([($d.P17 // [])[].v] | unique | length) as $np | [($d.P31 // ',
            '[])[].v] as $p31 | [($d.P127 // [])[].v] as $p127 | '
        ),
        '([($d.P414 // [])[].v | select(. as $x | ', js(.PAR_BOLSAS),
        ' | index($x) != null)] | length > 0) as $cot | ',
        '(([($d.P361 // [])[].v] | index("Q938032")) != null) as $ibex | ',
        '([$p31[] | select(. as $x | ', js(.PAR_BANCOS),
        ' | index($x) != null)] | length > 0) as $ban | ',
        paste0(
            '(([($d.P2139 // [])[].v | ltrimstr("+") | tonumber? // 0] | max) ',
            '// 0) as $ing | '
        ),
        paste0(
            '(([($d.P2403 // [])[].v | ltrimstr("+") | tonumber? // 0] | max) ',
            '// 0) as $act | '
        ),
        '(([$p31[] | select(. as $x | ', js(.PAR_PUBLICA_P31),
        ' | index($x) != null)] + [$p127[] | select(. as $x | ',
        js(.PAR_PUBLICA_P127),
        ' | index($x) != null)]) | length > 0) as $pub | ',
        paste0(
            'select($cot or $ibex or ($np == 1 and ($ban or $ing >= 1e9 or ',
            '$act >= 1e10))) | '
        ),
        paste0(
            '[.id, (.etiquetas.es // .etiquetas.mul // .etiquetas.ca // ',
            '.etiquetas.en // ""), $np, $cot, $ibex, $ban, $ing, $act, $pub] |',
            ' @tsv'
        )
    )
    lin <- .wd_jq("entidades.jsonl.gz", filtro, dir)
    d <- as.data.frame(data.table::fread(
        text = lin, sep = "\t", header = FALSE, quote = "",
        colClasses = "character", na.strings = "",
        col.names = c(
            "qid", "nombre", "paises", "cotiza", "ibex", "banco", "ingresos",
            "activos", "publica"
        )
    ))
    d <- d[!d$qid %in% .PAR_INDICES, ]
    lg <- function(x) x == "true"
    d$motivo <- trimws(paste0(
        ifelse(lg(d$ibex), "IBEX 35; ", ""),
        ifelse(lg(d$cotiza), "cotiza en bolsa española; ", ""),
        ifelse(lg(d$banco), "banco o caja; ", ""),
        ifelse(
            as.numeric(d$ingresos) >= 1e9,
            sprintf(
                "ingresos %s M; ",
                format(
                    round(as.numeric(d$ingresos) / 1e6), big.mark = ".",
                    decimal.mark = ",", trim = TRUE
                )
            ),
            ""
        ),
        ifelse(
            as.numeric(d$activos) >= 1e10,
            sprintf(
                "activos %s M; ",
                format(
                    round(as.numeric(d$activos) / 1e6), big.mark = ".",
                    decimal.mark = ",", trim = TRUE
                )
            ),
            ""
        )
    ))
    d$motivo <- sub(";$", "", d$motivo)
    d$incluir <- ifelse(lg(d$publica), "0", "1")
    d$motivo[lg(d$publica)] <- paste0(
        d$motivo[lg(d$publica)],
        "; empresa pública: fuera (sus presidentes los nombra el Gobierno)"
    )
    d$manual <- ""
    d$nombre[is.na(d$nombre) | d$nombre == ""] <- d$qid[
        is.na(d$nombre) | d$nombre == ""
    ]
    d <- d[, c("qid", "nombre", "motivo", "incluir", "manual")]
    if (file.exists(salida)) {
        v <- utils::read.csv(
            salida, colClasses = "character", encoding = "UTF-8"
        )
        v <- v[!is.na(v$manual) & v$manual != "", ]
        k <- match(d$qid, v$qid)
        d$incluir[!is.na(k)] <- v$incluir[k[!is.na(k)]]
        d$manual[!is.na(k)] <- v$manual[k[!is.na(k)]]
        d <- rbind(d, v[!v$qid %in% d$qid, names(d)])
    }
    d <- d[order(d$incluir != "1", d$nombre), ]
    dir.create(dirname(salida), showWarnings = FALSE, recursive = TRUE)
    utils::write.csv(d, salida, row.names = FALSE, fileEncoding = "UTF-8")
    message(
        sprintf(
            "PARENTESCOS: %d empresas candidatas, %d incluidas", nrow(d),
            sum(d$incluir == "1")
        )
    )
    invisible(d)
}

# Empresarios y dirigentes de empresa según Wikidata. Dos reglas:
#  regla:empresario_wikidata-v2 (propiedad o fundación; la v1 contaba también
#  presidentes y consejeros delegados), clase «empresario»:
#   fundador (P112) o propietario (P127) en la empresa, o propietario de
#   (P1830) en la persona, de una empresa privada de empresas.csv.
#  regla:dirigente_empresa-v1, clases «dirigente_publica» y
#   «dirigente_privada»: presidente, consejero delegado, director general,
#   consejero o alto directivo de una empresa privada de empresas.csv o de
#   una pública de empresas_publicas.csv. Entra quien tiene:
#   a) en la empresa: presidente (P488), consejero delegado (P169),
#      director (P1037) o miembro del consejo (P3320);
#   b) en la persona: un cargo (P39) con calificador P642/P2389/P108/P1001
#      en la empresa, o un cargo cuyo elemento es de la empresa («presidente
#      de Aena»: P2389/P642/P1001/P361), o miembro (P463) de su consejo de
#      administración; o empleador (P108) la empresa con un cargo de
#      dirección en el calificador (P39/P2868/P794);
#   Los cargos tienen que ser de dirección (.PAR_DIRECTIVO_RE): fuera
#   asesores, vocales, consejos asesores y jefes de informativos. Ya no
#   cuenta la vía débil de la v1 (ocupación empresario o ejecutivo y P108 la
#   empresa): metía a presentadores de RTVE con ocupación «empresario».
#   Un cargo que acabó antes de que la entidad fuera empresa (columna
#   empresa_desde de empresas_publicas.csv: Correos, RTVE) no cuenta: era
#   de la Administración.
#  Todo va por QID: la persona marcada es el elemento de Wikidata que tiene la
#  afirmación, nunca alguien con el mismo nombre. El BOE no se usa: los
#  nombramientos indexados (sección II) son solo búsquedas por nombre de
#  contertulios y no cubren a los parientes.
.PAR_DIRECTIVO_RE <- paste0(
    "^(vice)?president[ea]( ejecutiv[oa]| del consejo.*)?$|^director[a]?( ",
    "general| ejecutiv[oa]| no ejecutiv[oa])?$|",
    "^consejer[oa]( delegad[oa])?$|consejo de administraci|consejo ",
    "directivo|^gerente general$|",
    "^chief .* officer$|^administrador[a]? [uú]nic[oa]$|",
    "^(vice)?president[ea] de |^director[a]? general de |",
    "^consejo de administraci[oó]n de |^consejer[oa] delegad[oa] de "
)
.PAR_CLASE_TXT <- c(
    empresario = "Empresario",
    dirigente_publica = "Dirigente de empresa pública",
    dirigente_privada = "Dirigente de empresa privada",
    accionista = "Accionista significativo (CNMV)"
)
.par_empresas_union <- function(
  empresas = "modelo/parentescos/empresas.csv",
  publicas = "modelo/parentescos/empresas_publicas.csv"
) {
    em <- utils::read.csv(
        empresas, colClasses = "character", encoding = "UTF-8"
    )
    em <- em[em$incluir == "1", c("qid", "nombre")]
    em$publica <- FALSE
    em$empresa_desde <- NA_integer_
    pu <- utils::read.csv(
        publicas, colClasses = "character", encoding = "UTF-8"
    )
    pu <- pu[pu$incluir == "1", c("qid", "nombre", "empresa_desde")]
    pu$publica <- TRUE
    pu$empresa_desde <- suppressWarnings(as.integer(pu$empresa_desde))
    pu <- pu[, names(em)]
    em <- em[!em$qid %in% pu$qid, ] # la lista pública manda
    rbind(em, pu)
}
.par_empresarios <- function(
  dir = .WD_EXTRACTO, empresas = "modelo/parentescos/empresas.csv",
  publicas = "modelo/parentescos/empresas_publicas.csv"
) {
    em <- .par_empresas_union(empresas, publicas)
    js <- function(x) jsonlite::toJSON(x)
    fq <- function(p) paste0('((.q.', p, ' // [""])[0] // "")')
    # cargos y consejos que son elementos de la empresa («presidente de Aena»)
    po <- .wd_jq("entidades.jsonl.gz", paste0(
        '. as $e | (.declaraciones // {}) as $d | ',
        paste0(
            '([(($d.P2389 // []) + ($d.P642 // []) + ($d.P1001 // []) + ',
            '($d.P361 // []))[].v] | map(select(. as $x | '
        ),
        js(em$qid), ' | index($x) != null))) as $o | ',
        paste0(
            'select(($o | length) > 0) | select([($d.P31 // [])[].v] | any(. ',
            '== "Q4164871" or . == "Q294414" or . == "Q188628" or . == ',
            '"Q114962596")) | '
        ),
        '[$e.id, $o[0]] | @tsv'
    ), dir)
    po <- if (length(po))
        utils::read.delim(
            text = po, header = FALSE, col.names = c("cargo", "org"),
            colClasses = "character"
        )
    else data.frame(cargo = character(), org = character())
    a <- .wd_jq("entidades.jsonl.gz", paste0(
        'select(.id as $i | ', js(em$qid),
        ' | index($i) != null) | .id as $e | (.declaraciones // {}) as $d | ',
        paste0(
            '(["P112", "P127", "P488", "P169", "P1037", "P3320"][] as $p | ',
            '($d[$p] // [])[] | select(.v != null) | '
        ),
        '[.v, $e, $p, ', fq("P580"), ', ', fq("P582"), ', ""]) | @tsv'
    ), dir)
    b <- .wd_jq("personas.jsonl.gz", paste0(
        '.id as $id | (.declaraciones // {}) as $d | ',
        js(em$qid), ' as $u | ', js(po$cargo), ' as $po | ',
        paste0(
            '(($d.P1830 // [])[] | select(.v as $x | $u | index($x) != null) |',
            ' [$id, .v, "P1830", '
        ),
        fq("P580"), ', ', fq("P582"), ', ""] | @tsv), ',
        paste0(
            '(($d.P39 // [])[] | . as $s | ((($s.q.P642 // []) + ($s.q.P2389 /',
            '/ []) + ($s.q.P108 // []) + ($s.q.P1001 // [])) | map(select(. ',
            '!= null and (. as $x | $u | index($x)) != null)) | .[0]) as $o | '
        ),
        paste0(
            '  select($o != null) | [$id, $o, "P39", (($s.q.P580 // [""])[0] /',
            '/ ""), (($s.q.P582 // [""])[0] // ""), $s.v] | @tsv), '
        ),
        paste0(
            '(($d.P39 // [])[] | select(.v as $x | $po | index($x) != null) | ',
            '[$id, "", "P39c", '
        ),
        fq("P580"), ', ', fq("P582"), ', .v] | @tsv), ',
        paste0(
            '(($d.P463 // [])[] | select(.v as $x | $po | index($x) != null) |',
            ' [$id, "", "P463", '
        ),
        fq("P580"), ', ', fq("P582"), ', .v] | @tsv), ',
        paste0(
            '(($d.P108 // [])[] | select(.v as $x | $u | index($x) != null) | ',
            '. as $s | (((.q.P39 // []) + (.q.P2868 // []) + (.q.P794 // [])) ',
            '| .[0]) as $r | '
        ),
        '  select($r != null) | [$id, .v, "P108r", ', fq("P580"), ', ',
        fq("P582"), ', $r] | @tsv)'
    ), dir)
    cols <- c("q", "org", "prop", "desde", "hasta", "rol")
    d <- as.data.frame(
        data.table::fread(
            text = c(paste(cols, collapse = "\t"), a, b), sep = "\t",
            quote = "", colClasses = "character", na.strings = ""
        )
    )
    d <- d[grepl("^Q[0-9]+$", d$q), ]
    k <- d$prop %in% c("P39c", "P463")
    d$org[k] <- po$org[match(d$rol[k], po$cargo)]
    # solo humanos (P127 «propiedad de» y P3320 pueden ser otra empresa)
    hum <- .wd_tsv("humanos.tsv.gz", unique(d$q), dir)
    d <- d[d$q %in% hum$qid, ]
    if (!nrow(d)) return(NULL)
    # el cargo tiene que ser de dirección
    eti <- .wd_etiquetas(unique(stats::na.omit(d$rol)))
    d$rol_et <- unname(eti[d$rol])
    k <- d$prop %in% c("P39", "P39c", "P108r")
    d <- d[
        !k |
            grepl(.PAR_DIRECTIVO_RE, d$rol_et, ignore.case = TRUE, perl = TRUE),
    ]
    # «presidente de Aena» → «presidente»; «miembro del consejo…» → «consejero»;
    # masculino genérico
    d$rol_et <- ifelse(
        grepl("consejo", d$rol_et, ignore.case = TRUE), "consejero",
        sub(" (de|del|de la) .*$", "", tolower(d$rol_et))
    )
    d$rol_et <- sub(
        "^directora", "director",
        sub(
            "^presidenta", "presidente",
            sub(
                "^consejera", "consejero",
                sub("^vicepresidenta", "vicepresidente", d$rol_et)
            )
        )
    )
    papel <- c(
        P112 = "fundador", P127 = "propietario", P1830 = "propietario",
        P488 = "presidente", P169 = "consejero delegado",
        P1037 = "director", P3320 = "consejero", P463 = "consejero"
    )
    orden <- c(
        P112 = 1, P127 = 2, P1830 = 2, P488 = 3, P169 = 4, P39 = 5, P39c = 5,
        P108r = 5, P1037 = 6, P3320 = 7, P463 = 7
    )
    d$papel <- ifelse(
        d$prop %in% c("P39", "P39c", "P108r"), d$rol_et, unname(papel[d$prop])
    )
    d$papel[d$prop == "P463"] <- "consejero"
    d$o <- unname(orden[d$prop])
    pub <- em$publica[match(d$org, em$qid)]
    d$clase <- ifelse(
        d$prop %in% c("P112", "P127", "P1830"), ifelse(pub, NA, "empresario"),
        ifelse(pub, "dirigente_publica", "dirigente_privada")
    )
    # fundar o ser «propietario» de una pública no hace empresario: cuenta como
    # dirigente si hay cargo
    d <- d[!is.na(d$clase), ]
    d$nombre <- em$nombre[match(d$org, em$qid)]
    anio <- function(x)
        ifelse(
            is.na(x) | x == "", NA_integer_,
            suppressWarnings(
                as.integer(sub("^\\+?(-?[0-9]{1,4}).*$", "\\1", x))
            )
        )
    d$desde <- anio(d$desde)
    d$hasta <- anio(d$hasta)
    # cargos de antes de que la entidad fuera empresa (Dirección General de
    # Correos…)
    ed <- em$empresa_desde[match(d$org, em$qid)]
    fin <- ifelse(is.na(d$hasta), d$desde, d$hasta)
    d <- d[is.na(ed) | is.na(fin) | fin >= ed, ]
    d <- d[order(d$q, d$o), ]
    mn <- function(v)
        if (all(is.na(v))) NA_character_ else as.character(min(v, na.rm = TRUE))
    mx <- function(v)
        if (all(is.na(v))) NA_character_ else as.character(max(v, na.rm = TRUE))
    do.call(rbind, lapply(split(d, paste(d$q, d$clase)), function(x) {
        k <- x[x$o == x$o[1], ]
        data.frame(
            q = x$q[1], det = paste(unique(k$nombre), collapse = " · "),
            cargo = paste(unique(k$papel), collapse = ", "),
            desde = mn(k$desde), hasta = mx(k$hasta),
            via = if (
                any(
                    x$prop %in%
                        c("P112", "P127", "P488", "P169", "P1037", "P3320")
                )) "empresa"
            else "persona",
            clase = x$clase[1], regla = if (x$clase[1] == "empresario")
                "regla:empresario_wikidata-v2" else "regla:dirigente_empresa-v1"
        )
    }))
}

# Títulos nobiliarios españoles según Wikidata (regla:titulo_nobiliario-v1):
# persona con nacionalidad española (P27: España o sus formas históricas del
# extracto) y título (P97) que es un rango de titulos.csv (duque, marqués,
# conde, vizconde, barón, señor, Grande de España...) o un título concreto
# cuya etiqueta empieza por «duque de», «marquesa de», «conde de»...
.PAR_TITULO_RE <-
    paste0(
        "^(duque|duquesa|marqu[eé]s|marquesa|conde|condesa|vizconde|",
        "vizcondesa|bar[oó]n|baronesa|señor|señora) (de|del) "
    )
.par_nobles <- function(
  dir = .WD_EXTRACTO, titulos = "modelo/parentescos/titulos.csv"
) {
    ti <- utils::read.csv(titulos, colClasses = "character", encoding = "UTF-8")
    lin <- .wd_jq("personas.jsonl.gz", paste0(
        'select((.declaraciones.P27 // []) | map(.v) | any(. == "Q29" or ',
        '. == "Q13474305" or . == "Q80702")) | .id as $id | ',
        '(.declaraciones.P97 // [])[] | select(.v != null) | [$id, .v, ',
        '((.q.P642 // [""])[0] // ""), ((.q.P580 // [""])[0] // "")] | ', '@tsv'
    ), dir)
    if (!length(lin)) return(NULL)
    d <- as.data.frame(
        data.table::fread(
            text = c("q\tt\tde\tdesde", lin), sep = "\t", quote = "",
            colClasses = "character", na.strings = ""
        )
    )
    eti <- .wd_etiquetas(unique(c(d$t, stats::na.omit(d$de))))
    d$et <- unname(eti[d$t])
    gen <- d$t %in% ti$qid
    esp <- !gen & grepl(.PAR_TITULO_RE, d$et, ignore.case = TRUE, perl = TRUE)
    d <- d[gen | esp, ]
    # texto: el título concreto, o el rango y su «de» (P642) si lo hay
    d$txt <- ifelse(
        d$t %in% ti$qid,
        ifelse(is.na(d$de), ti$rango[match(d$t, ti$qid)],
            paste(ti$rango[match(d$t, ti$qid)], "·", unname(eti[d$de]))
        ), d$et
    )
    d$concreto <- !(d$t %in% ti$qid)
    d <- d[order(d$q, !d$concreto), ]
    do.call(rbind, lapply(split(d, d$q), function(x)
        data.frame(
            q = x$q[1],
            det = paste(utils::head(unique(x$txt), 3), collapse = " · "),
            cargo = NA_character_, desde = NA_character_, hasta = NA_character_,
            via = if (any(x$concreto)) "titulo"
            else "rango"
        )))
}

# Identificador de la declaración con la forma de SPARQL: «q23$ABC-…» →
# «Q23-abc-…»
.par_st <- function(x)
    paste0(toupper(sub("\\$.*", "", x)), "-", tolower(sub("^[^$]*\\$", "", x)))

#' Parentescos de las personas de la base, desde el extracto de Wikidata
#'
#' Ver el método en la cabecera del fichero. Lee
#' `fuentes/WIKIDATA/extracto/parentesco_ref.tsv.gz`, `humanos.tsv.gz` y
#' `etiquetas.tsv.gz` (procesos/10_recoger/wikidata_extraer*.py). Sustituye
#' el contenido de `parentesco`, `parentesco_ref` y `parentesco_item`.
#' @param dir Carpeta del extracto.
#' @return Invisible: número de afirmaciones guardadas.
#' @export
parentescos_descargar <- function(con, dir = .WD_EXTRACTO) {
    qp <- .qid_personas(con)
    base <- unique(qp$qid)
    todo <- .wd_tsv("parentesco_ref.tsv.gz", dir = dir)
    todo <- todo[grepl("^Q[0-9]+$", todo$qid_destino), ]
    archivo <- file.path(dir, "parentesco_ref.tsv.gz")
    message(
        sprintf(
            "PARENTESCOS: %d filas de parentesco en el extracto", nrow(todo)
        )
    )
    # políticos de Wikidata de fuera de la base que tienen algún parentesco
    ext <- intersect(
        setdiff(.par_politicos(), base), c(todo$qid, todo$qid_destino)
    )
    message(
        sprintf(
            paste0(
                "PARENTESCOS: %d políticos de Wikidata de fuera de la base ",
                "con parentescos"
            ),
            length(ext)
        )
    )
    # sindicalistas (regla:sindicalista_wikidata-v1) con algún parentesco
    sind <- .par_sindicalistas(dir)
    sind <- sind[sind$q %in% c(todo$qid, todo$qid_destino), ]
    message(
        sprintf("PARENTESCOS: %d sindicalistas con parentescos", nrow(sind))
    )
    # empresarios y dirigentes (regla:empresario_wikidata-v2,
    # regla:dirigente_empresa-v1) y títulos (regla:titulo_nobiliario-v1) con
    # algún parentesco
    kin <- c(todo$qid, todo$qid_destino)
    emp_todos <- .par_empresarios(dir)
    # accionistas significativos de la CNMV con QID único
    # (regla:cnmv_accionista-v1)
    cn <- .par_cnmv(emp = emp_todos, dir = dir)
    if (!is.null(cn) && any(!is.na(cn$q))) {
        k <- cn[!is.na(cn$q), ]
        k <- k[order(k$q, -k$pct), ]
        acc <- do.call(rbind, lapply(split(k, k$q), function(x) data.frame(
            q = x$q[1],
            det = paste(unique(.par_emisor_corto(x$emisor)), collapse = " · "),
            cargo = paste0(
                "accionista significativo, ",
                format(x$pct[1], decimal.mark = ",", nsmall = 1), " %"
            ),
            desde = min(x$anio), hasta = NA_character_, via = "cnmv",
            clase = "accionista", regla = "regla:cnmv_accionista-v1"
        )))
        emp_todos <- rbind(emp_todos, acc)
    }
    emp <- emp_todos[emp_todos$q %in% kin, ]
    # empresarios que además son políticos (regla:politica_wikidata-v1): anclan
    # como políticos
    pe <- .par_politica_de(unique(emp_todos$q), dir)
    # (ocupación político o afiliación a un partido; un cargo público solo
    # cuenta para la lista)
    ext <- union(
        ext,
        setdiff(
            intersect(
                unique(
                    c(pe$politico, pe$cargos$q[pe$cargos$tipo == "partido"])
                ),
                emp$q
            ),
            base
        )
    )
    pn <- .wd_personas_nombres(dir)
    emp_todos$nombre_wd <- ifelse(
        is.na(pn$etiqueta_es[match(emp_todos$q, pn$qid)]),
        pn$etiqueta_mul[match(emp_todos$q, pn$qid)],
        pn$etiqueta_es[match(emp_todos$q, pn$qid)]
    )
    dc <- .wd_personas_decl(dir)
    dc <- dc[dc$prop == "P569", ]
    emp_todos$nac <- substr(dc$valor[match(emp_todos$q, dc$qid)], 1, 4)
    pol_tab <- rbind(
        data.frame(
            q = pe$politico, tipo = "ocupacion", qid = "Q82955",
            etiqueta = "político", desde = NA, hasta = NA
        ),
        pe$cargos
    )
    utils::write.table(
        pol_tab, .PAR_EMP_POLITICA, sep = "\t", quote = FALSE,
        row.names = FALSE, na = "", fileEncoding = "UTF-8"
    )
    if (!is.null(cn))
        utils::write.table(
            cn, .PAR_CNMV_PERSONAS, sep = "\t", quote = FALSE,
            row.names = FALSE, na = "", fileEncoding = "UTF-8"
        )
    nob <- .par_nobles(dir)
    nob <- nob[nob$q %in% kin, ]
    message(
        sprintf(
            paste0(
                "PARENTESCOS: %d empresarios y %d con título nobiliario con ",
                "parentescos"
            ),
            NROW(emp), NROW(nob)
        )
    )
    amp <- unique(c(base, ext, sind$q, emp$q, nob$q))
    # 1 y 2: lo que sale de ellos y lo que apunta a ellos
    f <- todo[todo$qid %in% amp | todo$qid_destino %in% amp, ]
    # parientes intermedios, dos saltos: así salen los primos (por los abuelos),
    # los suegros y los cuñados. Primer salto: todo lo de los intermedios;
    # segundo: solo lo que vuelve a alguien ya conocido
    conocidos <- amp
    for (salto in 1:2) {
        fuera <- setdiff(unique(c(f$qid, f$qid_destino)), conocidos)
        if (!length(fuera)) break
        seg <- todo[todo$qid %in% fuera, ]
        conocidos <- c(conocidos, fuera)
        f <- rbind(
            f, if (salto == 1) seg else seg[seg$qid_destino %in% conocidos, ]
        )
    }
    f <- f[!duplicated(f[, c("st", "ref")]), ]
    f$st <- .par_st(f$st)

    todos <- unique(c(f$qid, f$qid_destino))
    hum <- .wd_tsv("humanos.tsv.gz", todos, dir)
    tipos <- unique(unlist(strsplit(stats::na.omit(f$tipo), ",")))
    eti <- .wd_etiquetas(
        unique(
            c(
                todos, tipos, stats::na.omit(f$afirmado_en),
                stats::na.omit(sind$cargo_qid)
            )
        )
    )
    corr <- .par_etiquetas_corregidas()
    corr <- corr[names(corr) %in% names(eti)]
    eti[names(corr)] <- corr
    sha <- .wd_sha("parentesco_ref.tsv.gz", dir)

    ahora <- .ahora()
    af <- f[!duplicated(f$st), ]
    tipo1 <- sub(",.*", "", af$tipo)
    afirm <- data.frame(
        st = af$st, qid_origen = af$qid, propiedad = af$propiedad,
        qid_destino = af$qid_destino,
        tipo_qid = tipo1, tipo_etiqueta = unname(eti[tipo1]),
        rango = af$rango, estado = "wikidata", doc_literal = NA_character_,
        doc_fuente_id = NA_character_, doc_url = NA_character_,
        archivo = archivo, sha256 = sha, capturado_en = ahora
    )
    rf <- f[!is.na(f$ref) & (!is.na(f$afirmado_en) | !is.na(f$url)), ]
    refs <- data.frame(
        st = rf$st, ref = rf$ref, afirmado_en_qid = rf$afirmado_en,
        afirmado_en_etiqueta = unname(eti[rf$afirmado_en]), url = rf$url
    )
    items <- data.frame(
        qid = todos, etiqueta = unname(eti[todos]),
        sexo = unname(.PAR_SEXO[hum$sexo[match(todos, hum$qid)]]),
        ente_id = qp$ente_id[match(todos, qp$qid)], actualizado_en = ahora,
        politico = as.integer(todos %in% c(base, ext))
    )
    sind$cargo <- unname(eti[sind$cargo_qid])
    sind <- sind[sind$q %in% todos, ]
    dir.create(
        dirname(.PAR_SINDICALISTAS), showWarnings = FALSE, recursive = TRUE
    )
    utils::write.table(
        sind, .PAR_RASGOS[["sindicalista"]], sep = "\t", quote = FALSE,
        row.names = FALSE, na = "", fileEncoding = "UTF-8"
    )
    for (t in c("empresario", "noble")) {
        # empresarios: todos los de la regla, también sin parentescos (lista
        # «grandes empresarios y la política»)
        d <- if (t == "empresario") emp_todos else nob[nob$q %in% todos, ]
        utils::write.table(
            d, .PAR_RASGOS[[t]], sep = "\t", quote = FALSE, row.names = FALSE,
            na = "", fileEncoding = "UTF-8"
        )
    }

    .transaccion(con, {
        DBI::dbExecute(con, "DELETE FROM parentesco_ref")
        DBI::dbExecute(con, "DELETE FROM parentesco")
        DBI::dbExecute(con, "DELETE FROM parentesco_item")
        DBI::dbAppendTable(con, "parentesco_item", items)
        DBI::dbAppendTable(con, "parentesco", afirm)
        if (nrow(refs)) DBI::dbAppendTable(con, "parentesco_ref", refs)
        .historial(
            con, "parentesco", "*", "reemplazo",
            list(
                personas = length(base), afirmaciones = nrow(afirm),
                referencias = nrow(refs),
                items = nrow(items), fuente = "volcado wikidata-20261026"
            )
        )
    })
    message(sprintf(
        paste0(
            "PARENTESCOS: %d personas consultadas · %d afirmaciones · %d con ",
            "referencia · %d elementos"
        ),
        length(base), nrow(afirm), length(unique(refs$st)), nrow(items)
    ))
    invisible(nrow(afirm))
}

# ---- Grandes empresarios y la política -------------------------
# Usuario: «no veo a Florentino Pérez, ni a Roig, ni a casi ninguno de los más
# ricos». Tres piezas, todas por regla y sin verificar:
#  - regla:cnmv_accionista-v1: persona física con participación significativa
#    declarada en la CNMV (registro oficial de derechos de voto, RD 1362/2007;
#    R/cnmv_participaciones.R, HTML archivados con sha256).
#    Es la fuente primaria de «los más ricos»: no se usan rankings de revistas.
#    El nombre de la CNMV («ORTEGA GAONA, AMANCIO») se cruza con Wikidata solo
#    si hay un único humano español con esas palabras exactas en la etiqueta o
#    un alias y con ocupación de empresa (o ya marcado por las reglas de
#    empresa); si hay dos, no se cruza (homónimos) y queda en la lista sin QID.
#  - regla:politica_wikidata-v1: si es político él mismo (ocupación político,
#    afiliación a un partido o un cargo público en Wikidata) y, si el cargo
#    público es anterior a su cargo en la empresa, «puerta giratoria».
#  - regla:empresario_familia-v1: el empresario o dirigente entra en el árbol
#    con el camino más corto (hasta 3 saltos de padre, madre, cónyuge, hijo/a,
#    hermano/a o pariente; no «pareja») que lo une a un político, aunque no
#    esté en el camino más corto entre dos políticos.
.PAR_CNMV <- "fuentes/PARENTESCOS/CNMV/participaciones.tsv"
.PAR_ETIQUETAS <- "modelo/parentescos/etiquetas.csv"
.PAR_EMP_POLITICA <- "fuentes/PARENTESCOS/empresarios_politica.tsv"
.PAR_CNMV_PERSONAS <- "fuentes/PARENTESCOS/cnmv_personas.tsv"
.PAR_OCUP_EMPRESA <- c(
    "Q43845", "Q131524", "Q806798", "Q484876", "Q215536", "Q12362622",
    "Q3243461", "Q1979607"
)
.PAR_CARGO_PUB_RE <- paste0(
    "ministr|diputad|senador|concejal|alcalde|presidente del gobierno|",
    "vicepresidente del gobierno|",
    "secretari[oa] de estado|subsecretari|director[a]? general de |",
    "delegad[oa] del gobierno|gobernador|",
    "consejer[oa] de (la junta|la generalitat|la xunta|gobierno|economía|",
    "hacienda|industria)|",
    "miembro del (parlamento|congreso|senado|consejo de estado)|",
    "procurador en cortes|parlamento europeo|",
    "eurodiputad|comisari[oa] europe|presidente de la (junta|generalitat|",
    "xunta|comunidad|diputación)|",
    "lehendakari|embajador|jefe de gabinete|portavoz del gobierno"
)
.PAR_PARTICULAS_RE <- "\\b(de|del|la|las|los|y|i|e)\\b"
.par_norm <- function(x) {
    x <- tolower(iconv(x, "UTF-8", "ASCII//TRANSLIT"))
    x <- gsub("[^a-z ]", " ", x)
    trimws(gsub("\\s+", " ", gsub(.PAR_PARTICULAS_RE, " ", x)))
}
.par_clave <- function(x)
    vapply(
        strsplit(.par_norm(x), " "),
        function(w) paste(sort(unique(w[nzchar(w)])), collapse = " "), ""
    )

# Correcciones de etiqueta: el volcado trae vandalismos (Q245207, Florentino
# Pérez, con la etiqueta en español cambiada). Lista pública y a mano.
.par_etiquetas_corregidas <- function(ruta = .PAR_ETIQUETAS) {
    if (!file.exists(ruta)) return(stats::setNames(character(), character()))
    e <- utils::read.csv(ruta, colClasses = "character", encoding = "UTF-8")
    stats::setNames(e$etiqueta, e$qid)
}

# Personas físicas con participación significativa en la CNMV, cruzadas con
# Wikidata (regla:cnmv_accionista-v1). Devuelve q (o NA), titular, emisor, %,
# fecha.
.par_cnmv <- function(ruta = .PAR_CNMV, emp = NULL, dir = .WD_EXTRACTO) {
    if (!file.exists(ruta)) return(NULL)
    c0 <- utils::read.delim(
        ruta, colClasses = "character", na.strings = "", encoding = "UTF-8",
        quote = ""
    )
    # persona física: «APELLIDOS, NOMBRE», sin forma societaria ni palabras de
    # entidad
    jur <-
        paste0(
            "\\b(S\\.?A\\.?U?|S\\.?L\\.?|SL|SA|BV|B\\.V\\.|INC|LTD|LLC|PLC|AG|",
            "SE|NV|N\\.V\\.|LP|L\\.P\\.|GMBH|SARL|SAS|SCA|FUND|FUNDACION|",
            "FUNDACIO|FONDO|FUNDS|CAPITAL|INVEST|INVERSIONES|HOLDING|GROUP|",
            "GRUPO|CORPORACION|BANCO|BANK|CAIXA|CAJA|MINISTERIO|SECRETARIA|",
            "ESTADO|GOBIERNO|ACCION CONCERTADA|SINDICATURA|ASSET|MANAGEMENT|",
            "PARTNERS|TRUST|COMPANY|LIMITED|STATE|AUTHORITY|SICAV|SOCIEDAD|",
            "S\\.?C\\.?R|SCR|SGEIC|GESTION|INTERNATIONAL|INTERNACIONAL|",
            "CORPORATION|SECURITIES|INVESTMENT|INVESTMENTS|INVESTORS|",
            "FINANCIERA|PATRIMONIO|PARTICIPACIONES|NORGES|ADVISORS|ADVISERS|",
            "TECHNOLOGIES|SERVICES|ENTERPRISES|INDUSTRIAL|INDUSTRIES|PUBLIC|",
            "GLOBAL|HOLDINGS|SL\\.|S\\.L|CV|S\\.?A\\.?B\\.?|CORP)\\b"
        )
    c0$fisica <- grepl("^[^,]+, [^,]+$", c0$titular) &
        !grepl(jur, toupper(c0$titular))
    c0 <- c0[c0$fisica, ]
    if (!nrow(c0)) return(NULL)
    c0$nombre <- trimws(
        paste(sub("^[^,]+, ", "", c0$titular), sub(",.*$", "", c0$titular))
    )
    c0$pct <- suppressWarnings(
        as.numeric(sub(",", ".", c0$pct_total, fixed = TRUE))
    )
    c0$anio <- sub("^.*/", "", c0$fecha_registro)
    c0$clave <- .par_clave(c0$nombre)
    # candidatos de Wikidata: humanos con nacionalidad española del extracto,
    # por etiqueta o alias
    pn <- .wd_personas_nombres(dir)
    pn <- pn[pn$espana == "1" | pn$espana == 1, ]
    nm <- rbind(
        data.frame(
            qid = pn$qid,
            n = ifelse(
                is.na(pn$etiqueta_es) | pn$etiqueta_es == "", pn$etiqueta_mul,
                pn$etiqueta_es
            )
        ),
        data.frame(qid = pn$qid, n = pn$etiqueta_mul)
    )
    al <- strsplit(ifelse(is.na(pn$alias), "", pn$alias), "|", fixed = TRUE)
    nm <- rbind(nm, data.frame(qid = rep(pn$qid, lengths(al)), n = unlist(al)))
    nm <- nm[!is.na(nm$n) & nzchar(nm$n), ]
    nm$clave <- .par_clave(nm$n)
    nm <- unique(nm[nm$clave %in% c0$clave, c("qid", "clave")])
    dc <- .wd_personas_decl(dir)
    emp_ocup <- unique(
        dc$qid[dc$prop == "P106" & dc$valor %in% .PAR_OCUP_EMPRESA]
    )
    nm <- nm[nm$qid %in% c(emp_ocup, emp$q), ]
    n_cand <- tapply(nm$qid, nm$clave, function(v) length(unique(v)))
    c0$candidatos <- as.integer(n_cand[c0$clave])
    c0$candidatos[is.na(c0$candidatos)] <- 0L
    c0$q <- ifelse(
        c0$candidatos == 1, nm$qid[match(c0$clave, nm$clave)], NA_character_
    )
    c0[
        ,
        c(
            "q", "titular", "nombre", "emisor", "nif", "pct", "fecha_registro",
            "anio", "candidatos", "archivo"
        )
    ]
}

# «ACS, ACTIVIDADES DE CONSTRUCCION Y SERVICIOS, S.A.» → «ACS»
.par_emisor_corto <- function(x) {
    x <- sub("\\s*\\(.*\\)\\s*$", "", sub(",? *S\\.?A\\.?(U\\.?)?$", "", x))
    x <- sub(",.*$", "", x)
    w <- strsplit(tolower(x), " ")
    vapply(seq_along(w), function(i) {
        v <- w[[i]]
        if (nchar(x[i]) <= 5) return(x[i])
        paste(
            ifelse(
                v %in% c("de", "del", "y", "la", "el", "los", "las"), v,
                paste0(toupper(substr(v, 1, 1)), substring(v, 2))
            ),
            collapse = " "
        )
    }, "")
}

# Datos políticos de Wikidata (regla:politica_wikidata-v1): ocupación
# político, partidos (P102) y cargos públicos (P39 que casa con
# .PAR_CARGO_PUB_RE).
.par_politica_de <- function(qids, dir = .WD_EXTRACTO) {
    dc <- .wd_personas_decl(dir)
    dc <- dc[dc$qid %in% qids & dc$prop %in% c("P106", "P102", "P39"), ]
    pol <- unique(dc$qid[dc$prop == "P106" & dc$valor == "Q82955"])
    pc <- dc[dc$prop %in% c("P102", "P39"), ]
    if (nrow(pc)) {
        eti <- .wd_etiquetas(unique(pc$valor))
        pc$etiqueta <- unname(eti[pc$valor])
        pc <- pc[
            pc$prop == "P102" |
                grepl(.PAR_CARGO_PUB_RE, pc$etiqueta, ignore.case = TRUE),
        ]
        # fuera clubes y academias, y la dirección de empresas públicas (RTVE,
        # BIMSA, CCMA…): eso ya es la marca de dirigente
        pc <- pc[!grepl(
            paste0(
                "real madrid|club|federaci|academia|fundaci|empresa|",
                "consejo de administraci|",
                "rtve|tve\\b|rne\\b|radio|televisi|ccma|bimsa|correos|",
                "renfe|aena|paradores|sepi\\b|\\bini\\b|\\bico\\b|banco ",
                "(?!de españa)"
            ),
            pc$etiqueta, ignore.case = TRUE, perl = TRUE
        ), ]
    }
    anio <- function(x) suppressWarnings(as.integer(substr(x, 1, 4)))
    list(
        politico = pol,
        cargos = data.frame(
            q = pc$qid, tipo = ifelse(pc$prop == "P102", "partido", "cargo"),
            qid = pc$valor, etiqueta = pc$etiqueta, desde = anio(pc$inicio),
            hasta = anio(pc$fin)
        )
    )
}

# Lista «grandes empresarios y su relación documentada con la política»: cada
# empresario (propiedad o fundación), accionista significativo de la CNMV y,
# si tienen alguna relación, los dirigentes; con el tipo de relación:
#  «cargo propio» (escaño en la base, cargo público o partido en Wikidata),
#  «puerta giratoria» (cargo público anterior al primer cargo en la empresa) y
#  «parentesco» (camino más corto, hasta 3 saltos, hacia un político).
.par_grandes <- function(
  ra_todos, a, polit, it, el_legs, en_arbol, leg_ini, excl = character(),
  anon = character()
) {
    em <- ra_todos[ra_todos$tipo == "empresario", ]
    if (is.null(em) || !nrow(em)) return(list())
    lee <- function(r)
        if (file.exists(r))
            utils::read.delim(
                r, colClasses = "character", na.strings = "",
                encoding = "UTF-8", quote = ""
            )
        else NULL
    pt <- lee(.PAR_EMP_POLITICA)
    cn <- lee(.PAR_CNMV_PERSONAS)
    if (!is.null(cn)) cn <- cn[is.na(cn$q) | !cn$q %in% excl, ]
    er <- lee(.PAR_RASGOS[["empresario"]])
    nomwd <- if (!is.null(er) && "nombre_wd" %in% names(er))
        stats::setNames(er$nombre_wd, er$q) else character()
    corr <- .par_etiquetas_corregidas()
    nombre <- function(q) {
        n <- it$nombre[match(q, it$qid)]
        n[is.na(n)] <- it$etiqueta[match(q, it$qid)][is.na(n)]
        n[is.na(n)] <- unname(nomwd[q])[is.na(n)]
        k <- q %in% names(corr)
        n[k] <- corr[q[k]]
        n <- ifelse(is.na(n), q, n)
        n[q %in% anon] <- "un familiar"
        n
    }
    sexo <- stats::setNames(it$sexo, it$qid)
    # parentesco: camino más corto hacia el político más cercano
    pe6 <- unique(a[a$propiedad != "P451", c("x", "y")])
    vec6 <- split(c(pe6$y, pe6$x), c(pe6$x, pe6$y))
    qs <- unique(em$q)
    qs <- qs[.par_nac_ok(qs)]
    cam <- .par_caminos(
        setdiff(intersect(qs, names(vec6)), polit), polit, vec6, 3L
    )
    frase_par <- function(u, v) {
        f <- a[
            (a$qid_origen == u & a$qid_destino == v) |
                (a$qid_origen == v & a$qid_destino == u),
        ]
        f <- f[f$propiedad != "P451", ][1, ]
        sprintf(
            "%s: %s de %s", nombre(f$qid_destino),
            .par_frase(f$propiedad, sexo[f$qid_destino], f$tipo_etiqueta),
            nombre(f$qid_origen)
        )
    }
    base_ente <- stats::setNames(it$ente_id, it$qid)
    anio_emp <- tapply(
        suppressWarnings(as.integer(em$desde[em$clase != "accionista"])),
        em$q[em$clase != "accionista"],
        function(v) if (all(is.na(v))) NA_integer_ else min(v, na.rm = TRUE)
    )
    out <- lapply(qs, function(q) {
        r <- em[em$q == q, ]
        r <- r[order(match(r$clase, names(.PAR_CLASE_TXT))), ]
        an <- ifelse(
            !is.na(r$desde) & !is.na(r$hasta),
            ifelse(r$desde == r$hasta, r$desde, paste0(r$desde, "–", r$hasta)),
            ifelse(
                !is.na(r$desde), paste("desde", r$desde),
                ifelse(!is.na(r$hasta), paste("hasta", r$hasta), NA)
            )
        )
        emt <- paste0(
            .PAR_CLASE_TXT[r$clase], " — ", r$det,
            ifelse(is.na(r$cargo), "", paste0(": ", r$cargo)),
            ifelse(is.na(an), "", paste0(", ", an))
        )
        rel <- list()
        y_pub <- integer()
        e <- unname(base_ente[q])
        if (!is.na(e) && !is.na(el_legs[as.character(e)])) {
            lg <- strsplit(el_legs[[as.character(e)]], ",")[[1]]
            y_pub <- c(y_pub, leg_ini[lg])
            rel[[length(rel) + 1]] <- list(
                t = "cargo",
                texto = paste0(
                    "Diputado o senador en las Cortes (Leg. ",
                    paste(rev(lg), collapse = ", "), ")"
                ),
                fuente = "base",
                ini = suppressWarnings(min(leg_ini[lg], na.rm = TRUE))
            )
        }
        p <- if (is.null(pt)) NULL else pt[pt$q == q, ]
        if (!is.null(p) && nrow(p)) {
            for (i in which(p$tipo == "cargo")) {
                d <- suppressWarnings(as.integer(p$desde[i]))
                h <- suppressWarnings(as.integer(p$hasta[i]))
                y_pub <- c(y_pub, d)
                rel[[length(rel) + 1]] <- list(
                    t = "cargo",
                    texto = paste0(
                        p$etiqueta[i], if (!is.na(d) || !is.na(h))
                            paste0(
                                " (", ifelse(is.na(d), "", d),
                                if (!is.na(h) && !identical(h, d))
                                    paste0("–", h) else "",
                                ")"
                            )
                        else ""
                    ),
                    fuente = "wikidata", qid = p$qid[i], ini = d
                )
            }
            pa <- p$etiqueta[p$tipo == "partido"]
            if (length(pa))
                rel[[length(rel) + 1]] <- list(
                    t = "cargo",
                    texto = paste(
                        "Afiliación:", paste(unique(pa), collapse = ", ")
                    ),
                    fuente = "wikidata"
                )
            if (any(p$tipo == "ocupacion") && !length(rel))
                rel[[length(rel) + 1]] <- list(
                    t = "cargo", texto = "Ocupación «político» en Wikidata",
                    fuente = "wikidata"
                )
        }
        # puerta giratoria (regla:puerta-v2): solo la fila del cargo
        # público que empieza antes del primer puesto en una empresa PRIVADA
        # (empresario o dirigente_privada con año; presidir una pública no
        # cuenta)
        priv <- r[
            r$clase %in% c("empresario", "dirigente_privada") &
                !is.na(suppressWarnings(as.integer(r$desde))),
        ]
        if (nrow(priv)) {
            pi <- which.min(as.integer(priv$desde))
            ye <- as.integer(priv$desde[pi])
            emp_txt <- paste0(priv$det[pi], " (", priv$cargo[pi], ", ", ye, ")")
            for (i in seq_along(rel)) {
                ini <- rel[[i]]$ini
                if (
                    rel[[i]]$t == "cargo" && !is.null(ini) && is.finite(ini) &&
                        !is.na(ini) && ini < ye) {
                    rel[[i]]$t <- "puerta"
                    rel[[i]]$camino <- paste0(
                        "porque el cargo público empieza en ", ini,
                        ", antes de ", emp_txt, ", empresa privada"
                    )
                }
            }
        }
        for (i in seq_along(rel)) rel[[i]]$ini <- NULL
        if (!is.null(cam[[q]])) {
            cc <- cam[[q]]
            rel[[length(rel) + 1]] <- list(
                t = "parentesco",
                texto = paste0(
                    "Pariente de ", nombre(cc[length(cc)]), " (político",
                    if (cc[length(cc)] %in% it$qid[!is.na(it$ente_id)])
                        ", en la base" else ", según Wikidata",
                    ")"
                ),
                camino = vapply(
                    seq_len(length(cc) - 1),
                    function(i) frase_par(cc[i], cc[i + 1]), ""
                ),
                con = cc[length(cc)]
            )
        }
        acc <- if (is.null(cn)) NULL else cn[!is.na(cn$q) & cn$q == q, ]
        list(
            q = q, n = nombre(q), em = paste(emt, collapse = " · "),
            clases = unique(r$clase), cnmv = if (!is.null(acc) && nrow(acc))
                lapply(
                    seq_len(nrow(acc)), function(i)
                        list(
                            emisor = .par_emisor_corto(acc$emisor[i]),
                            pct = as.numeric(acc$pct[i]),
                            fecha = acc$fecha_registro[i]
                        )
                )
            else NULL, rel = rel, arbol = q %in% en_arbol
        )
    })
    keep <- vapply(
        out, function(x)
            length(x$rel) > 0 ||
                any(x$clases %in% c("empresario", "accionista")),
        NA
    )
    out <- out[keep]
    # accionistas de la CNMV sin QID (sin candidato o con homónimos): en la
    # lista, sin cruzar
    if (!is.null(cn)) {
        s <- cn[is.na(cn$q), ]
        s <- s[!duplicated(s$titular), ]
        tit <- function(x)
            gsub("(^|\\s)(\\w)", "\\1\\U\\2", tolower(x), perl = TRUE)
        out <- c(out, lapply(seq_len(nrow(s)), function(i) list(
            q = NULL, n = tit(s$nombre[i]),
            em = "Accionista significativo (CNMV)", clases = "accionista",
            cnmv = list(
                list(
                    emisor = .par_emisor_corto(s$emisor[i]),
                    pct = as.numeric(s$pct[i]), fecha = s$fecha_registro[i]
                )
            ),
            rel = list(), arbol = FALSE,
            sin_qid = if (as.integer(s$candidatos[i]) > 1)
                "homónimos en Wikidata: sin cruzar"
            else "sin elemento de Wikidata que case"
        )))
    }
    res <- out[
        order(
            vapply(out, function(x) length(x$rel) == 0, NA),
            vapply(out, function(x) .par_norm(x$n), "")
        )
    ]
    # (ficha 17 A) quien no tiene relación con la política va solo
    # en las cifras, sin nombre
    sin <- vapply(res, function(x) length(x$rel) == 0, NA)
    r <- res[!sin]
    attr(r, "sin_relacion") <- sum(sin)
    r
}

# Año de nacimiento de los empresarios (de empresarios.tsv). La lista y
# regla:empresario_familia-v1 dejan fuera a los nacidos antes de 1880: los
# fundadores de bancos del siglo XVIII (Carlos III y el Banco de San Carlos)
# no son grandes empresarios de hoy.
.PAR_NAC_MIN <- 1880L
.par_nac_ok <- function(q) {
    r <- .PAR_RASGOS[["empresario"]]
    if (!file.exists(r)) return(rep(TRUE, length(q)))
    e <- utils::read.delim(
        r, colClasses = "character", na.strings = "", encoding = "UTF-8",
        quote = ""
    )
    if (!"nac" %in% names(e)) return(rep(TRUE, length(q)))
    n <- suppressWarnings(as.integer(e$nac[match(q, e$q)]))
    is.na(n) | n >= .PAR_NAC_MIN
}

# Camino más corto (BFS) desde cada origen hasta el político más cercano, sin
# atravesar a otro político; hasta `max` saltos. Devuelve lista origen → nodos.
.par_caminos <- function(origenes, polit, vec, max = 3L) {
    out <- list()
    for (o in origenes) {
        prev <- stats::setNames(NA_character_, o)
        frente <- o
        fin <- NULL
        for (k in seq_len(max)) {
            sig <- character()
            for (n in frente) for (m in vec[[n]]) if (!m %in% names(prev)) {
                prev[m] <- n
                sig <- c(sig, m)
            }
            hit <- intersect(sig, polit)
            if (length(hit)) {
                fin <- sort(hit)[1]
                break
            }
            frente <- setdiff(sig, polit)
            if (!length(frente)) break
        }
        if (is.null(fin)) next
        cam <- fin
        while (!is.na(prev[[cam[1]]])) cam <- c(prev[[cam[1]]], cam)
        out[[o]] <- cam
    }
    out
}

# Palabras de parentesco que deben estar en la línea de la biografía
.PAR_PALABRAS <- paste0(
    "\\b(casad[oa]|espos[oa]|marido|mujer|c[oó]nyuge|viud[oa]|hij[oa]s?|",
    "padre|madre|",
    "herman[oa]s?|sobrin[oa]|t[ií][oa]|prim[oa]|niet[oa]|abuel[oa]|yerno|",
    "nuera|suegr[oa]|cuñad[oa])\\b"
)
.PAR_PARTICULAS <- c(
    "de", "del", "la", "las", "los", "el", "y", "i", "e", "da", "do", "dos",
    "das", "van", "von"
)

#' Marcar como «documentado» lo que dice la biografía oficial
#'
#' Para cada afirmación entre dos personas, busca en las líneas de la
#' biografía oficial (tabla `trayectoria`) de cada una una que tenga una
#' palabra de parentesco y todas las palabras (al menos dos, sin partículas)
#' del nombre de la otra. Guarda el literal, la fuente y su URL.
#' @return Invisible: número de afirmaciones documentadas.
#' @export
parentescos_documentar <- function(con) {
    a <- DBI::dbGetQuery(
        con, "SELECT st, qid_origen, qid_destino FROM parentesco"
    )
    it <- DBI::dbGetQuery(
        con, "SELECT qid, etiqueta, ente_id FROM parentesco_item"
    )
    en <- DBI::dbGetQuery(
        con, "SELECT id, nombre FROM ente WHERE tipo = 'persona'"
    )
    tr <- DBI::dbGetQuery(con, "SELECT t.ente_id, t.texto_literal, t.fuente_id,
            f.url_original
        FROM trayectoria t
        JOIN fuente f ON f.id = t.fuente_id")
    tr$norm <- .red_norm(tr$texto_literal)
    tr <- tr[grepl(.PAR_PALABRAS, tr$norm, perl = TRUE), ]
    nombre_de <- function(q) {
        k <- match(q, it$qid)
        c(it$etiqueta[k], en$nombre[match(it$ente_id[k], en$id)])
    }
    buscar <- function(q_bio, q_otro) {
        e <- it$ente_id[match(q_bio, it$qid)]
        if (is.na(e)) return(NULL)
        lin <- tr[tr$ente_id == e, ]
        if (!nrow(lin)) return(NULL)
        for (nm in stats::na.omit(nombre_de(q_otro))) {
            w <- setdiff(strsplit(.red_norm(nm), " ")[[1]], .PAR_PARTICULAS)
            if (length(w) < 2) next
            ok <- vapply(
                lin$norm, function(t)
                    all(
                        vapply(
                            w, function(x) grepl(paste0("\\b", x, "\\b"), t), NA
                        )
                    ),
                NA
            )
            if (any(ok)) return(lin[which(ok)[1], ])
        }
        NULL
    }
    n <- 0L
    hallados <- list()
    for (i in seq_len(nrow(a))) {
        h <- buscar(a$qid_origen[i], a$qid_destino[i]) %||%
            buscar(a$qid_destino[i], a$qid_origen[i])
        if (!is.null(h)) hallados[[length(hallados) + 1]] <- data.frame(
            st = a$st[i], lit = h$texto_literal,
            fid = h$fuente_id, url = h$url_original
        )
    }
    h <- do.call(rbind, hallados)
    .transaccion(con, {
        DBI::dbExecute(
            con,
            paste0(
                "UPDATE parentesco SET estado = 'wikidata', doc_literal = ",
                "NULL, doc_fuente_id = NULL, doc_url = NULL"
            )
        )
        for (k in seq_len(NROW(h)))
            n <- n + DBI::dbExecute(con, "UPDATE parentesco
                SET estado = 'documentado', doc_literal = ?, doc_fuente_id = ?,
                    doc_url = ?
                WHERE st = ?",
                params = list(h$lit[k], h$fid[k], h$url[k], h$st[k]))
    })
    message(
        "PARENTESCOS: ", n, " afirmaciones documentadas en la biografía oficial"
    )
    invisible(n)
}

# Frase de una afirmación: «D es padre de O» (D = valor, O = sujeto)
# Lo mismo visto desde el otro extremo (el origen de la afirmación): P22/P25 →
# hijo/a; P40 → padre/madre; el resto es simétrico
.par_frase_inv <- function(prop, sexo_o, tipo) {
    h <- !is.na(sexo_o) & sexo_o == "h"
    m <- !is.na(sexo_o) & sexo_o == "m"
    ifelse(
        prop %in% c("P22", "P25"),
        ifelse(h, "hijo", ifelse(m, "hija", "hijo/a")),
        ifelse(
            prop == "P40",
            ifelse(h, "padre", ifelse(m, "madre", "padre/madre")),
            .par_frase(prop, sexo_o, tipo)
        )
    )
}

.par_frase <- function(prop, sexo_d, tipo) {
    h <- !is.na(sexo_d) & sexo_d == "h"
    m <- !is.na(sexo_d) & sexo_d == "m"
    ifelse(prop == "P22", "padre",
        ifelse(prop == "P25", "madre",
            ifelse(
                prop == "P40", ifelse(h, "hijo", ifelse(m, "hija", "hijo/a")),
                ifelse(
                    prop == "P26",
                    ifelse(h, "esposo", ifelse(m, "esposa", "cónyuge")),
                    ifelse(prop == "P451", "pareja",
                        ifelse(
                            prop == "P3373",
                            ifelse(
                                h, "hermano", ifelse(m, "hermana", "hermano/a")
                            ),
                            ifelse(is.na(tipo), "pariente", tipo)
                        )
                    )
                )
            )
        )
    )
}

# Primer grado: padre, madre, hijo o hija; y cónyuge o pareja
.PAR_PRIMER_GRADO <- c("P22", "P25", "P40", "P26", "P451")

# regla:menores-v1 (juridico «Revisión 5»): nadie nacido hace menos
# de 18 años se publica con nombre ni QID (fecha de nacimiento de Wikidata; si
# solo hay año, se excluye el año en que cumple 18). Además, los QID de
# modelo/parentescos/retirados.csv (q, fecha, motivo) se quitan siempre, para
# que una descarga nueva no los reponga. Los particulares sin fecha de
# nacimiento no se tocan (ficha 17).
.par_excluidos <- function(
  qids, retirados = "modelo/parentescos/retirados.csv", hoy = Sys.Date()
) {
    out <- character()
    if (file.exists(retirados))
        out <- utils::read.csv(
            retirados, colClasses = "character", encoding = "UTF-8"
        )$q
    dc <- .wd_personas_decl()
    dc <- dc[dc$prop == "P569" & dc$qid %in% qids, ]
    dc <- dc[!duplicated(dc$qid), ]
    v <- dc$valor
    dia <- grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", v) & !grepl("-01-01$", v)
    lim <- as.Date(format(hoy, "%Y-%m-%d"))
    lim <- seq(lim, by = "-18 years", length.out = 2)[2]
    menor <- ifelse(
        dia, suppressWarnings(as.Date(v)) > lim,
        suppressWarnings(as.integer(substr(v, 1, 4))) >=
            as.integer(format(hoy, "%Y")) - 18L
    )
    unique(c(out, dc$qid[which(menor)]))
}

#' Exportar el árbol de parentescos para la web
#'
#' Escribe `<dir>/parentescos.json`: personas (de la base y los
#' intermediarios que unen a dos de ellas), vínculos (pares de personas con
#' cada afirmación de Wikidata, su referencia y si está documentada) y
#' familias (componentes con un político de la base y otro político o un
#' familiar suyo de primer grado).
#' @param familias Reglas de familias de partido (colores).
#' @return Invisible: lista con las cifras.
#' @export
parentescos_exportar <- function(
  con, dir = "web/datos", familias = "modelo/metapolitica/familias.csv"
) {
    a <- DBI::dbGetQuery(con, "SELECT * FROM parentesco")
    rf <- DBI::dbGetQuery(con, "SELECT * FROM parentesco_ref")
    it <- DBI::dbGetQuery(con, "SELECT p.qid, p.etiqueta, p.sexo, p.ente_id,
            p.politico, e.nombre
        FROM parentesco_item p
        LEFT JOIN ente e ON e.id = p.ente_id")
    corr <- .par_etiquetas_corregidas()
    k <- it$qid %in% names(corr)
    it$etiqueta[k] <- corr[it$qid[k]]
    excl <- .par_excluidos(unique(c(it$qid, a$qid_origen, a$qid_destino)))
    it <- it[!it$qid %in% excl, ]
    a <- a[!a$qid_origen %in% excl & !a$qid_destino %in% excl, ]
    message(
        sprintf(
            "PARENTESCOS: %d QID excluidos (menores o retirados)", length(excl)
        )
    )
    base <- it$qid[!is.na(it$ente_id)]
    # los políticos de fuera de la base también anclan la red (no se podan)
    polit <- it$qid[!is.na(it$ente_id) | it$politico == 1]
    # sindicalistas, empresarios y títulos nobiliarios («rasgos»): son extremos
    # de camino como los políticos, pero solo quedan si se unen a un político
    ra_todos <- .par_rasgos_leer()
    if (!is.null(ra_todos)) ra_todos <- ra_todos[!ra_todos$q %in% excl, ]
    ra <- ra_todos
    ra <- if (is.null(ra)) data.frame(
        q = character(), tipo = character(), det = character(),
        cargo = character(), desde = character(), hasta = character(),
        via = character(), clase = character()
    ) else ra[ra$q %in% it$qid, ]
    pol <- union(polit, ra$q)
    a <- a[a$qid_origen != a$qid_destino, ]
    # regla:familiares-v1 (ficha 17 opción A;
    # modelo/parentescos/familiares.md): con nombre y QID solo quien tiene vida
    # pública propia (ficha en la base, político, rasgo documentado o artículo
    # en alguna Wikipedia). El resto, nodo sin nombre ni QID, con solo su
    # relación («hija», «cónyuge»), fuera del buscador. «Pareja» (P451) solo si
    # los dos son públicos y hay referencia.
    sl <- .wd_tsv(
        "humanos.tsv.gz", unique(c(it$qid, a$qid_origen, a$qid_destino))
    )
    publico <- unique(c(
        it$qid[!is.na(it$ente_id) | it$politico %in% 1], if (!is.null(ra_todos))
            ra_todos$q,
        sl$qid[
            suppressWarnings(as.integer(sl$sitelinks)) > 0 &
                !is.na(suppressWarnings(as.integer(sl$sitelinks)))
        ]
    ))
    n_pareja0 <- sum(a$propiedad == "P451")
    a <- a[
        a$propiedad != "P451" |
            (
                a$qid_origen %in% publico & a$qid_destino %in% publico &
                    a$st %in% rf$st),
    ]
    n_pareja_fuera <- n_pareja0 - sum(a$propiedad == "P451")
    # familiares de primer grado de un político de la base (padres, hijos, y
    # cónyuge o pareja): también anclan la red, aunque no sean políticos
    g1p <- a[a$propiedad %in% .PAR_PRIMER_GRADO, ]
    primero <- setdiff(
        unique(
            c(
                g1p$qid_destino[g1p$qid_origen %in% base],
                g1p$qid_origen[g1p$qid_destino %in% base]
            )
        ),
        pol
    )

    # Pares sin orden. Un pariente que no es político ni familiar de primer
    # grado solo queda si está en un camino entre dos políticos distintos con
    # uno o dos intermediarios (distancia total 3 como mucho). Antes solo se
    # quitaban las hojas, y una familia muy enlazada entre sí
    # (Iglesias-Preysler) entraba entera.
    a$x <- pmin(a$qid_origen, a$qid_destino)
    a$y <- pmax(a$qid_origen, a$qid_destino)
    pares <- unique(a[, c("x", "y")])
    a_todo <- a
    # los caminos van por sangre y matrimonio (padres, hijos, hermanos,
    # cónyuge); «pariente» (P1038: padrastro, suegro, cuñado…) y «pareja»
    # (P451, a menudo pasada) no sirven de puente, aunque se dibujan entre
    # personas que ya están
    pu <- unique(a[!a$propiedad %in% c("P1038", "P451"), c("x", "y")])
    vec <- split(c(pu$y, pu$x), c(pu$x, pu$y))
    # distancia desde cada político, sin atravesar a otro político
    # por nodo: hasta dos políticos distintos más cercanos (político, distancia)
    mejor <- list()
    for (p in intersect(pol, names(vec))) {
        dist <- stats::setNames(0L, p)
        frente <- p
        for (k in 1:3) {
            sig <- setdiff(
                unique(unlist(vec[frente], use.names = FALSE)), names(dist)
            )
            if (!length(sig)) break
            dist[sig] <- k
            frente <- setdiff(sig, pol)
        }
        for (n in setdiff(names(dist), p))
            mejor[[n]] <- rbind(mejor[[n]], data.frame(p = p, d = dist[[n]]))
    }
    # solo los caminos más cortos entre cada par de políticos: si padre e hijo
    # políticos ya se unen directamente, los hermanos no hacen falta
    tr <- do.call(rbind, lapply(names(mejor), function(n) {
        m <- mejor[[n]]
        if (nrow(m) < 2) return(NULL)
        cb <- utils::combn(nrow(m), 2)
        data.frame(
            n = n, p1 = pmin(m$p[cb[1, ]], m$p[cb[2, ]]),
            p2 = pmax(m$p[cb[1, ]], m$p[cb[2, ]]),
            d = m$d[cb[1, ]] + m$d[cb[2, ]]
        )
    }))
    tr <- tr[tr$p1 != tr$p2 & tr$d <= 3, ]
    # entre dos «rasgos» (dos nobles, dos empresarios) no se tienden caminos
    tr <- tr[tr$p1 %in% polit | tr$p2 %in% polit, ]
    directo <- pu[
        pu$x %in% pol & pu$y %in% pol & (pu$x %in% polit | pu$y %in% polit),
    ]
    dmin <- tapply(tr$d, paste(tr$p1, tr$p2), min)
    clave <- paste(tr$p1, tr$p2)
    corto <- ifelse(clave %in% paste(directo$x, directo$y), 1L, dmin[clave])
    une <- unique(tr$n[tr$d == corto])
    # un rasgo queda si está en un camino más corto hacia un político o es
    # familiar de primer grado de uno de la base
    g1_base <- unique(
        c(
            g1p$qid_destino[g1p$qid_origen %in% base],
            g1p$qid_origen[g1p$qid_destino %in% base]
        )
    )
    ra_ok <- intersect(
        ra$q,
        c(
            tr$p1[tr$d == corto], tr$p2[tr$d == corto], directo$x, directo$y,
            g1_base
        )
    )
    pol <- union(polit, ra_ok)
    ancla <- c(pol, primero)
    une <- setdiff(une, setdiff(ra$q, ra_ok))
    # regla:empresario_familia-v1: un empresario o dirigente unido
    # a un político por una cadena de parentescos de Wikidata (padre, madre,
    # cónyuge, hijo/a, hermano/a o «pariente»; no «pareja») de hasta 3 saltos
    # entra con el camino más corto hacia el político más cercano, aunque no
    # esté en el camino más corto entre dos políticos. La familia se publica
    # aunque el político sea de Wikidata y no de la base.
    pe6 <- unique(a[a$propiedad != "P451", c("x", "y")])
    vec6 <- split(c(pe6$y, pe6$x), c(pe6$x, pe6$y))
    emp_q <- setdiff(
        intersect(unique(ra$q[ra$tipo == "empresario"]), names(vec6)), polit
    )
    emp_q <- emp_q[.par_nac_ok(emp_q)]
    cam <- .par_caminos(emp_q, polit, vec6, 3L)
    emp_fam <- names(cam)
    ra_ok <- union(ra_ok, emp_fam)
    pol <- union(pol, emp_fam)
    une <- union(une, setdiff(unlist(cam, use.names = FALSE), emp_fam))
    quedan <- union(union(ancla, une), emp_fam)
    pares <- pares[pares$x %in% quedan & pares$y %in% quedan, ]
    # Componentes conexas
    nodos <- unique(c(pares$x, pares$y))
    comp <- stats::setNames(seq_along(nodos), nodos)
    repeat {
        cx <- comp[pares$x]
        cy <- comp[pares$y]
        m <- pmin(cx, cy)
        nuevo <- comp
        for (k in seq_along(m)) {
            nuevo[pares$x[k]] <- min(nuevo[pares$x[k]], m[k])
            nuevo[pares$y[k]] <- min(nuevo[pares$y[k]], m[k])
        }
        if (identical(nuevo, comp)) break
        comp <- nuevo
    }
    # una familia se publica si tiene un político de la base y otro político
    # o un familiar suyo de primer grado
    npol <- tapply(names(comp) %in% pol, comp, sum)
    nbase <- tapply(names(comp) %in% base, comp, sum)
    ng1 <- tapply(names(comp) %in% primero, comp, sum)
    nemp <- tapply(names(comp) %in% emp_fam, comp, sum)
    valid <- as.integer(
        names(npol)[(nbase >= 1 & (npol >= 2 | ng1 >= 1)) | nemp >= 1]
    )
    nodos <- names(comp)[comp %in% valid]
    pares <- pares[pares$x %in% nodos, ]
    a <- a[paste(a$x, a$y) %in% paste(pares$x, pares$y), ]
    # Intermediarios que tras quitar componentes ya no unen nada no quedan (la
    # poda lo garantiza)

    # Partido: familia de la última formación por la que salió elegido
    fam <- utils::read.csv(
        familias, colClasses = "character", encoding = "UTF-8"
    )
    fam <- fam[order(as.integer(fam$orden)), ]
    el <- DBI::dbGetQuery(con, "SELECT v.ente_a AS ente_id, v.desde, v.detalle,
            e.nombre AS formacion
        FROM ente_vinculo v
        JOIN ente e ON e.id = v.ente_b
        WHERE v.tipo = 'electo_por'")
    el <- el[order(el$ente_id, el$desde, decreasing = TRUE), ]
    # todas las legislaturas con escaño (Congreso o Senado), para «legislatura
    # actual»
    el_legs <- tapply(
        sub("^Leg\\. ([^ ]+).*$", "\\1", el$detalle), el$ente_id,
        function(v) paste(unique(v), collapse = ",")
    )
    el <- el[!duplicated(el$ente_id), ]
    el$leg <- sub("^Leg\\. ([^ ]+).*$", "\\1", el$detalle)
    el$familia <- .familia_cortes(
        .familia_de(el$formacion, fam), el$ente_id, el$leg, con
    )
    fichas <- sub(
        "\\.json$", "", list.files(file.path(dir, "p"), pattern = "\\.json$")
    )

    it_todo <- it
    it <- it[it$qid %in% nodos, ]
    # texto de cada rasgo para el panel: «UGT: secretario general, 1976–1994»;
    # un empresario puede tener varias clases (fundador de una, presidente de
    # otra pública): una frase por clase, con su etiqueta delante
    rasgo <- function(t, clase = FALSE) {
        r <- ra[ra$tipo == t & ra$q %in% ra_ok, ]
        if (clase) r <- r[order(match(r$clase, names(.PAR_CLASE_TXT))), ]
        an <- ifelse(
            !is.na(r$desde) & !is.na(r$hasta),
            ifelse(r$desde == r$hasta, r$desde, paste0(r$desde, "–", r$hasta)),
            ifelse(
                !is.na(r$desde), paste("desde", r$desde),
                ifelse(!is.na(r$hasta), paste("hasta", r$hasta), NA)
            )
        )
        tx <- paste0(
            r$det, ifelse(is.na(r$cargo), "", paste0(": ", r$cargo)),
            ifelse(is.na(an), "", paste0(", ", an))
        )
        if (clase) tx <- paste0(.PAR_CLASE_TXT[r$clase], " — ", tx)
        tx <- tapply(tx, r$q, paste, collapse = " · ")
        unname(tx[it$qid])
    }
    clases_de <- function(q) {
        r <- ra[ra$tipo == "empresario" & ra$q %in% ra_ok, ]
        cl <- tapply(
            r$clase, r$q, function(v)
                paste(
                    names(.PAR_CLASE_TXT)[names(.PAR_CLASE_TXT) %in% v],
                    collapse = ","
                )
        )
        unname(cl[q])
    }
    k <- match(it$ente_id, el$ente_id)
    ord_comp <- comp[it$qid]
    personas <- data.frame(
        q = it$qid, n = ifelse(is.na(it$nombre), it$etiqueta, it$nombre),
        wd = it$etiqueta, s = it$sexo, e = it$ente_id, pol = it$politico == 1 &
            is.na(it$ente_id),
        g1 = it$qid %in% primero, si = rasgo("sindicalista"),
        em = rasgo("empresario", clase = TRUE), emc = clases_de(it$qid),
        no = rasgo("noble"),
        ficha = !is.na(it$ente_id) & it$ente_id %in% fichas,
        fa = el$familia[k], pa = el$formacion[k], leg = el$leg[k],
        legs = unname(el_legs[as.character(it$ente_id)]), c = unname(ord_comp)
    )
    personas$n[is.na(personas$n)] <- personas$q[is.na(personas$n)]

    # Afirmaciones → frases y referencias
    sexo <- stats::setNames(it$sexo, it$qid)
    anon <- !personas$q %in% publico
    anon_q <- personas$q[anon]
    rolq <- function(q) {
        f <- a[a$qid_origen == q | a$qid_destino == q, ]
        if (!nrow(f)) return("familiar")
        f <- f[
            order(
                match(
                    f$propiedad,
                    c("P22", "P25", "P40", "P26", "P3373", "P451", "P1038")
                )
            ),
        ][1, ]
        if (f$qid_destino == q)
            .par_frase(f$propiedad, sexo[q], f$tipo_etiqueta) else
            .par_frase_inv(f$propiedad, sexo[q], f$tipo_etiqueta)
    }
    personas$n[anon] <- vapply(anon_q, rolq, "")
    personas$wd[anon] <- NA_character_
    personas$ficha[anon] <- FALSE
    personas$an <- anon
    nom <- stats::setNames(personas$n, personas$q)
    a$rel <- .par_frase(a$propiedad, sexo[a$qid_destino], a$tipo_etiqueta)
    a$texto <- sprintf(
        "%s: %s de %s", nom[a$qid_destino], a$rel, nom[a$qid_origen]
    )
    a$texto[a$propiedad == "P1038" & is.na(a$tipo_etiqueta)] <- sprintf(
        "%s y %s: parientes (sin tipo)", nom[a$qid_destino], nom[a$qid_origen]
    )[a$propiedad == "P1038" & is.na(a$tipo_etiqueta)]
    # vínculos con un familiar sin nombre: solo la relación, sin nombre ni
    # referencias que lo delaten
    a$an <- a$qid_origen %in% anon_q | a$qid_destino %in% anon_q
    d_an <- a$qid_destino %in% anon_q
    o_an <- a$qid_origen %in% anon_q
    a$texto[d_an & !o_an] <- sprintf(
        "%s de %s", a$rel[d_an & !o_an], nom[a$qid_origen[d_an & !o_an]]
    )
    ri <- .par_frase_inv(a$propiedad, sexo[a$qid_origen], a$tipo_etiqueta)
    a$texto[o_an & !d_an] <- sprintf(
        "%s de %s", ri[o_an & !d_an], nom[a$qid_destino[o_an & !d_an]]
    )
    a$texto[o_an & d_an] <- "vínculo entre dos familiares sin nombre"
    rf_st <- split(
        rf[, c("afirmado_en_qid", "afirmado_en_etiqueta", "url")], rf$st
    )
    # Tipo del vínculo para dibujar: padres e hijos (con sentido), pareja,
    # hermanos u otro
    a$padre <- ifelse(
        a$propiedad %in% c("P22", "P25"), a$qid_destino,
        ifelse(a$propiedad == "P40", a$qid_origen, NA)
    )
    a$hijo <- ifelse(
        a$propiedad %in% c("P22", "P25"), a$qid_origen,
        ifelse(a$propiedad == "P40", a$qid_destino, NA)
    )
    idmap <- stats::setNames(paste0("x", seq_along(anon_q)), anon_q)
    mq <- function(q) {
        k <- q %in% names(idmap)
        q[k] <- idmap[q[k]]
        q
    }
    for (cc in c("x", "y", "qid_origen", "qid_destino", "padre", "hijo"))
        a[[cc]] <- mq(a[[cc]])
    personas$q <- mq(personas$q)
    grupos <- split(a, paste(a$x, a$y))
    vinculos <- lapply(grupos, function(g) {
        t <- if (any(!is.na(g$padre)))
            "padre" else if (any(g$propiedad == "P26"))
            "conyuge" else if (any(g$propiedad == "P451")) "pareja"
        else if (any(g$propiedad == "P3373")) "hermano" else "pariente"
        p <- g$padre[!is.na(g$padre)][1]
        list(
            a = if (t == "padre")
                p else
                g$x[1], b = if (t == "padre")
                g$hijo[!is.na(g$padre)][1] else g$y[1], t = t,
            doc = any(g$estado == "documentado"),
            af = lapply(seq_len(nrow(g)), function(i) list(
                texto = g$texto[i], prop = g$propiedad[i], en = g$qid_origen[i],
                st = if (g$an[i]) NA
                else g$st[i], estado = g$estado[i],
                doc = if (g$estado[i] == "documentado")
                    list(
                        literal = if (g$an[i]) NA else g$doc_literal[i],
                        url = g$doc_url[i]
                    ),
                refs = if (g$an[i]) NULL else rf_st[[g$st[i]]]
            ))
        )
    })
    names(vinculos) <- NULL

    # Grandes empresarios y su relación documentada con la política (lista
    # aparte)
    lj <- file.path(dir, "legislaturas.json")
    leg_ini <- if (file.exists(lj)) {
        l <- jsonlite::read_json(lj, simplifyVector = TRUE)
        stats::setNames(as.integer(substr(l$inicio, 1, 4)), l$leg)
    } else integer()
    grandes <- .par_grandes(
        ra_todos, a_todo, polit, it_todo, el_legs, nodos, leg_ini,
        c(excl, anon_q), anon_q
    )
    n_gr_sin <- attr(grandes, "sin_relacion") %||% 0L
    # Familias: tamaño y nombre (apellido más repetido no: se nombran por sus
    # dos políticos más conocidos)
    fams <- do.call(
        rbind,
        lapply(split(personas, personas$c), function(p) data.frame(
            c = p$c[1], personas = nrow(p), politicos = sum(!is.na(p$e) | p$pol)
        ))
    )
    fams <- fams[order(-fams$politicos, -fams$personas), ]
    cif <- list(
        personas_consultadas = nrow(.qid_personas(con)),
        afirmaciones = nrow(DBI::dbGetQuery(con, "SELECT st FROM parentesco")),
        familias = nrow(fams), politicos = sum(!is.na(personas$e)),
        politicos_fuera = sum(personas$pol),
        sindicalistas = sum(!is.na(personas$si)),
        empresarios = sum(!is.na(personas$em)),
        nobles = sum(!is.na(personas$no)),
        empresarios_propiedad = sum(grepl("empresario", personas$emc)),
        dirigentes_publica = sum(grepl("dirigente_publica", personas$emc)),
        dirigentes_privada = sum(grepl("dirigente_privada", personas$emc)),
        rasgos_solo = sum(
            is.na(personas$e) & !personas$pol &
                (
                    !is.na(personas$si) | !is.na(personas$em) |
                        !is.na(personas$no))
        ),
        intermediarios = sum(
            is.na(personas$e) & !personas$pol & !personas$g1 &
                is.na(personas$si) & is.na(personas$em) & is.na(personas$no)
        ),
        primer_grado = sum(personas$g1), vinculos = length(vinculos),
        con_referencia = sum(a$st %in% rf$st),
        documentados = sum(a$estado == "documentado"),
        afirmaciones_publicadas = nrow(a),
        empresarios_familia = length(intersect(emp_fam, personas$q)),
        accionistas_cnmv = sum(grepl("accionista", personas$emc)),
        grandes = length(grandes) +
            n_gr_sin,
        grandes_sin_relacion = n_gr_sin, anonimos = sum(personas$an),
        grandes_con_relacion = sum(
            vapply(grandes, function(x) length(x$rel) > 0, NA)
        ),
        grandes_parentesco = sum(
            vapply(
                grandes, function(x)
                    any(vapply(x$rel, function(r) r$t == "parentesco", NA)),
                NA
            )
        ),
        grandes_cargo = sum(
            vapply(
                grandes,
                function(x) any(vapply(x$rel, function(r) r$t == "cargo", NA)),
                NA
            )
        ),
        grandes_puerta = sum(
            vapply(
                grandes,
                function(x) any(vapply(x$rel, function(r) r$t == "puerta", NA)),
                NA
            )
        ),
        por_tipo = as.list(table(a$propiedad)),
        capturado = substr(max(a$capturado_en), 1, 10)
    )
    fam_col <- fam[, c("familia", "color")]
    jsonlite::write_json(
        list(
            cifras = cif, colores = fam_col, familias = fams,
            personas = personas, vinculos = vinculos, grandes = grandes
        ),
        file.path(dir, "parentescos.json"),
        dataframe = "rows", auto_unbox = TRUE, na = "null", null = "null"
    )
    message(sprintf(
        paste0(
            "PARENTESCOS: %d familias · %d políticos · %d familiares de ",
            "primer grado · %d intermediarios · %d vínculos"
        ),
        cif$familias, cif$politicos, cif$primer_grado, cif$intermediarios,
        cif$vinculos
    ))
    invisible(cif)
}
