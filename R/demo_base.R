# demo_base.R  —  Minibase de demostración: para que quien copie el
# repositorio y despliegue la web pueda ver cosas
#
# demo_base() crea una SQLite pequeña con el mismo esquema que la base
# (db_migrar()) y una muestra de lo que la web ya publica: unas pocas
# personas públicas con su ficha, algunas piezas de DICEN con transcripción,
# afirmaciones y contraste, sus votos e intervenciones y los catálogos
# públicos. Qué entra de cada tabla lo decide una política pública y
# editable, modelo/demo/tablas.csv (una fila por tabla); una tabla sin fila
# no entra y sale como aviso. Nada de SOCIAL-LAB (particulares), parentescos,
# historial, propuestas ni registros internos. Los usuarios humanos de las
# columnas de autoría pasan a «responsable» y las rutas absolutas quedan
# relativas al proyecto.
#
# demo_datos() genera desde la minibase los datos de la web (web/datos/) y
# añade, recortados a las personas de muestra, los pocos archivos que la web
# lee y no salen de la base (listas electorales, candidatos, retribuciones).
#
# Se reparte aparte (archivo de una Release), nunca dentro del repositorio.
# Revisión jurídica antes de publicar.

#' Crea la minibase de demostración
#'
#' @param origen Base completa (solo se lee).
#' @param destino SQLite que se crea (se sobrescribe).
#' @param politica CSV con la regla de cada tabla.
#' @param n_personas Diputados que más salen en piezas de DICEN.
#' @param n_firmas Firmas de columnas de opinión que se añaden.
#' @param piezas_por_persona Piezas de DICEN por persona: las más
#'   recientes con transcripción y afirmaciones.
#' @return Invisible: data.frame con las filas por tabla y atributo
#'   `avisos`.
#' @export
demo_base <- function(origen = "data/realidad.sqlite",
                      destino = "data/demo/demo.sqlite",
                      politica = "modelo/demo/tablas.csv", n_personas = 8,
                      n_firmas = 4,
                      piezas_por_persona = 6) {
    stopifnot(
        file.exists(origen),
        normalizePath(origen) != normalizePath(destino, mustWork = FALSE)
    )
    pol <- utils::read.csv(
        politica, colClasses = "character", na.strings = "", encoding = "UTF-8"
    )
    if (anyNA(pol$regla) || anyNA(pol$tabla)) {
        stop(politica, ": filas sin tabla o sin regla ",
             "(¿una coma sin comillas en la nota?)")
    }
    dir.create(dirname(destino), showWarnings = FALSE, recursive = TRUE)
    unlink(c(destino, paste0(destino, c("-wal", "-shm"))))
    d <- DBI::dbConnect(RSQLite::SQLite(), destino)
    on.exit(DBI::dbDisconnect(d))
    suppressMessages(db_migrar(d))

    q <- function(sql) DBI::dbGetQuery(d, sql)
    x <- function(sql) {
        tryCatch(
            DBI::dbExecute(d, sql),
            error = function(e) {
                stop(conditionMessage(e), "\n  en: ", substr(sql, 1, 400),
                     call. = FALSE)
            }
        )
    }
    x("PRAGMA foreign_keys = OFF")
    x(sprintf("ATTACH DATABASE '%s' AS o", normalizePath(origen)))
    x("PRAGMA o.busy_timeout = 120000")

    tablas_o <- q(paste(
        "SELECT name FROM o.sqlite_master",
        "WHERE type = 'table' AND name NOT LIKE 'sqlite_%'"
    ))$name
    avisos <- sprintf(
        "tabla sin regla en %s (no entra): %s",
        politica, setdiff(tablas_o, pol$tabla)
    )
    fks <- function(t, esquema = "o") {
        q(sprintf(paste(
            'SELECT "from" AS col, "table" AS padre, "to" AS clave',
            "FROM %s.pragma_foreign_key_list('%s')"
        ), esquema, t))
    }
    cols <- function(t) {
        info <- "SELECT name FROM %s.pragma_table_info('%s')"
        intersect(
            q(sprintf(info, "main", t))$name, q(sprintf(info, "o", t))$name
        )
    }
    copiar <- function(t, cond) {
        cc <- paste(sprintf('"%s"', cols(t)), collapse = ", ")
        x(sprintf(paste(
            'INSERT OR IGNORE INTO main."%s" (%s)',
            'SELECT %s FROM o."%s" WHERE %s'
        ), t, cc, cc, t, cond))
    }

    # 1. Semillas: diputados que más salen en piezas de DICEN con
    #    transcripción y afirmaciones, firmas de columnas y sus piezas más
    #    recientes. (Las afirmaciones no llevan quién las dice: quien_ente_id
    #    está vacío, así que se cuenta por las personas de cada pieza.)
    x("CREATE TEMP TABLE k (id TEXT PRIMARY KEY)")
    x(sprintf(paste(
        "INSERT INTO k", "SELECT pe.ente_id FROM o.pieza_ente pe",
        "JOIN o.ente e ON e.id = pe.ente_id AND e.tipo = 'persona'",
        "JOIN o.pieza p ON p.id = pe.pieza_id",
        "WHERE EXISTS (SELECT 1 FROM o.congreso_ficha c",
        "              WHERE c.ente_id = pe.ente_id)",
        "  AND EXISTS (SELECT 1 FROM o.afirmacion a",
        "              WHERE a.fuente_id = p.fuente_id)",
        "GROUP BY 1 ORDER BY count(*) DESC LIMIT %d"
    ), n_personas))
    x(sprintf(paste(
        "INSERT OR IGNORE INTO k", "SELECT c.ente_id FROM o.columna c",
        "JOIN o.ente e ON e.id = c.ente_id", "WHERE e.tipo = 'persona'",
        "AND c.ente_id NOT IN (SELECT id FROM k)",
        "GROUP BY 1 ORDER BY count(*) DESC LIMIT %d"
    ), n_firmas))
    # solo piezas de canales que la web transcribe (modelo/medios/tdm.csv):
    # nada de medios retirados ni de «solo citas» (revisión jurídica 11)
    canales <- q("SELECT id FROM o.canal")$id
    DBI::dbWriteTable(
        d, "canal_ok",
        data.frame(id = canales[.medio_decision(canales) == "todo"]),
        temporary = TRUE
    )
    x("CREATE TEMP TABLE p (id TEXT PRIMARY KEY)")
    x(sprintf(paste(
        "INSERT OR IGNORE INTO p SELECT id FROM (",
        "  SELECT p.id, ROW_NUMBER() OVER (",
        "    PARTITION BY pe.ente_id ORDER BY p.publicado_en DESC) r",
        "  FROM o.pieza p", "  JOIN o.pieza_ente pe ON pe.pieza_id = p.id",
        "    AND pe.ente_id IN (SELECT id FROM k)",
        "  WHERE p.canal_id IN (SELECT id FROM canal_ok)",
        "    AND EXISTS (SELECT 1 FROM o.transcripcion t",
        "                WHERE t.fuente_id = p.fuente_id)",
        "    AND EXISTS (SELECT 1 FROM o.afirmacion a",
        "                WHERE a.fuente_id = p.fuente_id)", ") WHERE r <= %d"
    ), piezas_por_persona))
    x(paste(
        "CREATE TEMP TABLE pf AS SELECT DISTINCT fuente_id FROM o.pieza",
        "WHERE id IN (SELECT id FROM p)"
    ))
    copiar("pieza", "id IN (SELECT id FROM p)")

    # 2. Tablas por regla, en orden: catálogos, fichas de las personas e
    #    hijos de lo ya copiado.
    hijos <- function(padre) {    # lo ya copiado que apunta a `padre`
        otras <- setdiff(pol$tabla[pol$tabla %in% tablas_o], c(padre, "ente"))
        u <- unlist(lapply(otras, function(t) {
            f <- fks(t, "main")
            f <- f[f$padre == padre, ]
            if (nrow(f)) {
                sprintf('SELECT "%s" FROM main."%s" WHERE "%s" IS NOT NULL',
                        f$col, t, f$col)
            }
        }))
        paste(u, collapse = " UNION ")
    }
    cond_padre <- function(t, padre, lim = NA) {
        f <- fks(t)
        f <- f[f$padre == padre, ]
        if (!nrow(f)) return(NULL)
        conj <- if (padre == "ente") {
            "(SELECT id FROM k)"
        } else {
            sprintf('(SELECT "%s" FROM main."%s")', f$clave[1], padre)
        }
        if (!is.na(lim) && nrow(f) == 1) {
            # las `lim` filas más recientes de cada persona o padre
            return(sprintf(paste(
                "rowid IN (SELECT rowid FROM (",
                "  SELECT rowid, ROW_NUMBER() OVER (",
                '    PARTITION BY "%1$s" ORDER BY rowid DESC) r',
                '  FROM o."%2$s" WHERE "%1$s" IN %3$s', ") WHERE r <= %4$d)"
            ), f$col, t, conj, as.integer(lim)))
        }
        paste(sprintf('"%s" IN %s', f$col, conj), collapse = " OR ")
    }
    orden <- c(
        "todo", "persona", "columna", "pieza", "pieza_fuente",
        "transcripcion", "afirmacion", "intervencion", "declaracion",
        "referida", "votacion", "programa_electoral", "programa_promesa",
        "promesa_id"
    )
    for (r in orden) {
        filas <- which(pol$regla == r & pol$tabla %in% tablas_o &
                           pol$tabla != "fuente")
        for (i in filas) {
            t <- pol$tabla[i]
            cond <- switch(
                r, todo = "1",
                pieza_fuente = "fuente_id IN (SELECT fuente_id FROM pf)",
                promesa_id =
                    "promesa_id IN (SELECT id FROM main.programa_promesa)",
                referida = {
                    h <- hijos(t)
                    if (nzchar(h)) sprintf("id IN (%s)", h)
                },
                cond_padre(
                    t, if (r == "persona") "ente" else r,
                    as.numeric(pol$limite[i])
                )
            )
            if (is.null(cond)) {
                avisos <- c(avisos, sprintf(
                    "%s: regla «%s» sin clave que la una", t, r
                ))
                next
            }
            copiar(t, cond)
        }
    }

    # 3. Entes: los de muestra, los que no son personas y los que cita algo
    #    de lo copiado; después Wikidata y las fuentes citadas.
    copiar("ente", sprintf(
        "id IN (SELECT id FROM k) OR tipo <> 'persona' OR id IN (%s)",
        hijos("ente")
    ))
    for (t in pol$tabla[pol$regla == "qid" & pol$tabla %in% tablas_o]) {
        copiar(t, paste(
            "qid IN (SELECT wikidata_qid FROM main.ente",
            "WHERE id IN (SELECT id FROM k) AND wikidata_qid IS NOT NULL)"
        ))
    }
    copiar("fuente", sprintf("id IN (%s)", hijos("fuente")))

    # 4. Recortes de la revisión jurídica 11 (notas/plan_juridico.md).
    .demo_recortar(d)

    # 5. Coherencia: fuera las filas que apuntan a algo que no entró.
    for (vuelta in 1:10) {
        v <- q('SELECT "table" AS t, rowid FROM pragma_foreign_key_check')
        if (!nrow(v)) break
        for (t in unique(v$t)) {
            x(sprintf('DELETE FROM main."%s" WHERE rowid IN (%s)',
                      t, paste(v$rowid[v$t == t], collapse = ",")))
        }
    }

    # 6. Autoría y rutas: usuarios humanos (sin «:») pasan a «responsable»;
    #    las rutas absolutas quedan relativas a la raíz del proyecto.
    autoria <- c("creado_por", "revisado_por", "verificado_por",
                 "contrastado_por", "propuesto_por")
    todas <- q(paste(
        "SELECT name FROM main.sqlite_master",
        "WHERE type = 'table' AND name NOT LIKE 'sqlite_%'"
    ))$name
    for (t in todas) {
        info <- "SELECT name FROM main.pragma_table_info('%s')"
        cc <- q(sprintf(info, t))$name
        for (c_ in intersect(cc, autoria)) {
            x(sprintf(paste(
                "UPDATE main.\"%1$s\" SET \"%2$s\" = 'responsable'",
                "WHERE \"%2$s\" NOT LIKE '%%:%%'",
                "AND \"%2$s\" NOT IN ('ejemplo', 'responsable')"
            ), t, c_))
        }
        for (c_ in cc[grepl("^ruta|archivo$", cc)]) {
            x(sprintf(paste(
                "UPDATE main.\"%1$s\" SET \"%2$s\" = CASE",
                "  WHEN instr(\"%2$s\", '/realidad/') > 0",
                "  THEN substr(\"%2$s\", instr(\"%2$s\", '/realidad/') + 10)",
                "  ELSE '' END", "WHERE \"%2$s\" LIKE '/%%'"
            ), t, c_))
        }
    }
    x("DETACH DATABASE o")
    # aviso dentro de la base (revisión jurídica 12): viaja con el archivo
    x("CREATE TABLE demo_aviso (clave TEXT PRIMARY KEY, valor TEXT)")
    aviso <- c(
        fecha = format(Sys.Date()),
        que = paste(
            "Minibase de demostración de realidad: muestra congelada para",
            "probar el programa y la web, no para informarse. La versión",
            "viva está en realidad.eu."
        ),
        verificado = paste(
            "Transcripciones, afirmaciones y atribuciones automáticas, sin",
            "verificar por una persona."
        ),
        licencia = paste(
            "CC BY 4.0 para la selección y lo elaborado por el proyecto; lo",
            "de terceros conserva su licencia (LICENSE-datos.md). No autoriza",
            "a tratar datos personales."
        ),
        retiradas = paste(
            "Correcciones y retiradas: contacto@realidad.eu. Si reconoces un",
            "mensaje tuyo, pide su retirada."
        )
    )
    DBI::dbWriteTable(d, "demo_aviso",
                      data.frame(clave = names(aviso), valor = unname(aviso)),
                      append = TRUE)
    x(sprintf("PRAGMA user_version = %s", format(Sys.Date(), "%Y%m%d")))
    x("VACUUM")

    n <- data.frame(
        tabla = todas,
        filas = vapply(todas, function(t) {
            q(sprintf('SELECT count(*) n FROM "%s"', t))$n
        }, 0)
    )
    for (a in avisos) message("demo_base: ", a)
    message(sprintf(
        "demo_base: %s · %d personas de muestra · %d piezas · %.1f MB", destino,
        q("SELECT count(*) n FROM k")$n, q("SELECT count(*) n FROM pieza")$n,
        file.size(destino) / 1e6
    ))
    attr(n, "avisos") <- avisos
    invisible(n)
}

#' Datos de la web desde la minibase
#'
#' Ejecuta los exportadores sobre la minibase y añade, recortados a las
#' personas de muestra, los archivos que la web lee y no salen de la base.
#' AHORA y SOCIAL-LAB quedan vacías: necesitan titulares de prensa y mensajes
#' de particulares, que la demo no lleva.
#' @param base Minibase de `demo_base()`.
#' @param dir Carpeta de datos de la web que se escribe.
#' @param web Carpeta de los datos completos de los que se recortan los
#'   archivos que no salen de la base.
#' @return Invisible: vector con el resultado de cada paso.
#' @export
demo_datos <- function(base = "data/demo/demo.sqlite",
                       dir = "data/demo/datos",
                       web = "web/datos") {
    dir.create(file.path(dir, "listas"), showWarnings = FALSE, recursive = TRUE)
    con <- DBI::dbConnect(RSQLite::SQLite(), base)
    on.exit(DBI::dbDisconnect(con))
    paso <- function(nombre, expr) {
        r <- tryCatch({
            force(expr)
            "ok"
        }, error = function(e) paste("error:", conditionMessage(e)))
        message("demo_datos: ", nombre, " · ", r)
        stats::setNames(r, nombre)
    }
    leer <- function(f) jsonlite::read_json(file.path(web, f))
    escribir <- function(x, f) {
        jsonlite::write_json(x, file.path(dir, f), auto_unbox = TRUE,
                             null = "null", na = "null", digits = NA)
    }
    r <- c(
        paso("exportar_publico", exportar_publico(con, dir = dir)),
        paso("hechos_exportar",
             hechos_exportar(con, dir = file.path(dir, "hechos"))),
        paso("opinion_exportar", opinion_exportar(con, dir = dir)),
        paso("metapolitica_exportar", metapolitica_exportar(con, dir = dir)),
        paso("presencia_exportar", presencia_exportar(con, dir = dir)),
        # lee lo ya exportado (opinión, DICEN…): va después
        paso("medios_exportar", medios_exportar(dir = dir)),
        # SOCIAL-LAB: perfiles con seudónimo y mensajes como cita breve
        # (R/botlab_demo.R, subagente botlab)
        paso("demo_botlab", demo_botlab(dir = dir)),
        # picos de cada entidad: sin el id del vídeo (revisión jurídica 12)
        paso("botlab sin vídeos", .demo_sin_videos(file.path(dir, "botlab"))),
        # Parentescos entre personas públicas con fuente (criterio R7) y
        # cifras agregadas de Ratios, Cooperación y Ausencia
        # (R/parentescos_demo.R, subagente metapolitica)
        paso("demo_parentescos", demo_parentescos(base = base, dir = dir)),
        paso("demo_subpaginas", demo_subpaginas(dir = dir)),
        # personas de muestra: las que tienen ficha exportada
        paso("muestra", {
            ids <- vapply(
                jsonlite::read_json(file.path(dir, "personas.json")),
                function(p) p$id, ""
            )
        }),
        # catálogo sin personas: se copia tal cual
        paso("listas/legislaturas", file.copy(
            file.path(web, "listas/legislaturas.json"),
            file.path(dir, "listas/legislaturas.json"), overwrite = TRUE
        )),
        # con personas: solo las de la minibase
        paso("listas/personas_autonomicas", {
            pa <- leer("listas/personas_autonomicas.json")
            pa <- pa[names(pa) %in% ids]
            if (!length(pa)) pa <- structure(list(), names = character(0))
            escribir(pa, "listas/personas_autonomicas.json")
        }),
        paso("candidatos_indice", {
            ci <- leer("candidatos_indice.json")
            ci$personas <- Filter(function(p) isTRUE(p$id %in% ids),
                                  ci$personas)
            ci$resumen$personas <- length(ci$personas)
            escribir(ci, "candidatos_indice.json")
        }),
        paso("retribuciones", {
            re <- leer("retribuciones.json")
            re$personas <- re$personas[names(re$personas) %in% ids]
            escribir(re, "retribuciones.json")
        })
    )
    invisible(r)
}

# Recortes de la revisión jurídica 11: la minibase lleva solo lo
# que publica la web, y nada dudoso con nombre.
.demo_recortar <- function(d) {
    q <- function(sql, ...) DBI::dbGetQuery(d, sql, ...)
    x <- function(sql, ...) DBI::dbExecute(d, sql, ...)

    # Transcripción como en la web (modelo/hechos/publicacion.csv): íntegra
    # en los actos públicos; en el resto, solo ±60 s alrededor de cada
    # afirmación.
    pz <- q(paste(
        "SELECT p.id, p.fuente_id, p.canal_id, p.tipo_pieza, c.propio",
        "FROM pieza p LEFT JOIN canal c ON c.id = p.canal_id"
    ))
    reglas <- .hx_publicacion_reglas()
    texto <- function(v) ifelse(is.na(v), "", as.character(v))
    modo <- vapply(seq_len(nrow(pz)), function(i) {
        for (j in seq_len(nrow(reglas))) {
            casa <- grepl(reglas$tipo_pieza[j], texto(pz$tipo_pieza[i])) &&
                grepl(reglas$propio[j], texto(pz$propio[i])) &&
                grepl(reglas$canal_id[j], texto(pz$canal_id[i]))
            if (casa) return(reglas$modo[j])
        }
        "tramos"
    }, "")
    contexto <- .HX_TRAMO_CONTEXTO_S
    for (f in unique(pz$fuente_id[modo == "tramos"])) {
        x(paste(
            "DELETE FROM transcripcion_segmento", "WHERE transcripcion_id IN",
            "  (SELECT id FROM transcripcion WHERE fuente_id = ?)",
            "AND NOT EXISTS (SELECT 1 FROM afirmacion a",
            "  WHERE a.fuente_id = ?", "  AND transcripcion_segmento.t_inicio",
            "      BETWEEN a.t_inicio - ? AND a.t_inicio + ?)"
        ), params = list(f, f, contexto, contexto))
    }

    # Una pieza que se queda sin texto publicable sale de la muestra, con su
    # transcripción y sus afirmaciones.
    x(paste(
        "DELETE FROM pieza WHERE fuente_id IN (",
        "  SELECT t.fuente_id FROM transcripcion t",
        "  WHERE NOT EXISTS (SELECT 1 FROM transcripcion_segmento s",
        "                    WHERE s.transcripcion_id = t.id))"
    ))
    for (t in c("afirmacion", "transcripcion")) {
        x(sprintf(paste(
            "DELETE FROM %s",
            "WHERE fuente_id NOT IN (SELECT fuente_id FROM pieza)"
        ), t))
    }
    x(paste(
        "DELETE FROM transcripcion_segmento WHERE transcripcion_id NOT IN",
        "(SELECT id FROM transcripcion)"
    ))

    # Voces atribuidas a alguien sin ficha (por regla, sin verificar) y
    # vínculos de contertulios ambiguos (posibles homónimos): fuera.
    x("DELETE FROM voz_persona WHERE ente_id IS NULL")
    x("DELETE FROM contertulio_vinculo WHERE estado <> 'documentado'")

    # Obra: solo la identificada por Wikidata, no las candidatas por nombre.
    x("DELETE FROM obra WHERE coalesce(coincidencia, '') <> 'qid'")

    # Nacimiento: solo el año (la edad y las ratios no necesitan más).
    x("UPDATE persona_nacimiento SET fecha = substr(fecha, 1, 4)")
    x("UPDATE wd_dato SET valor = substr(valor, 1, 4) WHERE propiedad = 'P569'")

    # Imágenes: solo con autor y licencia, y sin correos de autores.
    x(paste(
        "DELETE FROM wd_imagen WHERE coalesce(autor, '') = ''",
        "OR coalesce(licencia_url, '') = ''"
    ))
    im <- q("SELECT rowid AS r, autor FROM wd_imagen WHERE autor LIKE '%@%'")
    for (i in seq_len(nrow(im))) {
        limpio <- gsub("[[:alnum:]._%+-]+@[[:alnum:].-]+", "[correo]",
                       im$autor[i])
        x("UPDATE wd_imagen SET autor = ? WHERE rowid = ?",
          params = list(limpio, im$r[i]))
    }

    # Cuentas públicas: solo las de entes que no son personas, las de las
    # personas de muestra y las que usan las piezas (revisión jurídica 13;
    # art. 5.1.c RGPD). Las cuentas de un cargo citado sobran.
    x(paste(
        "DELETE FROM canal",
        "WHERE ente_id IN (SELECT id FROM ente WHERE tipo = 'persona')",
        "AND ente_id NOT IN (SELECT id FROM k)",
        "AND id NOT IN (SELECT canal_id FROM pieza",
        "               WHERE canal_id IS NOT NULL)"
    ))

    # Columnas de opinión: título y enlace, sin entradilla.
    x("UPDATE columna SET entradilla = NULL")
    invisible(TRUE)
}

#' Comprueba la minibase antes de empaquetarla
#'
#' Para con error si algo de la revisión jurídica 11 no se cumple.
#' @param base Minibase de `demo_base()`.
#' @param datos Datos de la web de `demo_datos()`.
#' @param politica CSV con la regla de cada tabla.
#' @return Invisible: TRUE.
#' @export
demo_comprobar <- function(base = "data/demo/demo.sqlite",
                           datos = "data/demo/datos",
                           politica = "modelo/demo/tablas.csv") {
    d <- DBI::dbConnect(RSQLite::SQLite(), base)
    on.exit(DBI::dbDisconnect(d))
    n <- function(sql) DBI::dbGetQuery(d, sql)[[1]]
    pol <- utils::read.csv(politica, colClasses = "character",
                           encoding = "UTF-8")
    fuera <- intersect(pol$tabla[pol$regla == "no" &
                                     pol$tabla != "esquema_version"],
                       DBI::dbListTables(d))
    canales <- DBI::dbGetQuery(d, "SELECT DISTINCT canal_id FROM pieza")[[1]]
    personas <- jsonlite::read_json(file.path(datos, "personas.json"))
    ids <- vapply(personas, function(p) p$id, "")
    retrib <- jsonlite::read_json(file.path(datos, "retribuciones.json"))
    bl <- .demo_textos_botlab(file.path(datos, "botlab"))
    Rt <- .bld_reglas()
    em <- sum(vapply(
        list.files(file.path(datos, "botlab", "menciones", "e"),
                   full.names = TRUE),
        function(f) "motivo" %in% names(jsonlite::read_json(f)), NA))
    fallos <- c(
        "tablas excluidas con filas" =
            sum(vapply(fuera, function(t) n(sprintf(
                'SELECT count(*) FROM "%s"', t)), 0)),
        "piezas de medios no transcritos" =
            sum(.medio_decision(canales) != "todo"),
        "voces sin ficha" = n(
            "SELECT count(*) FROM voz_persona WHERE ente_id IS NULL"),
        "vínculos no documentados" = n(paste(
            "SELECT count(*) FROM contertulio_vinculo",
            "WHERE estado <> 'documentado'")),
        "obras sin qid" = n(
            "SELECT count(*) FROM obra WHERE coincidencia <> 'qid'"),
        "nacimientos con día" = n(paste(
            "SELECT count(*) FROM persona_nacimiento",
            "WHERE length(fecha) > 4")),
        "imágenes con correo" = n(
            "SELECT count(*) FROM wd_imagen WHERE autor LIKE '%@%'"),
        "entradillas" = n(
            "SELECT count(*) FROM columna WHERE entradilla IS NOT NULL"),
        "autoría humana" = n(paste(
            "SELECT count(*) FROM ente", "WHERE creado_por NOT LIKE '%:%'",
            "AND creado_por NOT IN ('ejemplo', 'responsable')")),
        "retribuciones fuera de la muestra" =
            sum(!names(retrib$personas) %in% ids),
        "nacimientos de Wikidata con día" = n(paste(
            "SELECT count(*) FROM wd_dato",
            "WHERE propiedad = 'P569' AND length(valor) > 4")),
        "sin aviso dentro de la base" =
            as.integer(!"demo_aviso" %in% DBI::dbListTables(d)),
        "SOCIAL-LAB con vídeos o cuentas" = sum(
            file.exists(file.path(datos, "botlab", "videos_cuentas.json")),
            .demo_grep(file.path(datos, "botlab"),
                       '"v":\\s*"[A-Za-z0-9_-]{11}"')
        ),
        "parejas en parentescos" =
            .demo_grep(file.path(datos, "parentescos.json"), "P451"),
        # textos de SOCIAL-LAB (revisión jurídica 13, C8)
        "textos de X en SOCIAL-LAB" = sum(bl$red != "youtube"),
        "textos con fecha que no es solo el mes" =
            sum(nchar(bl$fecha) != 7L),
        "entidades de citas con motivo (título de vídeo)" = em,
        "textos con nombre de pila de la lista" =
            sum(.bld_pila(bl$texto, Rt)),
        "textos que casan con demo_texto.csv" =
            sum(.bld_excluir(bl$texto, Rt) != ""),
        "emojis convertidos en texto" = sum(
            grepl("<3|:\\)|\\(:", bl$texto) |
                .bld_plano("\U0001F49C") != ""),
        # teléfono: 9 cifras sueltas en un texto (no dentro de un hash, un
        # decimal, una URL ni como valor numérico del JSON)
        "correos o teléfonos en los datos" = .demo_grep(
            datos,
            paste0(
                "[[:alnum:]._%+-]+@[[:alnum:]-]+\\.[[:alnum:].-]*[a-z]{2,}",
                "|(?<![0-9a-f.:,\\[/_])(\\+34 ?)?[6-9][0-9]{2} ?[0-9]{3} ?",
                "[0-9]{3}",
                "(?![0-9a-f])"
            )
        )
    )
    for (k in names(fallos)) {
        message(sprintf("demo_comprobar: %-36s %s", k,
                        if (fallos[[k]] == 0) "ok" else fallos[[k]]))
    }
    if (any(fallos != 0)) {
        stop("demo_comprobar: la minibase no cumple la revisión jurídica")
    }
    invisible(TRUE)
}

#' Deja en la minibase solo la transcripción que publica la web
#'
#' Rehace los segmentos de cada pieza desde su JSON publicado
#' (`datos/hechos/t/pie_<id>.json`): mismos turnos, mismo texto (con oyentes
#' tapados) y solo los tramos que la web muestra. Cada turno conserva la voz
#' del segmento original que empieza en ese instante. Las piezas sin JSON
#' salen de la muestra. Revisión jurídica 12.
#' @param base Minibase de `demo_base()`.
#' @param datos Datos de la web de `demo_datos()`.
#' @return Invisible: número de piezas que quedan.
#' @export
demo_transcripcion_web <- function(base = "data/demo/demo.sqlite",
                                   datos = "data/demo/datos") {
    d <- DBI::dbConnect(RSQLite::SQLite(), base)
    on.exit(DBI::dbDisconnect(d))
    q <- function(sql, ...) DBI::dbGetQuery(d, sql, ...)
    x <- function(sql, ...) DBI::dbExecute(d, sql, ...)
    pz <- q(paste(
        "SELECT p.id, p.fuente_id, t.id AS tid FROM pieza p",
        "JOIN transcripcion t ON t.fuente_id = p.fuente_id"
    ))
    DBI::dbWithTransaction(d, {
        for (i in seq_len(nrow(pz))) {
            f <- file.path(datos, "hechos", "t", paste0(pz$id[i], ".json"))
            if (!file.exists(f)) {
                x("DELETE FROM pieza WHERE id = ?", params = list(pz$id[i]))
                next
            }
            turnos <- jsonlite::read_json(f)$turnos
            orig <- q(paste(
                "SELECT t_inicio, hablante_local FROM transcripcion_segmento",
                "WHERE transcripcion_id = ? ORDER BY t_inicio"
            ), params = list(pz$tid[i]))
            voz <- function(t) {
                k <- which(orig$t_inicio <= t + 0.05)
                if (length(k)) orig$hablante_local[max(k)] else NA_character_
            }
            x("DELETE FROM transcripcion_segmento WHERE transcripcion_id = ?",
              params = list(pz$tid[i]))
            for (j in seq_along(turnos)) {
                tu <- turnos[[j]]
                x(paste(
                    "INSERT INTO transcripcion_segmento",
                    "(transcripcion_id, n, t_inicio, t_fin, texto,",
                    "hablante_local) VALUES (?, ?, ?, ?, ?, ?)"
                ), params = list(pz$tid[i], j, tu$t, tu$fin, tu$texto,
                                 voz(tu$t)))
            }
        }
        # lo que colgaba de las piezas que han salido
        for (t in c("afirmacion", "transcripcion")) {
            x(sprintf(paste(
                "DELETE FROM %s",
                "WHERE fuente_id NOT IN (SELECT fuente_id FROM pieza)"
            ), t))
        }
        x(paste(
            "DELETE FROM transcripcion_segmento WHERE transcripcion_id",
            "NOT IN (SELECT id FROM transcripcion)"
        ))
        for (t in c("pieza_ente", "pieza_tramo")) {
            x(sprintf(paste(
                "DELETE FROM %s", "WHERE pieza_id NOT IN (SELECT id FROM pieza)"
            ), t))
        }
        x(paste(
            "DELETE FROM voz_persona WHERE transcripcion_id NOT IN",
            "(SELECT id FROM transcripcion)"
        ))
    })
    x("VACUUM")
    invisible(q("SELECT count(*) n FROM pieza")$n)
}

# textos de SOCIAL-LAB que salen en la minibase: mensajes de las fichas
# (`red` de la ficha) y ejemplos de las entidades de citas (`red` según `f`)
.demo_textos_botlab <- function(dir) {
    fila <- function(red, fecha, texto) data.frame(
        red = as.character(red), fecha = as.character(fecha),
        texto = as.character(texto), stringsAsFactors = FALSE)
    out <- fila(character(), character(), character())
    for (f in list.files(file.path(dir, "bloques"), full.names = TRUE)) {
        for (x in jsonlite::read_json(f)) {
            for (m in x$ultimos) {
                out <- rbind(out, fila(x$red, m$t %||% "", m$texto))
            }
        }
    }
    for (f in list.files(file.path(dir, "menciones", "e"),
                         full.names = TRUE)) {
        for (z in jsonlite::read_json(f)$ejemplos) {
            red <- if (identical(z$f, "yt")) "youtube" else z$f %||% "?"
            out <- rbind(out, fila(red, z$fecha %||% "", z$texto))
        }
    }
    out
}

# cuántos archivos (JSON) de una carpeta o archivo contienen el patrón
.demo_grep <- function(ruta, patron) {
    f <- if (dir.exists(ruta)) {
        list.files(ruta, pattern = "\\.json$", recursive = TRUE,
                   full.names = TRUE)
    } else {
        ruta[file.exists(ruta)]
    }
    sum(vapply(f, function(a) {
        any(grepl(patron, readLines(a, warn = FALSE, encoding = "UTF-8"),
                  perl = TRUE))
    }, TRUE))
}

# quita el id de vídeo («v») de los picos de menciones de SOCIAL-LAB
.demo_sin_videos <- function(dir) {
    f <- list.files(file.path(dir, "menciones"), pattern = "\\.json$",
                    recursive = TRUE, full.names = TRUE)
    quitar <- function(x) {
        if (is.list(x)) {
            # solo las listas con nombre pueden llevar la clave «v»; una
            # lista sin nombres (un vector JSON) se deja entera
            if (!is.null(names(x))) x <- x[names(x) != "v"]
            x <- lapply(x, quitar)
        }
        x
    }
    for (a in f) {
        j <- jsonlite::read_json(a)
        jsonlite::write_json(quitar(j), a, auto_unbox = TRUE, null = "null",
                             na = "null", digits = NA)
    }
    invisible(length(f))
}
