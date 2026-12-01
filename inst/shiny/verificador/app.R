# =============================================================================
# Verificador — app local de revisión humana
#
# Se abre con realidad::verificador() (o devtools::load_all(); verificador()).
#
#   Intervenciones → declaraciones: buscar en el texto oficial, ver el vídeo,
#     copiar un fragmento LITERAL y marcar inicio/fin. El fragmento se valida
#     contra el texto: no se puede escribir nada que no esté en la fuente.
#   Declaraciones: verificar o descartar candidatas (con los motivos por los
#     que no pasaron la verificación automática) y auditar las automáticas
#     (nivel 1): ratificar o retirar una muestra al azar.
#   Contrastes: candidatas «anunciado vs votado» detectadas por reglas;
#     convertir en declaración (+ relación candidata) o descartar con motivo.
#   Medios: piezas descubiertas en canales de YouTube, podcasts de radio y
#     canales propios; decidir cuáles capturar (solo de canales comprobados)
#     o descartarlas con motivo.
#   Audio: fuentes capturadas de medios. Transcribir en local (Whisper) y,
#     escuchando el original, crear declaraciones con su marca de tiempo.
#     La transcripción solo localiza: el texto lo fija quien escucha.
#   Wikidata: verificar o descartar propuestas de QID.
# =============================================================================

library(shiny)

con <- db_conectar(getShinyOption("realidad.db", "data/realidad.sqlite"))
onStop(function() DBI::dbDisconnect(con))
q <- function(sql, ...) DBI::dbGetQuery(con, sql, ...)

tema <- bslib::bs_theme(
    version = 5, bg = "#ffffff", fg = "#161616", primary = "#161616",
    base_font = bslib::font_google("Oswald", wght = "300..600"),
    heading_font = bslib::font_google("Oswald", wght = "300..600"),
    "border-radius" = "0", "btn-border-radius" = "0", "input-border-radius" = "0")

tabla <- function(df, ...) DT::datatable(df, selection = "single", rownames = FALSE,
    options = list(pageLength = 15, dom = "tip", scrollX = TRUE, language = list(
        info = "_START_–_END_ de _TOTAL_", paginate = list(previous = "‹", `next` = "›"))), ...)

ui <- bslib::page_navbar(
    title = "REALIDAD · verificador", theme = tema,
    header = tagList(tags$style(HTML("
        h1, h2, h3, h4, .navbar-brand, .nav-link { text-transform: uppercase; letter-spacing: .04em; }
        .texto-oficial { max-height: 420px; overflow-y: auto; border: 1px solid #e4e4e4;
                         padding: 1rem; font-weight: 300; line-height: 1.6; white-space: pre-wrap; }
        .meta { color: #6b6b6b; font-size: .9rem; }
        .contexto { color: #8a8a8a; font-weight: 300; }
        .motivos { color: #a33; font-size: .9rem; }
        video, audio { width: 100%; }
        video { background: #000; }")),
        tags$script(HTML("Shiny.addCustomMessageHandler('ir', function(t) {
            var a = document.getElementById('aud'); if (a) { a.currentTime = t; a.play(); } });"))),
    bslib::nav_item(textInput("verificador", NULL, getShinyOption("realidad.usuario", ""),
                              placeholder = "tu nombre", width = "180px")),

    bslib::nav_panel("Intervenciones",
        bslib::layout_sidebar(
            sidebar = bslib::sidebar(width = 280,
                textInput("q_texto", "Texto contiene"),
                textInput("q_orador", "Orador contiene"),
                checkboxInput("q_con_texto", "Solo con texto extraído", TRUE),
                actionButton("buscar", "Buscar", class = "btn-primary w-100")),
            DT::DTOutput("t_intervenciones"),
            uiOutput("detalle_intervencion"))),

    bslib::nav_panel("Declaraciones",
        bslib::layout_sidebar(
            sidebar = bslib::sidebar(width = 220,
                radioButtons("d_estado", "Estado", c("candidata", "automática (nivel 1)" = "auto",
                                                     "verificada (nivel 2)" = "verificada", "descartada")),
                hr(),
                uiOutput("auditoria"),
                actionButton("d_muestra", "Muestra al azar (20)", class = "w-100")),
            DT::DTOutput("t_declaraciones"),
            uiOutput("detalle_declaracion"))),

    bslib::nav_panel("Contrastes",
        bslib::layout_sidebar(
            sidebar = bslib::sidebar(width = 240,
                radioButtons("c_resultado", "Anunciado vs votado",
                             c("distinto", "mixto", "coherente", "sin_voto")),
                radioButtons("c_estado", "Estado", c("pendiente", "convertida", "descartada")),
                hr(), uiOutput("c_resumen")),
            DT::DTOutput("t_contrastes"),
            uiOutput("detalle_contraste"))),

    bslib::nav_panel("Medios",
        bslib::layout_sidebar(
            sidebar = bslib::sidebar(width = 260,
                radioButtons("m_estado", "Estado", c("pendiente", "capturar", "capturada", "descartada")),
                selectInput("m_tipo", "Tipo", c("todos" = "", "entrevista", "rueda_prensa", "debate",
                                                "parlamento", "mitin", "tertulia", "sin tipo" = "-")),
                checkboxInput("m_mencion", "Solo con algún ente identificado", TRUE),
                textInput("m_texto", "Título contiene"),
                hr(), uiOutput("m_resumen")),
            DT::DTOutput("t_medios"),
            uiOutput("detalle_pieza"))),

    bslib::nav_panel("Audio",
        bslib::layout_sidebar(
            sidebar = bslib::sidebar(width = 240,
                radioButtons("a_estado", "Fuentes de medios", c("transcritas", "sin transcribir")),
                p(class = "meta", "Transcribir ocupa la app mientras dura (unos segundos por minuto de audio)."),
                actionButton("a_transcribir", "Transcribir la seleccionada", class = "w-100")),
            DT::DTOutput("t_audio"),
            uiOutput("detalle_audio"))),

    bslib::nav_panel("Wikidata",
        bslib::layout_sidebar(
            sidebar = bslib::sidebar(width = 260,
                radioButtons("w_orden", "Mostrar primero", c("ambiguas" = "amb", "menor puntuación" = "baja")),
                hr(),
                p(class = "meta", "Verificación en bloque: propuestas con puntuación ≥ 0,95 y un único candidato."),
                actionButton("w_bloque", "Verificar en bloque…", class = "w-100")),
            DT::DTOutput("t_wikidata"),
            uiOutput("detalle_wikidata")))
)

server <- function(input, output, session) {
    cambios <- reactiveVal(0)
    tocar <- function() cambios(cambios() + 1)
    quien <- reactive({
        v <- trimws(input$verificador)
        validate(need(nzchar(v), "Escribe tu nombre arriba a la derecha: firma cada verificación."))
        v
    })
    avisar <- function(expr, ok) tryCatch({ expr; showNotification(ok, type = "message"); tocar() },
                                          error = function(e) showNotification(conditionMessage(e), type = "error", duration = 8))

    # --- Intervenciones -------------------------------------------------------
    intervenciones <- eventReactive(list(input$buscar, cambios()), {
        q("SELECT x.id, x.sesion, e.nombre AS orador, x.organo, x.pagina,
                  (SELECT COUNT(*) FROM declaracion d WHERE d.intervencion_id = x.id) AS decl,
                  substr(x.texto, 1, 140) AS inicio
           FROM intervencion x JOIN ente e ON e.id = x.hablante_id
           WHERE (:t = '' OR x.texto LIKE '%' || :t || '%')
             AND (:o = '' OR e.nombre LIKE '%' || :o || '%')
             AND (:c = 0 OR x.texto IS NOT NULL)
           ORDER BY x.sesion DESC, x.hora_inicio DESC LIMIT 500",
          params = list(t = trimws(input$q_texto), o = trimws(input$q_orador), c = as.integer(input$q_con_texto)))
    }, ignoreNULL = FALSE)

    output$t_intervenciones <- DT::renderDT(tabla(intervenciones()[, -1]))

    sel_int <- reactive({
        i <- input$t_intervenciones_rows_selected
        req(length(i), i <= nrow(intervenciones()))
        x <- q("SELECT x.*, e.nombre AS orador, f.url_original AS url_pdf
                FROM intervencion x JOIN ente e ON e.id = x.hablante_id JOIN fuente f ON f.id = x.fuente_id
                WHERE x.id = ?", params = list(intervenciones()$id[i]))
        req(nrow(x) == 1)
        x
    })

    output$detalle_intervencion <- renderUI({
        x <- sel_int()
        inis <- q("SELECT num_expediente, objeto_iniciativa, fase FROM intervencion_iniciativa
                   WHERE intervencion_id = ?", params = list(x$id))
        temas <- q("SELECT id, nombre FROM tema ORDER BY nombre")
        tagList(hr(),
            h3(x$orador),
            p(class = "meta", sprintf("%s · %s · %s–%s · %s", x$sesion, x$organo, x$hora_inicio, x$hora_fin, x$cargo)),
            p(class = "meta", paste(sprintf("%s: %s", inis$num_expediente, inis$objeto_iniciativa), collapse = " · ")),
            p(a("PDF del Diario (página)", href = paste0(x$url_pdf, "#page=", x$pagina), target = "_blank"), " · ",
              if (!is.na(x$url_video)) a("vídeo oficial", href = x$url_video, target = "_blank")),
            bslib::layout_columns(col_widths = c(6, 6),
                div(if (!is.na(x$url_video)) tags$video(id = "vid", controls = NA, preload = "metadata", src = x$url_video),
                    div(class = "mt-2",
                        tags$button(class = "btn btn-outline-dark btn-sm", "Marcar inicio",
                            onclick = "Shiny.setInputValue('marca_ini', document.getElementById('vid').currentTime, {priority:'event'})"),
                        tags$button(class = "btn btn-outline-dark btn-sm", "Marcar fin",
                            onclick = "Shiny.setInputValue('marca_fin', document.getElementById('vid').currentTime, {priority:'event'})")),
                    bslib::layout_columns(numericInput("t_ini", "Inicio (s)", NA, min = 0),
                                          numericInput("t_fin", "Fin (s)", NA, min = 0))),
                div(class = "texto-oficial", if (is.na(x$texto)) em("Sin texto extraído.") else x$texto)),
            textAreaInput("fragmento", "Fragmento literal (cópialo del texto oficial)", width = "100%", rows = 3),
            bslib::layout_columns(
                selectizeInput("temas", "Temas", setNames(temas$id, temas$nombre), multiple = TRUE),
                textInput("tema_nuevo", "Tema nuevo (opcional)"),
                selectizeInput("sobre", "Sobre (OPINAN)", NULL, multiple = TRUE)),
            checkboxInput("comprobado", "He comprobado el fragmento y su contexto contra el vídeo o el PDF (nivel 2, a mi nombre). Si no, se intenta la verificación automática."),
            actionButton("crear", "Crear declaración", class = "btn-primary"))
    })

    observe({
        sel_int()
        entes <- q("SELECT id, nombre || ' (' || tipo || ')' AS etiqueta FROM ente ORDER BY nombre")
        updateSelectizeInput(session, "sobre", choices = setNames(entes$id, entes$etiqueta), server = TRUE)
    })
    observeEvent(input$marca_ini, updateNumericInput(session, "t_ini", value = round(input$marca_ini, 1)))
    observeEvent(input$marca_fin, updateNumericInput(session, "t_fin", value = round(input$marca_fin, 1)))

    observeEvent(input$crear, {
        x <- sel_int(); v <- quien()
        tryCatch({
            temas <- input$temas
            if (nzchar(trimws(input$tema_nuevo))) temas <- c(temas, alta_tema(con, trimws(input$tema_nuevo)))
            num <- function(n) if (is.null(n) || is.na(n)) NULL else n
            id <- declaracion_desde_intervencion(con, x$id, input$fragmento,
                t_inicio = num(input$t_ini), t_fin = num(input$t_fin),
                temas = temas, sobre = input$sobre %||% character(0),
                verificar = isTRUE(input$comprobado), verificador = v)
            d <- q("SELECT estado, nivel, comprobacion FROM declaracion WHERE id = ?", params = list(id))
            updateTextAreaInput(session, "fragmento", value = "")
            showNotification(duration = 10, type = if (d$estado == "candidata") "warning" else "message",
                if (isTRUE(d$nivel == 2)) "Declaración creada y verificada a tu nombre (nivel 2)."
                else if (isTRUE(d$nivel == 1)) "Literal comprobado automáticamente (nivel 1): publicable."
                else paste("Queda candidata para revisión humana:", d$comprobacion))
            tocar()
        }, error = function(e) showNotification(conditionMessage(e), type = "error", duration = 8))
    })

    # --- Declaraciones --------------------------------------------------------
    muestra <- reactiveVal(NULL)
    observeEvent(input$d_muestra, {
        muestra(auditoria_muestra(con, 20)$id)
        updateRadioButtons(session, "d_estado", selected = "auto")
    })
    observeEvent(input$d_estado, if (input$d_estado != "auto") muestra(NULL), ignoreInit = TRUE)

    declaraciones <- reactive({
        cambios()
        filtro <- switch(input$d_estado,
            auto = "d.estado = 'verificada' AND d.nivel = 1",
            verificada = "d.estado = 'verificada' AND d.nivel = 2",
            sprintf("d.estado = '%s'", input$d_estado))
        d <- q(paste("SELECT d.id, e.nombre AS hablante, d.texto_literal, d.t_inicio, d.pagina, d.nivel,
                             d.contexto_antes, d.contexto_despues, d.comprobacion,
                             f.url_original, d.creado_por, d.verificado_por
                      FROM declaracion d JOIN ente e ON e.id = d.hablante_id JOIN fuente f ON f.id = d.fuente_id
                      WHERE", filtro, "ORDER BY d.creado_en DESC"))
        if (!is.null(muestra())) d <- d[d$id %in% muestra(), ]
        d
    })
    output$t_declaraciones <- DT::renderDT(tabla(declaraciones()[, c("hablante", "texto_literal", "creado_por", "verificado_por")]))

    output$auditoria <- renderUI({
        cambios()
        a <- auditoria_auto(con)
        div(class = "meta",
            p(strong("Auditoría de las automáticas")),
            p(sprintf("%d vigentes · %d revisadas: %d ratificadas, %d retiradas%s",
                      a$automaticas, a$revisadas, a$ratificadas, a$retiradas,
                      if (a$revisadas) sprintf(" (%.0f %%)", 100 * a$tasa_retirada) else "")),
            if (a$suspendida) p(class = "motivos", "SUSPENDIDA: más del 5 % retiradas. Revisa las reglas de contexto."))
    })

    output$detalle_declaracion <- renderUI({
        i <- input$t_declaraciones_rows_selected; req(length(i), i <= nrow(declaraciones()))
        d <- declaraciones()[i, ]
        enlace <- if (!is.na(d$t_inicio)) paste0(d$url_original, "#t=", d$t_inicio) else d$url_original
        tagList(hr(), h4(d$hablante),
                tags$blockquote(
                    if (!is.na(d$contexto_antes)) span(class = "contexto", d$contexto_antes, " "),
                    strong(d$texto_literal),
                    if (!is.na(d$contexto_despues)) span(class = "contexto", " ", d$contexto_despues)),
                p(a("Fuente original", href = enlace, target = "_blank"),
                  if (!is.na(d$pagina)) span(class = "meta", " · página ", d$pagina)),
                if (!is.na(d$comprobacion) && d$comprobacion != "ok")
                    div(class = "motivos", p("No pasó la verificación automática:"),
                        tags$ul(lapply(strsplit(d$comprobacion, "; ")[[1]], tags$li))),
                switch(input$d_estado,
                    candidata = div(actionButton("d_verificar", "Verificar", class = "btn-primary"),
                                    actionButton("d_descartar", "Descartar")),
                    auto = div(p(class = "meta", "Comprueba que el fragmento no tergiversa lo dicho en su contexto."),
                               actionButton("d_ratificar", "Ratificar (nivel 2)", class = "btn-primary"),
                               actionButton("d_retirar", "Retirar"))))
    })
    sel_dec <- reactive(declaraciones()$id[input$t_declaraciones_rows_selected])
    observeEvent(input$d_verificar, avisar(verificar_declaracion(con, sel_dec(), quien()), "Verificada."))
    observeEvent(input$d_descartar, avisar(descartar(con, "declaracion", sel_dec(), quien()), "Descartada."))
    observeEvent(input$d_ratificar, avisar(ratificar_declaracion(con, sel_dec(), quien()), "Ratificada."))
    observeEvent(input$d_retirar, avisar(retirar_declaracion(con, sel_dec(), quien()), "Retirada: cuenta en la auditoría."))

    # --- Contrastes -----------------------------------------------------------
    contrastes <- reactive({
        cambios()
        q("SELECT c.*, e.nombre AS hablante, x.sesion, x.texto, x.url_video,
                  f.url_original || '#page=' || x.pagina AS url_pdf
           FROM contraste_candidato c JOIN ente e ON e.id = c.hablante_id
           JOIN intervencion x ON x.id = c.intervencion_id JOIN fuente f ON f.id = x.fuente_id
           WHERE c.resultado = ? AND c.estado = ? ORDER BY x.sesion DESC",
          params = list(input$c_resultado, input$c_estado))
    })
    output$c_resumen <- renderUI({
        cambios()
        r <- q("SELECT resultado, estado, COUNT(*) AS n FROM contraste_candidato GROUP BY 1, 2")
        div(class = "meta", p(strong("Corpus")),
            lapply(split(r, r$resultado), function(x) p(sprintf("%s: %s", x$resultado[1],
                paste(sprintf("%d %s", x$n, x$estado), collapse = " · ")))))
    })
    output$t_contrastes <- DT::renderDT(tabla(contrastes()[, c("sesion", "hablante", "anunciado", "votos", "frase")]))

    sel_con <- reactive({
        i <- input$t_contrastes_rows_selected
        req(length(i), i <= nrow(contrastes()))
        contrastes()[i, ]
    })
    output$detalle_contraste <- renderUI({
        c1 <- sel_con()
        cx <- comprobar_contexto(c1$texto, c1$frase, contexto_reglas())
        ids <- strsplit(c1$votacion_ids, ";")[[1]]
        v <- q(sprintf("SELECT x.id, x.sesion, x.numero, x.fecha, x.titulo, x.titulo_subgrupo, x.texto_subgrupo,
                               x.texto_expediente, f.url_original
                        FROM votacion x JOIN fuente f ON f.id = x.fuente_id WHERE x.id IN (%s)", .lista_sql(ids)))
        v <- v[match(ids, v$id), ]
        votos <- strsplit(c1$votos, ";")[[1]]; pos <- strsplit(paste0(c1$posiciones_grupo, ";"), ";")[[1]]
        tagList(hr(), h4(c1$hablante),
            p(class = "meta", sprintf("%s · %s · %s · regla %s (reglas %s)", c1$sesion, c1$num_expediente,
                                      c1$fase, c1$regla, c1$version_reglas)),
            tags$blockquote(span(class = "contexto", cx$antes, " "), strong(c1$frase),
                            span(class = "contexto", " ", cx$despues)),
            p(a("PDF del Diario", href = c1$url_pdf, target = "_blank"), " · ",
              if (!is.na(c1$url_video)) a("vídeo", href = c1$url_video, target = "_blank")),
            p(strong(sprintf("Anuncia: %s", c1$anunciado))),
            tags$ul(lapply(seq_len(nrow(v)), function(k) tags$li(
                sprintf("Votación %s/%s (%s): votó %s%s · ", v$sesion[k], v$numero[k], v$fecha[k], votos[k],
                        if (length(pos) >= k && nzchar(pos[k])) paste0(", su grupo ", pos[k]) else ""),
                span(class = "meta", paste(na.omit(c(v$titulo_subgrupo[k], v$texto_subgrupo[k])), collapse = " ")),
                " ", a("JSON oficial", href = v$url_original[k], target = "_blank")))),
            p(class = "meta", "Comprueba que el anuncio se refiere a ESTA iniciativa y a estas votaciones ",
              "(no a una enmienda u otro punto). Convertir crea la declaración (literal) y, si el voto es distinto, ",
              "una relación «contradicción» candidata que deberá verificar otra persona."),
            if (c1$estado == "pendiente") div(
                actionButton("c_convertir", "Convertir", class = "btn-primary"),
                textInput("c_motivo", NULL, placeholder = "motivo del descarte"),
                actionButton("c_descartar", "Descartar")))
    })
    observeEvent(input$c_convertir, avisar(contraste_convertir(con, sel_con()$id, quien()),
                                           "Convertida: declaración creada (y relación candidata si procede)."))
    observeEvent(input$c_descartar, {
        if (!nzchar(trimws(input$c_motivo))) return(showNotification("Escribe el motivo del descarte.", type = "warning"))
        avisar(contraste_descartar(con, sel_con()$id, trimws(input$c_motivo), quien()), "Descartada.")
    })

    # --- Medios ---------------------------------------------------------------
    piezas <- reactive({
        cambios()
        q("SELECT p.id, substr(p.publicado_en, 1, 10) AS fecha, c.nombre AS canal, c.estado AS canal_estado,
                  p.tipo_pieza AS tipo, p.titulo,
                  (SELECT group_concat(e.nombre, ' · ') FROM pieza_ente pe JOIN ente e ON e.id = pe.ente_id
                    WHERE pe.pieza_id = p.id) AS entes
           FROM pieza p JOIN canal c ON c.id = p.canal_id
           WHERE p.estado = :e
             AND (:t = '' OR (:t = '-' AND p.tipo_pieza IS NULL) OR p.tipo_pieza = :t)
             AND (:m = 0 OR EXISTS (SELECT 1 FROM pieza_ente pe WHERE pe.pieza_id = p.id))
             AND (:x = '' OR p.titulo LIKE '%' || :x || '%')
           ORDER BY p.publicado_en DESC LIMIT 1000",
          params = list(e = input$m_estado, t = input$m_tipo, m = as.integer(input$m_mencion),
                        x = trimws(input$m_texto)))
    })
    output$m_resumen <- renderUI({
        cambios()
        r <- q("SELECT c.estado AS canal, p.estado, COUNT(*) AS n FROM pieza p JOIN canal c ON c.id = p.canal_id
                GROUP BY 1, 2")
        div(class = "meta", p(strong("Piezas por estado del canal")),
            lapply(split(r, r$canal), function(x) p(sprintf("canal %s: %s", x$canal[1],
                paste(sprintf("%d %s", x$n, x$estado), collapse = " · ")))),
            p("Solo se capturan piezas de canales comprobados (activo). Los pendientes se confirman en ",
              code("modelo/medios/canales.csv"), "."))
    })
    output$t_medios <- DT::renderDT(tabla(piezas()[, c("fecha", "canal", "tipo", "entes", "titulo")]))

    sel_pie <- reactive({
        i <- input$t_medios_rows_selected
        req(length(i), i <= nrow(piezas()))
        x <- q("SELECT p.*, c.nombre AS canal, c.estado AS canal_estado, c.propio, c.comprobado_via
                FROM pieza p JOIN canal c ON c.id = p.canal_id WHERE p.id = ?", params = list(piezas()$id[i]))
        req(nrow(x) == 1)
        x
    })
    output$detalle_pieza <- renderUI({
        x <- sel_pie()
        m <- q("SELECT e.nombre, pe.campo, pe.clave FROM pieza_ente pe JOIN ente e ON e.id = pe.ente_id
                WHERE pe.pieza_id = ?", params = list(x$id))
        tagList(hr(), h4(x$titulo),
            p(class = "meta", sprintf("%s · %s%s · %s%s", x$canal, x$canal_estado,
                                      if (x$propio == 1) " · canal propio" else "", substr(x$publicado_en, 1, 16),
                                      if (!is.na(x$duracion_s)) sprintf(" · %d min", round(x$duracion_s / 60)) else ""),
              if (!is.na(x$comprobado_via)) span(" · comprobado en ", a(x$comprobado_via, href = x$comprobado_via, target = "_blank"))),
            p(a("Original", href = x$url, target = "_blank"),
              if (!is.na(x$url_media)) span(" · ", a("audio", href = x$url_media, target = "_blank"))),
            if (nrow(m)) p(class = "meta", "Menciones (por nombre exacto): ",
                           paste(sprintf("%s («%s» en %s)", m$nombre, m$clave, m$campo), collapse = "; ")),
            if (!is.na(x$descripcion)) div(class = "texto-oficial", x$descripcion),
            p(class = "meta", "La descripción es del canal: sirve para decidir qué capturar, no es fuente de lo dicho. ",
              "Lo que se cite saldrá del audio original, transcrito como candidato y verificado."),
            if (x$estado == "pendiente") div(
                actionButton("m_capturar", "Capturar", class = "btn-primary"),
                textInput("m_motivo", NULL, placeholder = "motivo del descarte"),
                actionButton("m_descartar", "Descartar")))
    })
    observeEvent(input$m_capturar, avisar(pieza_marcar(con, sel_pie()$id, "capturar", verificador = quien()),
                                          "En cola de captura."))
    observeEvent(input$m_descartar, {
        if (!nzchar(trimws(input$m_motivo))) return(showNotification("Escribe el motivo del descarte.", type = "warning"))
        avisar(pieza_marcar(con, sel_pie()$id, "descartada", trimws(input$m_motivo), quien()), "Descartada.")
    })

    # --- Audio ----------------------------------------------------------------
    audios <- reactive({
        cambios()
        q(sprintf("SELECT f.id, substr(f.fecha_publicacion, 1, 10) AS fecha, e.nombre AS medio, f.titulo,
                          f.ruta_archivo, f.url_original,
                          (SELECT t.id FROM transcripcion t WHERE t.fuente_id = f.id ORDER BY t.creado_en DESC LIMIT 1) AS tra,
                          (SELECT COUNT(*) FROM declaracion d WHERE d.fuente_id = f.id) AS decl
                   FROM fuente f JOIN pieza p ON p.fuente_id = f.id LEFT JOIN ente e ON e.id = f.medio_id
                   WHERE %s EXISTS (SELECT 1 FROM transcripcion t WHERE t.fuente_id = f.id)
                   ORDER BY f.fecha_publicacion DESC", if (input$a_estado == "transcritas") "" else "NOT"))
    })
    output$t_audio <- DT::renderDT(tabla(audios()[, c("fecha", "medio", "titulo", "decl")]))
    sel_aud <- reactive({
        i <- input$t_audio_rows_selected
        req(length(i), i <= nrow(audios()))
        audios()[i, ]
    })
    observeEvent(input$a_transcribir, {
        f <- sel_aud()
        if (!is.na(f$tra)) return(showNotification("Ya está transcrita.", type = "warning"))
        withProgress(message = "Transcribiendo…", value = 0.5,
                     avisar(transcribir_fuente(con, f$id), "Transcrita: los segmentos son candidatos."))
    })
    segmentos <- reactive({
        f <- sel_aud(); req(!is.na(f$tra))
        q("SELECT n, t_inicio, t_fin, hablante_local AS voz, texto FROM transcripcion_segmento
           WHERE transcripcion_id = ? ORDER BY n", params = list(f$tra))
    })
    output$t_segmentos <- DT::renderDT(DT::datatable(segmentos()[, c("t_inicio", "voz", "texto")], rownames = FALSE,
        selection = "multiple", options = list(pageLength = 12, dom = "tip", ordering = FALSE)))
    output$detalle_audio <- renderUI({
        f <- sel_aud()
        ruta <- f$ruta_archivo
        src <- if (!is.na(ruta) && file.exists(ruta)) {
            pref <- paste0("medio_", gsub("[^A-Za-z0-9]", "_", basename(dirname(ruta))))
            addResourcePath(pref, dirname(ruta))
            paste0(pref, "/", basename(ruta))
        }
        temas <- q("SELECT id, nombre FROM tema ORDER BY nombre")
        tagList(hr(), h4(f$titulo),
            p(class = "meta", f$medio, " · ", f$fecha, " · ", a("original", href = f$url_original, target = "_blank")),
            if (!is.null(src)) tags$audio(id = "aud", controls = NA, preload = "metadata", src = src)
            else p(class = "motivos", "Sin archivo local."),
            if (!is.na(f$tra)) tagList(
                p(class = "meta", "Selecciona uno o varios segmentos para saltar a ese momento y copiar su texto. ",
                  "La transcripción es de un modelo: corrige el texto escuchando hasta que sea literal."),
                DT::DTOutput("t_segmentos"),
                textAreaInput("a_texto", "Texto literal (escuchado en el original)", width = "100%", rows = 3),
                bslib::layout_columns(
                    selectizeInput("a_hablante", "Quién habla", NULL),
                    numericInput("a_ini", "Inicio (s)", NA, min = 0),
                    numericInput("a_fin", "Fin (s)", NA, min = 0)),
                bslib::layout_columns(
                    selectizeInput("a_temas", "Temas", setNames(temas$id, temas$nombre), multiple = TRUE),
                    selectizeInput("a_sobre", "Sobre (OPINAN)", NULL, multiple = TRUE)),
                checkboxInput("a_escuchado", "He escuchado el fragmento en el original: texto, hablante y contexto son correctos (nivel 2, a mi nombre)."),
                actionButton("a_crear", "Crear declaración", class = "btn-primary")))
    })
    observe({
        sel_aud()
        entes <- q("SELECT id, nombre || ' (' || tipo || ')' AS etiqueta FROM ente ORDER BY nombre")
        updateSelectizeInput(session, "a_hablante", choices = setNames(entes$id, entes$etiqueta), server = TRUE,
                             selected = character(0))
        updateSelectizeInput(session, "a_sobre", choices = setNames(entes$id, entes$etiqueta), server = TRUE)
    })
    observeEvent(input$t_segmentos_rows_selected, {
        s <- segmentos()[sort(input$t_segmentos_rows_selected), ]
        updateTextAreaInput(session, "a_texto", value = paste(s$texto, collapse = " "))
        updateNumericInput(session, "a_ini", value = min(s$t_inicio))
        updateNumericInput(session, "a_fin", value = max(s$t_fin))
        session$sendCustomMessage("ir", min(s$t_inicio))
    })
    observeEvent(input$a_crear, {
        f <- sel_aud(); v <- quien()
        if (!nzchar(input$a_hablante %||% "")) return(showNotification("Elige quién habla.", type = "warning"))
        avisar(declaracion_desde_transcripcion(con, f$tra, input$a_texto, input$a_hablante,
                                               input$a_ini, input$a_fin, temas = input$a_temas,
                                               sobre = input$a_sobre %||% character(0),
                                               verificar = isTRUE(input$a_escuchado), verificador = v),
               if (isTRUE(input$a_escuchado)) "Declaración verificada a tu nombre (nivel 2)."
               else "Declaración candidata: queda para que alguien la escuche y verifique.")
    })

    # --- Wikidata -------------------------------------------------------------
    propuestas <- reactive({
        cambios()
        q(paste("SELECT p.id, e.nombre, p.valor AS qid, p.puntuacion, p.detalle,
                        (SELECT COUNT(*) FROM identificador_propuesta p2
                         WHERE p2.ente_id = p.ente_id AND p2.sistema = p.sistema AND p2.estado = 'candidata') AS candidatos
                 FROM identificador_propuesta p JOIN ente e ON e.id = p.ente_id
                 WHERE p.estado = 'candidata' AND p.sistema = 'wikidata'",
                if (input$w_orden == "amb") "ORDER BY candidatos DESC, e.nombre" else "ORDER BY p.puntuacion, e.nombre"))
    })
    output$t_wikidata <- DT::renderDT(tabla(propuestas()[, c("nombre", "qid", "puntuacion", "candidatos")]))

    output$detalle_wikidata <- renderUI({
        i <- input$t_wikidata_rows_selected; req(length(i))
        p <- propuestas()[i, ]
        tagList(hr(), h4(p$nombre),
                p(a(p$qid, href = paste0("https://www.wikidata.org/wiki/", p$qid), target = "_blank"),
                  span(class = "meta", " · puntuación ", p$puntuacion)),
                p(class = "meta", p$detalle),
                actionButton("w_verificar", "Es la misma persona", class = "btn-primary"),
                actionButton("w_descartar", "No es"))
    })
    sel_wd <- reactive(propuestas()$id[input$t_wikidata_rows_selected])
    observeEvent(input$w_verificar, avisar(verificar_identificador(con, sel_wd(), quien()), "QID asignado."))
    observeEvent(input$w_descartar, avisar(descartar_identificador(con, sel_wd(), quien()), "Propuesta descartada."))

    observeEvent(input$w_bloque, {
        n <- sum(propuestas()$puntuacion >= 0.95 & propuestas()$candidatos == 1)
        showModal(modalDialog(title = "Verificación en bloque",
            p(sprintf("Se verificarán %d propuestas con puntuación ≥ 0,95 y un único candidato, firmadas por «%s».", n, quien())),
            p(class = "meta", "Nombre idéntico y legislaturas coincidentes. Revisa antes una muestra en Wikidata."),
            footer = tagList(modalButton("Cancelar"), actionButton("w_bloque_ok", "Verificar", class = "btn-primary"))))
    })
    observeEvent(input$w_bloque_ok, {
        removeModal()
        ids <- with(propuestas(), id[puntuacion >= 0.95 & candidatos == 1])
        avisar(for (id in ids) verificar_identificador(con, id, quien()), sprintf("%d QID asignados.", length(ids)))
    })
}

shinyApp(ui, server)
