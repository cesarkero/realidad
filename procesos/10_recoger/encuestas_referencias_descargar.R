# =============================================================================
# encuestas_referencias_descargar.R  —  ENCUESTAS: tablas del INE y del BOE
# (2026-11-24; notas/plan_encuestas.md). En RCIS se bajaron con curl a mano
# el 23-11-2026 (fuentes/POBLACION/encuestas/LEEME_tablas.md: URL, fecha y
# sha256 de cada una); este script las deja reproducibles. Los archivos ya
# están: no hace falta lanzarlo. No reescribe lo que existe.
#
# robots.txt: www.ine.es solo veta /cgi-bin/, /buscar/, /Test/, /Admin/ y
# /testin/; servicios.ine.es no tiene; en www.boe.es no se usa xml.php ni
# /datos/pdfs/. Pausa de 3 s, User-Agent del proyecto, sin correo.
# infoelectoral.interior.gob.es responde con un reto anti-bots (HTTP 403): no
# se intenta; el resultado de 2023 sale de la JEC en el BOE.
# Compresión: más de 5 MB → .gz (se guarda el sha256 del original en el
# manifiesto). Recortes: las tablas jaxiT3 de serie completa se filtran a los
# periodos que se usan, copiando las filas tal cual (cabecera incluida).
# Uso: Rscript procesos/10_recoger/encuestas_referencias_descargar.R
# =============================================================================
suppressMessages(devtools::load_all(quiet = TRUE))
ua <- "realidad-proyecto/0.1 (investigacion)"
ine <- file.path("fuentes", "POBLACION", "encuestas")
tempus <- "https://servicios.ine.es/wstempus/js/ES/DATOS_TABLA/"
jaxi <- "https://www.ine.es/jaxiT3/files/t/es/csv_bdsc/"
cel <- "https://www.ine.es/oficina_censo/"
tablas <- data.frame(
    url = c(
        paste0(tempus, "59591?tip=AM&nult=4"),
        paste0(tempus, "60129?tip=AM&nult=4"),
        paste0(tempus, "79275?tip=AM&nult=4"),
        paste0(jaxi, "59589.csv"),
        paste0(jaxi, "56938.csv"),
        paste0(tempus, "68519?tip=AM&nult=1"),
        paste0(tempus, "66601?tip=AM&nult=1"),
        paste0(tempus, "68524?tip=AM&nult=1"),
        paste0(jaxi, "68535.csv"),
        paste0(tempus, "29005?tip=AM&nult=1"),
        paste0(tempus, "65069?tip=AM&nult=4"),
        paste0(tempus, "65288?tip=AM&nult=4"),
        paste0(tempus, "65067?tip=AM&nult=4"),
        paste0(cel, "elecgen2026/elecgral_2026_lv_tab", c(
            "11", "10", "9", "3_mod", "5_mod", "4_mod", "12", "1"
        ), ".xlsx"),
        paste0(cel, "elecgen2023/Elecgral_2023_lv_tab", c("3", "11"), ".xlsx"),
        "https://www.ine.es/dyngs/CEL/es/index.htm?cid=1703",
        "https://www.ine.es/dyngs/Prensa/EG2026.pdf",
        "https://www.ine.es/dyngs/Prensa/es/EG2026.htm"
    ),
    destino = c(
        "ecp/ECP_59591_prov_sexo_edad5_nacionalidad.json",
        "ecp/ECP_60129_viviendasfam_prov_sexo_edad5_nacionalidad.json",
        "ecp/ECP_79275_prov_sexo_nacionalidad_paisnac.json",
        "ecp/ECP_59589_prov_sexo_edad1_total_2026.csv",
        "ecp/ECP_56938_nac_sexo_edad1_nacionalidad_paisnac_20250101.csv",
        "censo/CENSO_68519_prov_sexo_edad1_nacionalidad.json",
        "censo/CENSO_66601_prov_sexo_edad_nacionalidad_nivelestudios.json",
        "censo/CENSO_68524_prov_sexo_nacionalidad_tamanomun.json",
        "censo/CENSO_68535_mun_sexo_edad5_nacionalidad_FULL.csv",
        "padron/DPOP_29005_cifras_oficiales_municipio.json",
        "epa/EPA_65069_sexo_edad_nivelformacion.json",
        "epa/EPA_65288_ccaa_sexo_nivelformacion.json",
        "epa/EPA_65067_nacionalidad_sexo_nivelformacion.json",
        paste0("censo_electoral/elecgral_2026_lv_tab", c(
            "11", "10", "9", "3_mod", "5_mod", "4_mod", "12", "1"
        ), ".xlsx"),
        paste0("censo_electoral/Elecgral_2023_lv_tab", c("3", "11"), ".xlsx"),
        "censo_electoral/INE_CEL_cid1703_lista_tablas.htm",
        "censo_electoral/INE_nota_prensa_EG2026.pdf",
        "censo_electoral/INE_nota_prensa_EG2026.htm"
    ),
    # recorte de las series completas: columna y valor que se conservan
    recorte = c(
        "", "", "", "4~de 2026$", "5~^1 de enero de 2025$", rep("", 21)
    ),
    stringsAsFactors = FALSE
)
boe <- data.frame(
    url = c(
        "https://www.boe.es/boe/dias/2023/09/01/pdfs/BOE-A-2023-18907.pdf",
        "https://www.boe.es/diario_boe/txt.php?id=BOE-A-2023-18907",
        "https://www.boe.es/boe/dias/2023/09/16/pdfs/BOE-A-2023-19537.pdf",
        "https://www.boe.es/diario_boe/txt.php?id=BOE-A-2023-19537",
        "https://www.boe.es/boe/dias/2026/10/06/pdfs/BOE-A-2026-20742.pdf",
        "https://www.boe.es/diario_boe/txt.php?id=BOE-A-2026-20742"
    ),
    destino = c(
        file.path(
            "fuentes", "INFOELECTORAL", "congreso", "2023",
            c(
                "BOE-A-2023-18907_JEC_resultados_congreso_senado_2023.pdf",
                "BOE-A-2023-18907_JEC_resultados_congreso_senado_2023.html",
                "BOE-A-2023-19537_JEC_correccion_errores.pdf",
                "BOE-A-2023-19537_JEC_correccion_errores.html"
            )
        ),
        file.path("fuentes", "BOE", c(
            "BOE-A-2026-20742.pdf", "BOE-A-2026-20742.html"
        ))
    ),
    recorte = "",
    stringsAsFactors = FALSE
)
tablas$destino <- file.path(ine, tablas$destino)
todo <- rbind(tablas, boe)

bajar <- function(url, destino, recorte) {
    hay <- c(destino, paste0(destino, ".gz"))
    if (any(file.exists(hay))) return(invisible(FALSE))
    dir.create(dirname(destino), recursive = TRUE, showWarnings = FALSE)
    tmp <- tempfile()
    message("Descargo ", url)
    httr2::request(url) |> httr2::req_user_agent(ua) |>
        httr2::req_perform(path = tmp)
    if (nzchar(recorte)) {
        # filas tal cual: cabecera y las del periodo pedido
        col <- as.integer(sub("~.*", "", recorte))
        patron <- sub("^[0-9]+~", "", recorte)
        l <- readLines(tmp, encoding = "UTF-8", warn = FALSE)
        campo <- vapply(strsplit(l, ";", fixed = TRUE), function(x) {
            if (length(x) >= col) gsub("\"", "", x[col]) else ""
        }, "")
        l <- l[c(TRUE, grepl(patron, campo[-1]))]
        writeLines(l, tmp, useBytes = TRUE)
    }
    if (file.size(tmp) > 5e6) {
        message("  sha256 del original: ", digest::digest(file = tmp,
                                                         algo = "sha256"))
        con <- gzfile(paste0(destino, ".gz"), "wb")
        writeBin(readBin(tmp, "raw", file.size(tmp)), con)
        close(con)
    } else {
        file.copy(tmp, destino)
    }
    unlink(tmp)
    Sys.sleep(3)
    invisible(TRUE)
}
for (i in seq_len(nrow(todo))) {
    bajar(todo$url[i], todo$destino[i], todo$recorte[i])
}
manifiesto_sha256(c(ine, file.path("fuentes", "INFOELECTORAL", "congreso",
                                   "2023")))
