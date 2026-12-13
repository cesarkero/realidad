# Triaje con la ficha (2026-12-14, solo medir): propone `no_comprobable` para
# futuro/propuesta/objetivo, cita de tercero y sin cifra. No escribe en la
# base. Uso: Rscript piloto_ficha_fija_triaje.R <fichas.jsonl> <salida.csv>
suppressMessages(devtools::load_all(quiet = TRUE))
a <- commandArgs(TRUE)
fi <- ficha_leer(a[1])
t <- do.call(rbind, lapply(fi, function(z) {
    f <- z$ficha
    org <- paste0("\\b(INE|CIS|Eurostat|OCDE|Banco (de Espa|Mundial|Central)|",
        "Comisi[óo]n Europea|Frontex|FMI|BCE|AIReF|Interior|Ministerio|",
        "Seguridad Social|Eurobar[óo]metro|AROPE|datos oficiales|",
        "Tribunal de Cuentas|Naciones Unidas|SEPE|Hacienda|Defensor)")
    causa <- if (is.null(f)) "sin_ficha" else if (isTRUE(f$cita_tercero))
        (if (grepl(org, z$literal, ignore.case = TRUE)) "cita_de_organismo" else
            "cita_tercero") else if (f$subtipo %in% c("prevision", "propuesta",
        "objetivo")) paste0("futuro_", f$subtipo) else if (!isTRUE(
        f$tiene_valor)) "sin_cifra" else ""
    data.frame(id = z$id, muestra = z$muestra, causa = causa,
        literal = z$literal, stringsAsFactors = FALSE)
}))
utils::write.csv(t, a[2], row.names = FALSE)
print(table(t$causa))
