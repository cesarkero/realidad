# Piezas que hacen que los recogedores pasados de Python a R (ronda 4 de
# notas/plan_limpieza.md) escriban y lean igual que antes. Los valores
# esperados son los que da Python 3.12 con las mismas entradas.

test_that(".py_float() escribe los reales como str() de Python", {
    expect_equal(
        .py_float(c(40, -3, 0.1 + 0.2, 1e-05, 1.5e16, 38.466666666667,
                    123456789012345678, 0.0001)),
        c("40.0", "-3.0", "0.30000000000000004", "1e-05", "1.5e+16",
          "38.466666666667", "1.2345678901234568e+17", "0.0001")
    )
})

test_that(".html_unescape() resuelve entidades como html.unescape()", {
    expect_equal(
        .html_unescape(c("a &amp; b", "&aacute;&nbsp;x", "&#39;&#x27;&#128;",
                         "&notit; &amp &zz;", "&#0;&#11;")),
        c("a & b", "á x", "''€", "¬it; & &zz;", "�")
    )
})

test_that(".py_urljoin() resuelve como urllib.parse.urljoin()", {
    b <- "http://a/b/c/d;p?q"
    expect_equal(
        vapply(c("../g", "./", "..", "g;x?y#s", "//x.org/p", "?y", "#s",
                 "../../../g", "/./g", "g/../h", ""),
               function(u) .py_urljoin(b, u), "", USE.NAMES = FALSE),
        c("http://a/b/g", "http://a/b/c/", "http://a/b/",
          "http://a/b/c/g;x?y#s", "http://x.org/p", "http://a/b/c/d;p?y",
          "http://a/b/c/d;p?q#s", "http://a/g", "http://a/g", "http://a/b/c/h",
          "http://a/b/c/d;p?q")
    )
})

test_that("robots.txt: grupos como urllib, reglas por RFC 9309", {
    rp <- .robots_parsear(c("User-agent: *", "Disallow: /priv",
                            "Allow: /priv/pub", "", "User-agent: realidad",
                            "Disallow: /x"))
    ua <- "realidad-proyecto/0.1 (investigacion)"
    # el grupo «realidad» (contenido en el agente) gana a «*»
    expect_true(.robots_permite(rp, ua, "https://h.es/priv"))
    expect_false(.robots_permite(rp, ua, "https://h.es/x/1"))
    rp2 <- .robots_parsear(c("User-agent: *", "Disallow: /*.pdf$",
                             "Disallow: /priv", "Allow: /priv/pub",
                             "Disallow: /api/", "Allow: /*.rss$"))
    # «*» y «$» son comodines; decide la regla más larga
    expect_false(.robots_permite(rp2, ua, "https://h.es/f.pdf"))
    expect_true(.robots_permite(rp2, ua, "https://h.es/f.pdf?a=1"))
    expect_true(.robots_permite(rp2, ua, "https://h.es/priv/pub/a"))
    expect_false(.robots_permite(rp2, ua, "https://h.es/priv/a"))
    expect_true(.robots_permite(rp2, ua, "https://h.es/api/p/1/a.rss"))
    expect_false(.robots_permite(rp2, ua, "https://h.es/api/p/1/a.json"))
})

test_that(".csv_lineas() cita como csv.writer (QUOTE_MINIMAL)", {
    d <- data.frame(a = c("x", "a,b", "di \"no\""), b = c("", "1", "l\nm"))
    expect_equal(.csv_lineas(d),
                 c("a,b", "x,", "\"a,b\",1", "\"di \"\"no\"\"\",\"l\nm\""))
    expect_equal(.csv_lineas(d, sep = "\t", cabecera = FALSE)[2], "a,b\t1")
})

test_that(".py_json() escribe como json.dump(ensure_ascii=False)", {
    expect_equal(
        .py_json(list(a = 1L, b = "x\"y\nñ\u0001", c = list(), d = NULL,
                      e = list(lat = 40.5, f = TRUE))),
        paste0("{\"a\": 1, \"b\": \"x\\\"y\\nñ\\u0001\", \"c\": [], ",
               "\"d\": null, \"e\": {\"lat\": 40.5, \"f\": true}}")
    )
})

test_that(".quote_plus() cifra como urllib.parse.quote_plus()", {
    expect_equal(.quote_plus(c("a b+c/d", "é~_.-")),
                 c("a+b%2Bc%2Fd", "%C3%A9~_.-"))
})

test_that("normalización de nombres en prensa y peinado", {
    expect_equal(.pp_norm("José Ñúñez-García, D'Ors"),
                 "jose nunez garcia d ors")
    expect_equal(.fp_apn("García&nbsp;Pérez , Ana"), "Ana García Pérez")
    expect_equal(.mun_norm("A Coruña (La Coruña)"), "a coruna la coruna")
})

test_that("detección de actos de los emisores (regla:emisor-mitin-v1)", {
    pub <- as.POSIXct("2026-11-20 10:00:00", tz = "UTC")
    d <- .em_detecta("Mitin mañana a las 19:30 h en Ourense", pub)
    expect_equal(format(d$inicio, "%Y-%m-%d %H:%M", tz = "Europe/Madrid"),
                 "2026-11-21 19:30")
    expect_equal(d$lugar, "Ourense")
    expect_false(d$directo)
    expect_null(.em_detecta("Rueda de prensa en Madrid a las 10:00", pub))
})
