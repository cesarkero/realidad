-- =============================================================================
-- 015_publicaciones.sql  —  Publicaciones en redes (Bluesky; X y Mastodon igual)
--
-- publicacion: una publicación de una cuenta de `canal` (plataforma bluesky,
--   x o mastodon), tal y como la devuelve la API de la red. El texto es
--   literal de la API: lo escribió la cuenta, no es transcripción ni modelo.
--   tipo: original, respuesta, cita o republicacion. En una republicación el
--   texto es de OTRA cuenta (autor_red): sirve para BOT-LAB (quién amplifica
--   a quién), nunca como declaración de la cuenta que republica.
--   metricas: recuento público (respuestas, republicaciones, citas, me gusta)
--   en el momento metricas_en; cambia con el tiempo, es una foto.
--   El JSON bruto de cada lectura se archiva en data-raw/REDES/<canal>/ con
--   su sha256 (ruta_json, sha256_json): es la copia de seguridad.
--   fuente_id: se rellena cuando la publicación se promueve a `fuente`
--   (tipo publicacion_red, con Wayback) para citarla como declaración.
--
-- publicacion_ente: entes nombrados en el texto, por coincidencia exacta de
--   nombre (las mismas claves que pieza_ente). Solo para priorizar.
-- =============================================================================

CREATE TABLE publicacion (
    id              TEXT PRIMARY KEY,
    canal_id        TEXT NOT NULL REFERENCES canal(id),
    red             TEXT NOT NULL CHECK (red IN ('bluesky', 'x', 'mastodon')),
    uri_red         TEXT NOT NULL UNIQUE,
    url             TEXT NOT NULL,
    autor_red       TEXT NOT NULL,
    autor_nombre    TEXT,
    tipo            TEXT NOT NULL CHECK (tipo IN ('original', 'respuesta', 'cita', 'republicacion')),
    texto           TEXT,
    idioma          TEXT,
    publicado_en    TEXT,
    republicado_en  TEXT,
    responde_a      TEXT,
    cita_a          TEXT,
    enlace          TEXT,
    metricas        TEXT,
    metricas_en     TEXT,
    ruta_json       TEXT NOT NULL,
    sha256_json     TEXT NOT NULL,
    fuente_id       TEXT REFERENCES fuente(id),
    descubierto_en  TEXT NOT NULL
);

CREATE INDEX idx_publicacion_canal ON publicacion (canal_id, publicado_en);
CREATE INDEX idx_publicacion_autor ON publicacion (autor_red);

CREATE TABLE publicacion_ente (
    publicacion_id  TEXT NOT NULL REFERENCES publicacion(id),
    ente_id         TEXT NOT NULL REFERENCES ente(id),
    clave           TEXT NOT NULL,
    PRIMARY KEY (publicacion_id, ente_id)
);
