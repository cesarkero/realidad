-- =============================================================================
-- 018_transcripcion_oficial.sql  —  Transcripciones oficiales y su cotejo
--
-- transcripcion_oficial: texto publicado por la propia institución (por ahora
--   La Moncloa: ruedas de prensa tras el Consejo de Ministros). La Moncloa
--   avisa de que es «transcripción editada por la Secretaría de Estado de
--   Comunicación». Página HTML archivada con sha256. video_pagina / video_m3u8:
--   el vídeo del mismo acto en el servidor de La Moncloa (no YouTube), si se
--   encuentra.
--
-- transcripcion_oficial_turno: cada intervención tal y como la publica, con su
--   hablante literal («Portavoz», «Belén Carreño (El País)»…).
--
-- cotejo_transcripcion: experimento de fiabilidad. La misma intervención
--   transcrita en local (Whisper) y alineada palabra a palabra con la oficial.
--   iguales/sustituidas: palabras que coinciden o cambian; solo_oficial: están
--   en lo publicado y no en lo transcrito del audio; solo_audio: se oyen (según
--   Whisper) y no están en lo publicado. El detalle (tramos, segundos) va en el
--   JSON archivado.
-- =============================================================================

CREATE TABLE transcripcion_oficial (
    id              TEXT PRIMARY KEY,
    origen_id       TEXT NOT NULL,
    tipo            TEXT NOT NULL,
    url             TEXT NOT NULL UNIQUE,
    titulo          TEXT,
    fecha           TEXT NOT NULL,
    ruta_html       TEXT NOT NULL,
    sha256_html     TEXT NOT NULL,
    palabras        INTEGER,
    video_pagina    TEXT,
    video_m3u8      TEXT,
    descubierto_en  TEXT NOT NULL
);

CREATE INDEX idx_transcripcion_oficial_fecha ON transcripcion_oficial (fecha);

CREATE TABLE transcripcion_oficial_turno (
    transcripcion_oficial_id TEXT NOT NULL REFERENCES transcripcion_oficial(id),
    n               INTEGER NOT NULL,
    hablante        TEXT,
    texto           TEXT NOT NULL,
    PRIMARY KEY (transcripcion_oficial_id, n)
);

CREATE TABLE cotejo_transcripcion (
    id              TEXT PRIMARY KEY,
    oficial_id      TEXT NOT NULL REFERENCES transcripcion_oficial(id),
    modelo          TEXT NOT NULL,
    ruta_audio      TEXT NOT NULL,
    sha256_audio    TEXT NOT NULL,
    ruta_auto       TEXT NOT NULL,
    sha256_auto     TEXT NOT NULL,
    palabras_oficial INTEGER NOT NULL,
    palabras_auto   INTEGER NOT NULL,
    iguales         INTEGER NOT NULL,
    sustituidas     INTEGER NOT NULL,
    solo_oficial    INTEGER NOT NULL,
    solo_audio      INTEGER NOT NULL,
    ruta_json       TEXT NOT NULL,
    sha256_json     TEXT NOT NULL,
    hecho_en        TEXT NOT NULL,
    UNIQUE (oficial_id, modelo)
);
