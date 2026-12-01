-- =============================================================================
-- 025_promesas.sql  —  Promesas detectadas por reglas y hechos para comprobarlas
--
-- boe_disposicion        índice local del BOE (secciones I y III): título,
--                        rango y fecha de cada disposición, de los sumarios
--                        diarios archivados con su sha256
-- iniciativa_legislativa proyectos y proposiciones de ley del Congreso (datos
--                        abiertos): objeto, autor, fecha de presentación y
--                        resultado
-- promesa_candidata      cada frase con un compromiso en primera persona o del
--                        Gobierno («vamos a aprobar», «presentaremos»), de
--                        cualquier hablante, con su objeto y su plazo. Se
--                        recogen todas; solo las determinadas se publican.
--
-- promesa_candidata.estado:
--   pendiente       aún no se puede comprobar (plazo abierto o sin plazo)
--   cumplida        hay un hecho oficial que la cumple (BOE o Congreso)
--   en_curso        el proyecto está presentado en el Congreso, sin aprobar
--   vencida         plazo explícito vencido sin hecho oficial que la cumpla
--   indeterminada   no se puede comprobar con reglas (ver motivo)
-- =============================================================================

CREATE TABLE boe_disposicion (
    identificador  TEXT PRIMARY KEY,
    fecha          TEXT NOT NULL,
    seccion        TEXT,
    departamento   TEXT,
    rango          TEXT,
    titulo         TEXT NOT NULL,
    url_html       TEXT,
    url_pdf        TEXT
);
CREATE INDEX idx_boe_fecha ON boe_disposicion(fecha);

CREATE TABLE boe_sumario_dia (
    fecha        TEXT PRIMARY KEY,
    ruta         TEXT,
    sha256       TEXT,
    n            INTEGER NOT NULL,
    descargado_en TEXT NOT NULL
);

CREATE TABLE iniciativa_legislativa (
    num_expediente      TEXT PRIMARY KEY,
    legislatura         TEXT,
    tipo                TEXT,
    objeto              TEXT NOT NULL,
    autor               TEXT,
    fecha_presentacion  TEXT,
    resultado           TEXT,
    situacion           TEXT,
    fuente_url          TEXT,
    sha256              TEXT,
    actualizado_en      TEXT NOT NULL
);

CREATE TABLE promesa_candidata (
    id                 TEXT PRIMARY KEY,
    origen             TEXT NOT NULL CHECK (origen IN ('intervencion', 'moncloa')),
    intervencion_id    TEXT REFERENCES intervencion(id),
    transcripcion_id   TEXT REFERENCES transcripcion_oficial(id),
    turno              INTEGER,
    hablante_id        TEXT REFERENCES ente(id),
    hablante_literal   TEXT,
    cargo              TEXT,
    gobierno           INTEGER NOT NULL DEFAULT 0,
    fecha              TEXT NOT NULL,
    frase              TEXT NOT NULL,
    regla              TEXT NOT NULL,
    objeto_tipo        TEXT,
    objeto_texto       TEXT,
    plazo              TEXT,
    plazo_literal      TEXT,
    estado             TEXT NOT NULL DEFAULT 'pendiente' CHECK (estado IN
                            ('pendiente', 'cumplida', 'en_curso', 'vencida', 'indeterminada')),
    motivo             TEXT,
    evidencia_tipo     TEXT,
    evidencia_id       TEXT,
    evidencia_titulo   TEXT,
    evidencia_fecha    TEXT,
    evidencia_url      TEXT,
    version_reglas     TEXT NOT NULL,
    comprobado_en      TEXT,
    declaracion_id     TEXT REFERENCES declaracion(id),
    creado_en          TEXT NOT NULL,
    UNIQUE (origen, intervencion_id, transcripcion_id, turno, frase)
);
CREATE INDEX idx_promesa_c_hablante ON promesa_candidata(hablante_id);
CREATE INDEX idx_promesa_c_estado   ON promesa_candidata(estado, gobierno);
