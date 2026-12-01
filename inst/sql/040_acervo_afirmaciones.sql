-- =============================================================================
-- 040_acervo_afirmaciones.sql  —  Acervo de fuentes citadas y afirmaciones
--
-- acervo_cita       cada vez que alguien cita un informe, una estadística o un
--                   organismo como fuente de un dato («tengo los contratos
--                   firmados de Incasòl», «el Banco de España calcula…»), en
--                   una entrevista, un Diario de Sesiones o un comentario. Se
--                   detecta con reglas (modelo/acervo/organismos.csv).
-- acervo_documento  el documento o la serie de ese organismo, descargado y
--                   archivado una vez (fuente con sha256), para contrastar
--                   esa y cualquier otra afirmación.
-- afirmacion        frase literal con un dato, una predicción o un mensaje
--                   político (modelo/afirmaciones/*.csv). tipo:
--     dato        afirma un hecho o una cifra comprobable
--     prediccion  lo que pasará si… (no se puede comprobar hoy)
--     mensaje     mensaje político: frase con carga retórica («alfombra
--                 roja a la especulación», «pelotazo del siglo»). Se
--                 guarda con sus marcas y, si lo tiene, su núcleo de hecho
--                 comprobable (cifras, quién, qué)
--   estado del contraste: pendiente · coincide · no_coincide · otra_magnitud
--   (la cifra existe pero mide otra cosa) · sin_dato_oficial · no_comprobable
-- =============================================================================

CREATE TABLE acervo_documento (
    id            TEXT PRIMARY KEY,
    organismo     TEXT NOT NULL,
    titulo        TEXT NOT NULL,
    serie         TEXT,
    url           TEXT NOT NULL UNIQUE,
    tipo_fuente   TEXT NOT NULL CHECK (tipo_fuente IN ('oficial', 'estudio', 'privada')),
    fuente_id     TEXT REFERENCES fuente(id),
    notas         TEXT,
    creado_por    TEXT NOT NULL,
    creado_en     TEXT NOT NULL
);

CREATE TABLE acervo_cita (
    id              TEXT PRIMARY KEY,
    organismo       TEXT NOT NULL,
    documento_id    TEXT REFERENCES acervo_documento(id),
    origen_tipo     TEXT NOT NULL CHECK (origen_tipo IN ('transcripcion', 'intervencion', 'comentario_yt', 'publicacion')),
    origen_id       TEXT NOT NULL,
    fuente_id       TEXT REFERENCES fuente(id),
    quien_ente_id   TEXT REFERENCES ente(id),
    quien_literal   TEXT,
    t_inicio        REAL,
    literal         TEXT NOT NULL,
    version_reglas  TEXT NOT NULL,
    creado_en       TEXT NOT NULL,
    UNIQUE (origen_tipo, origen_id, organismo, literal)
);
CREATE INDEX idx_acervo_cita_org ON acervo_cita(organismo);

CREATE TABLE afirmacion (
    id              TEXT PRIMARY KEY,
    origen_tipo     TEXT NOT NULL CHECK (origen_tipo IN ('transcripcion', 'intervencion', 'comentario_yt', 'publicacion')),
    origen_id       TEXT NOT NULL,
    fuente_id       TEXT REFERENCES fuente(id),
    quien_ente_id   TEXT REFERENCES ente(id),
    quien_literal   TEXT,
    t_inicio        REAL,
    literal         TEXT NOT NULL,
    tipo            TEXT NOT NULL CHECK (tipo IN ('dato', 'prediccion', 'mensaje')),
    cifras          TEXT,          -- números citados, «13 fondos; 100.000 viviendas»
    marcas          TEXT,          -- marcas retóricas o de predicción halladas
    nucleo          TEXT,          -- en un mensaje, la parte de hecho comprobable
    estado          TEXT NOT NULL DEFAULT 'pendiente' CHECK (estado IN ('pendiente', 'coincide', 'no_coincide',
                        'otra_magnitud', 'sin_dato_oficial', 'no_comprobable')),
    documento_id    TEXT REFERENCES acervo_documento(id),
    nota_contraste  TEXT,
    version_reglas  TEXT NOT NULL,
    creado_en       TEXT NOT NULL,
    UNIQUE (origen_tipo, origen_id, literal)
);
CREATE INDEX idx_afirmacion_quien ON afirmacion(quien_ente_id);
