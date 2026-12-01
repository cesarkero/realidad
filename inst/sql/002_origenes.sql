-- =============================================================================
-- 002_origenes.sql  —  Catálogo de orígenes de datos
--
-- Un origen es DE DÓNDE salen las fuentes (canal, institución, red, medio,
-- agregador, verificador...). Una fuente es UN elemento concreto (un vídeo,
-- un PDF, un post).
--
-- Fuente de verdad: modelo/origenes/origenes.csv (versionado en git).
-- Esta tabla se rellena con origenes_sincronizar(); no se edita a mano.
-- =============================================================================

CREATE TABLE origen (
    id               TEXT PRIMARY KEY,
    nombre           TEXT NOT NULL,
    url              TEXT,
    tipo             TEXT NOT NULL CHECK (tipo IN ('red_social', 'medio',
                          'institucion', 'partido', 'verificador', 'agregador',
                          'archivo', 'dataset', 'investigacion', 'herramienta')),
    plataforma       TEXT,
    -- primaria: de aquí salen declaraciones; descubridor: apunta a primarias;
    -- referencia: método o contexto; respaldo: copias de seguridad.
    rol              TEXT NOT NULL CHECK (rol IN ('primaria', 'descubridor',
                          'referencia', 'respaldo')),
    acceso           TEXT,
    requiere_clave   INTEGER,
    coste            TEXT,
    cuota            TEXT,
    terminos_url     TEXT,
    conector         TEXT,
    ente_id          TEXT REFERENCES ente(id),
    descripcion      TEXT,
    uso              TEXT,
    -- estado del origen en el mundo; integracion: su estado en este proyecto
    estado           TEXT NOT NULL CHECK (estado IN ('activo', 'congelado',
                          'historico', 'desconocido')),
    integracion      TEXT NOT NULL CHECK (integracion IN ('referencia',
                          'prevista', 'conectada', 'descartada')),
    comprobado_en    TEXT,
    referencias      TEXT,
    notas            TEXT,
    sincronizado_en  TEXT NOT NULL
);

CREATE TABLE origen_pestana (
    origen_id  TEXT NOT NULL REFERENCES origen(id),
    pestana    TEXT NOT NULL CHECK (pestana IN ('VERDAD', 'OPINION', 'AVATAR-LAB')),
    PRIMARY KEY (origen_id, pestana)
);

-- Cada fuente recuerda de qué origen sale y, si aplica, qué origen la descubrió.
ALTER TABLE fuente ADD COLUMN origen_id TEXT REFERENCES origen(id);
ALTER TABLE fuente ADD COLUMN descubierto_origen_id TEXT REFERENCES origen(id);
