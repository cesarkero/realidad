-- =============================================================================
-- 001_nucleo.sql  —  Esquema núcleo: entes, fuentes, declaraciones, relaciones
--
-- SQL portable SQLite ↔ PostgreSQL:
--   - Tipos: solo TEXT, INTEGER, REAL. Fechas en ISO 8601 (TEXT, UTC).
--   - IDs TEXT (generados en R, ver nuevo_id()).
--   - Sin triggers ni extensiones: la auditoría se escribe desde R
--     (tabla historial) y la regla candidata → verificada la aplican las
--     funciones de R hasta que existan roles reales en PostgreSQL.
--   - Cada sentencia termina en ";" a final de línea (db_migrar() parte por ahí).
-- =============================================================================

-- --- Entes: personas, partidos, empresas, instituciones, medios, obras -------
CREATE TABLE ente (
    id            TEXT PRIMARY KEY,
    tipo          TEXT NOT NULL CHECK (tipo IN ('persona', 'partido', 'empresa',
                       'institucion', 'grupo_parlamentario', 'medio', 'obra',
                       'otro')),
    nombre        TEXT NOT NULL,
    wikidata_qid  TEXT UNIQUE,
    descripcion   TEXT,
    es_ejemplo    INTEGER NOT NULL DEFAULT 0,
    creado_por    TEXT NOT NULL,
    creado_en     TEXT NOT NULL
);

CREATE TABLE ente_alias (
    ente_id  TEXT NOT NULL REFERENCES ente(id),
    alias    TEXT NOT NULL,
    PRIMARY KEY (ente_id, alias)
);

-- --- Temas: códigos CAP (Comparative Agendas Project) + temas libres ---------
CREATE TABLE tema (
    id          TEXT PRIMARY KEY,
    nombre      TEXT NOT NULL,
    codigo_cap  TEXT,
    padre_id    TEXT REFERENCES tema(id)
);

-- --- Fuentes primarias ------------------------------------------------------
-- descubierto_via: cómo se llegó a la fuente (p.ej. 'maldita:<url>',
-- 'rss:<canal>', 'manual'). El contenido de terceros no se copia: solo
-- se sigue su enlace hasta el original.
CREATE TABLE fuente (
    id                 TEXT PRIMARY KEY,
    tipo               TEXT NOT NULL CHECK (tipo IN ('video', 'audio', 'texto',
                            'documento_oficial', 'publicacion_red')),
    titulo             TEXT,
    medio_id           TEXT REFERENCES ente(id),
    url_original       TEXT NOT NULL UNIQUE,
    fecha_publicacion  TEXT,
    fecha_captura      TEXT,
    sha256             TEXT,
    ruta_archivo       TEXT,
    url_wayback        TEXT,
    descubierto_via    TEXT NOT NULL,
    licencia           TEXT,
    notas              TEXT,
    es_ejemplo         INTEGER NOT NULL DEFAULT 0,
    creado_por         TEXT NOT NULL,
    creado_en          TEXT NOT NULL
);

-- Vínculos con vigencia temporal (p.ej. persona miembro_de partido 2015–2019).
-- La fuente que lo acredita es opcional pero recomendable.
CREATE TABLE ente_vinculo (
    id           TEXT PRIMARY KEY,
    ente_a       TEXT NOT NULL REFERENCES ente(id),
    ente_b       TEXT NOT NULL REFERENCES ente(id),
    tipo         TEXT NOT NULL,
    desde        TEXT,
    hasta        TEXT,
    fuente_id    TEXT REFERENCES fuente(id),
    creado_por   TEXT NOT NULL,
    creado_en    TEXT NOT NULL
);

-- --- Declaraciones: quién dijo qué, en qué fuente y en qué punto ------------
-- Localización dentro de la fuente: t_inicio/t_fin (segundos) para
-- audio/vídeo, pagina para documentos.
-- estado: todo entra como 'candidata'; solo verificar_declaracion() la
-- pasa a 'verificada' (y exige verificado_por).
CREATE TABLE declaracion (
    id              TEXT PRIMARY KEY,
    fuente_id       TEXT NOT NULL REFERENCES fuente(id),
    hablante_id     TEXT NOT NULL REFERENCES ente(id),
    t_inicio        REAL,
    t_fin           REAL,
    pagina          INTEGER,
    texto_literal   TEXT NOT NULL,
    origen_texto    TEXT NOT NULL CHECK (origen_texto IN ('manual', 'whisper',
                         'subtitulos', 'documento')),
    estado          TEXT NOT NULL DEFAULT 'candidata' CHECK (estado IN
                         ('candidata', 'verificada', 'descartada')),
    verificado_por  TEXT,
    verificado_en   TEXT,
    creado_por      TEXT NOT NULL,
    creado_en       TEXT NOT NULL,
    CHECK (estado <> 'verificada' OR verificado_por IS NOT NULL),
    CHECK (t_fin IS NULL OR t_inicio IS NULL OR t_fin >= t_inicio)
);

CREATE TABLE declaracion_tema (
    declaracion_id  TEXT NOT NULL REFERENCES declaracion(id),
    tema_id         TEXT NOT NULL REFERENCES tema(id),
    PRIMARY KEY (declaracion_id, tema_id)
);

-- OPINIÓN: la declaración trata SOBRE otro ente (persona, obra, partido...).
CREATE TABLE declaracion_sobre (
    declaracion_id  TEXT NOT NULL REFERENCES declaracion(id),
    ente_id         TEXT NOT NULL REFERENCES ente(id),
    PRIMARY KEY (declaracion_id, ente_id)
);

-- --- Promesas (VERDAD) -------------------------------------------------------
-- Una promesa es una declaración con plazo y estado de cumplimiento.
-- La evidencia del estado son relaciones (tipo cumplimiento/incumplimiento).
CREATE TABLE promesa (
    id              TEXT PRIMARY KEY,
    declaracion_id  TEXT NOT NULL UNIQUE REFERENCES declaracion(id),
    plazo           TEXT,
    estado          TEXT NOT NULL DEFAULT 'sin_evaluar' CHECK (estado IN
                         ('sin_evaluar', 'en_curso', 'paralizada', 'cumplida',
                          'parcial', 'incumplida')),
    actualizado_en  TEXT NOT NULL
);

-- --- Relaciones entre declaraciones o con hechos documentados ---------------
-- a ↔ b (dos declaraciones) o a ↔ fuente_hecho (p.ej. BOE que contradice).
-- descripcion: neutra, sin adjetivos; la relación también se verifica.
CREATE TABLE relacion (
    id               TEXT PRIMARY KEY,
    tipo             TEXT NOT NULL CHECK (tipo IN ('contradiccion',
                          'incumplimiento', 'cumplimiento', 'rectificacion')),
    declaracion_a    TEXT NOT NULL REFERENCES declaracion(id),
    declaracion_b    TEXT REFERENCES declaracion(id),
    fuente_hecho_id  TEXT REFERENCES fuente(id),
    descripcion      TEXT NOT NULL,
    estado           TEXT NOT NULL DEFAULT 'candidata' CHECK (estado IN
                          ('candidata', 'verificada', 'descartada')),
    verificado_por   TEXT,
    verificado_en    TEXT,
    creado_por       TEXT NOT NULL,
    creado_en        TEXT NOT NULL,
    CHECK (declaracion_b IS NOT NULL OR fuente_hecho_id IS NOT NULL),
    CHECK (estado <> 'verificada' OR verificado_por IS NOT NULL)
);

-- --- Auditoría --------------------------------------------------------------
-- Escrita por las funciones de R en cada alta/cambio. datos: JSON del registro.
CREATE TABLE historial (
    id           TEXT PRIMARY KEY,
    tabla        TEXT NOT NULL,
    registro_id  TEXT NOT NULL,
    accion       TEXT NOT NULL,
    datos        TEXT,
    usuario      TEXT NOT NULL,
    momento      TEXT NOT NULL
);

CREATE INDEX idx_declaracion_hablante ON declaracion(hablante_id);
CREATE INDEX idx_declaracion_fuente   ON declaracion(fuente_id);
CREATE INDEX idx_declaracion_estado   ON declaracion(estado);
CREATE INDEX idx_relacion_a           ON relacion(declaracion_a);
CREATE INDEX idx_historial_registro   ON historial(tabla, registro_id);

-- --- Vistas públicas: lo único que se exporta a la web ----------------------
-- Solo declaraciones verificadas; relaciones verificadas cuyas dos
-- declaraciones también lo estén.
CREATE VIEW v_publico_declaracion AS
SELECT d.id, d.texto_literal, d.t_inicio, d.t_fin, d.pagina,
       d.verificado_en,
       e.id AS hablante_id, e.nombre AS hablante, e.tipo AS hablante_tipo,
       f.id AS fuente_id, f.tipo AS fuente_tipo, f.titulo AS fuente_titulo,
       f.url_original, f.url_wayback, f.fecha_publicacion,
       d.creado_en
FROM declaracion d
JOIN ente e   ON e.id = d.hablante_id
JOIN fuente f ON f.id = d.fuente_id
WHERE d.estado = 'verificada';

CREATE VIEW v_publico_relacion AS
SELECT r.id, r.tipo, r.descripcion, r.declaracion_a, r.declaracion_b,
       r.fuente_hecho_id, r.verificado_en
FROM relacion r
JOIN declaracion da ON da.id = r.declaracion_a
LEFT JOIN declaracion db ON db.id = r.declaracion_b
WHERE r.estado = 'verificada'
  AND da.estado = 'verificada'
  AND (r.declaracion_b IS NULL OR db.estado = 'verificada');
