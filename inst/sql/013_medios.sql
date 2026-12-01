-- =============================================================================
-- 013_medios.sql  —  Medios, redes y canales propios: canales y piezas
--
-- canal: un canal concreto de un origen (canal de YouTube de un partido,
--   podcast de un programa de radio, cuenta de X...). Fuente de verdad:
--   modelo/medios/canales.csv (versionado); se vuelca con canales_sincronizar().
--   propio = 1: es un medio propio del ente (su canal, su web, su cuenta), así
--   que lo publicado ahí es del ente aunque no se vea quién habla.
--   comprobado_via: dónde se comprobó que el canal es oficial (p.ej. la web
--   del partido que enlaza al canal). estado 'pendiente' = sin comprobar: se
--   usa para descubrir pero no se captura nada de él.
--
-- pieza: un elemento descubierto en un canal (vídeo, episodio, publicación),
--   solo con los metadatos del propio canal. Es una cola de trabajo, no una
--   fuente: pasa a `fuente` cuando se captura y archiva (fuente_id).
--   tipo_pieza se asigna con reglas deterministas sobre el título
--   (modelo/medios/tipo_pieza.csv). Nada de esto se publica.
--
-- pieza_ente: entes mencionados en título o descripción, por coincidencia
--   exacta de nombre (claves en medios_claves()). Sirve para priorizar qué
--   capturar; quién habla y qué dice se decide al transcribir y verificar.
-- =============================================================================

CREATE TABLE canal (
    id              TEXT PRIMARY KEY,
    plataforma      TEXT NOT NULL CHECK (plataforma IN ('youtube', 'podcast',
                         'rss', 'x', 'bluesky', 'mastodon', 'web')),
    nombre          TEXT NOT NULL,
    url             TEXT NOT NULL,
    url_feed        TEXT,
    origen_id       TEXT REFERENCES origen(id),
    ente_id         TEXT REFERENCES ente(id),
    propio          INTEGER NOT NULL DEFAULT 0 CHECK (propio IN (0, 1)),
    comprobado_via  TEXT,
    estado          TEXT NOT NULL CHECK (estado IN ('activo', 'pendiente', 'baja')),
    notas           TEXT,
    sincronizado_en TEXT NOT NULL,
    CHECK (estado <> 'activo' OR comprobado_via IS NOT NULL)
);

CREATE TABLE pieza (
    id              TEXT PRIMARY KEY,
    canal_id        TEXT NOT NULL REFERENCES canal(id),
    url             TEXT NOT NULL UNIQUE,
    url_media       TEXT,
    titulo          TEXT,
    descripcion     TEXT,
    publicado_en    TEXT,
    duracion_s      INTEGER,
    tipo_pieza      TEXT,
    regla_tipo      TEXT,
    estado          TEXT NOT NULL DEFAULT 'pendiente' CHECK (estado IN
                         ('pendiente', 'capturar', 'capturada', 'descartada')),
    fuente_id       TEXT REFERENCES fuente(id),
    descubierto_en  TEXT NOT NULL,
    revisado_por    TEXT,
    revisado_en     TEXT
);

CREATE INDEX idx_pieza_canal  ON pieza(canal_id);
CREATE INDEX idx_pieza_estado ON pieza(estado);
CREATE INDEX idx_pieza_fecha  ON pieza(publicado_en);

CREATE TABLE pieza_ente (
    pieza_id  TEXT NOT NULL REFERENCES pieza(id),
    ente_id   TEXT NOT NULL REFERENCES ente(id),
    campo     TEXT NOT NULL CHECK (campo IN ('titulo', 'descripcion')),
    clave     TEXT NOT NULL,
    PRIMARY KEY (pieza_id, ente_id)
);

CREATE INDEX idx_pieza_ente_ente ON pieza_ente(ente_id);
