-- =============================================================================
-- 016_botlab_youtube.sql  —  BOT-LAB: comentarios de YouTube y perfiles
--
-- consulta_api: cada llamada a una API con cuota o coste (YouTube Data API,
--   X). Unidades de cuota o coste en USD, estado HTTP y el JSON bruto
--   archivado con sha256. Nunca guarda la clave. Con ella se lleva la cuenta
--   del gasto diario o mensual.
--
-- yt_video: vídeos elegidos para leer sus comentarios. `estrato` dice POR QUÉ
--   se eligió (muestra estratificada por canal, para no sesgar hacia lo
--   viral): mas_comentado, azar, pequeno (pocos comentarios) o busqueda
--   (descubierto fuera del catálogo con un término de HOY, en `termino`).
--   canal_id es NULL para los vídeos de fuera del catálogo.
--
-- yt_visita: cada lectura completa de los comentarios de un vídeo. Se hacen
--   dos visitas (al día y a la semana): lo que desaparece entre ellas es una
--   señal (borrado por el autor, por el canal o por YouTube).
--
-- yt_comentario: comentario o respuesta tal y como lo devuelve la API (texto
--   literal). visto_primero/visto_ultimo por visita; desaparecido_en cuando
--   una visita completa ya no lo encuentra.
--
-- perfil_red / perfil_foto: cuentas que comentan (autores) y su estado en el
--   tiempo. Se vuelve a mirar a los 30, 90 y 180 días: una cuenta cerrada
--   por la plataforma es una etiqueta independiente para medir el detector.
-- =============================================================================

CREATE TABLE consulta_api (
    id              TEXT PRIMARY KEY,
    red             TEXT NOT NULL CHECK (red IN ('youtube', 'x')),
    endpoint        TEXT NOT NULL,
    parametros      TEXT,
    unidades        REAL NOT NULL DEFAULT 0,
    coste_usd       REAL NOT NULL DEFAULT 0,
    estado_http     INTEGER,
    ruta_json       TEXT,
    sha256_json     TEXT,
    hecha_en        TEXT NOT NULL
);

CREATE INDEX idx_consulta_api ON consulta_api (red, hecha_en);

CREATE TABLE yt_video (
    id              TEXT PRIMARY KEY,
    canal_id        TEXT REFERENCES canal(id),
    canal_yt        TEXT NOT NULL,
    canal_nombre    TEXT,
    titulo          TEXT,
    publicado_en    TEXT,
    comentarios_n   INTEGER,
    vistas          INTEGER,
    me_gusta        INTEGER,
    estrato         TEXT NOT NULL CHECK (estrato IN ('mas_comentado', 'azar', 'pequeno', 'busqueda')),
    termino         TEXT,
    elegido_en      TEXT NOT NULL,
    reglas          TEXT NOT NULL
);

CREATE INDEX idx_yt_video_canal ON yt_video (canal_yt, publicado_en);

CREATE TABLE yt_visita (
    id              TEXT PRIMARY KEY,
    video_id        TEXT NOT NULL REFERENCES yt_video(id),
    n               INTEGER NOT NULL,
    hecha_en        TEXT NOT NULL,
    completa        INTEGER NOT NULL,
    comentarios     INTEGER NOT NULL,
    nuevos          INTEGER NOT NULL,
    desaparecidos   INTEGER NOT NULL
);

CREATE TABLE yt_comentario (
    id              TEXT PRIMARY KEY,
    video_id        TEXT NOT NULL REFERENCES yt_video(id),
    padre_id        TEXT,
    autor_yt        TEXT,
    autor_nombre    TEXT,
    texto           TEXT,
    publicado_en    TEXT,
    editado_en      TEXT,
    me_gusta        INTEGER,
    respuestas_n    INTEGER,
    visto_primero   TEXT NOT NULL,
    visto_ultimo    TEXT NOT NULL,
    desaparecido_en TEXT,
    ruta_json       TEXT NOT NULL,
    sha256_json     TEXT NOT NULL
);

CREATE INDEX idx_yt_comentario_video ON yt_comentario (video_id);
CREATE INDEX idx_yt_comentario_autor ON yt_comentario (autor_yt, publicado_en);

CREATE TABLE perfil_red (
    red             TEXT NOT NULL CHECK (red IN ('youtube', 'x', 'bluesky')),
    id_red          TEXT NOT NULL,
    nombre          TEXT,
    usuario         TEXT,
    alta            TEXT,
    descripcion     TEXT,
    foto_defecto    INTEGER,
    pais            TEXT,
    descubierto_en  TEXT NOT NULL,
    PRIMARY KEY (red, id_red)
);

CREATE TABLE perfil_foto (
    red             TEXT NOT NULL,
    id_red          TEXT NOT NULL,
    capturado_en    TEXT NOT NULL,
    estado          TEXT NOT NULL CHECK (estado IN ('activa', 'no_existe', 'suspendida')),
    seguidores      INTEGER,
    publicaciones   INTEGER,
    vistas          INTEGER,
    ruta_json       TEXT,
    sha256_json     TEXT,
    PRIMARY KEY (red, id_red, capturado_en)
);
