-- =============================================================================
-- 021_titulos.sql  —  Verificación de títulos académicos con registros oficiales
--
-- Ver notas/plan_titulos.md y R/titulos.R. Todo sale de registros públicos
-- del Ministerio de Ciencia, Innovación y Universidades, con la respuesta
-- archivada (ruta y sha256) y reglas fijas. Nada es una conclusión: «no
-- encontrada» no quiere decir «falso».
--
-- titulo_teseo_consulta: una fila por persona que declara un doctorado (o
--   cursos de doctorado, o una plaza universitaria que lo exige) en su
--   biografía oficial. Dice qué se buscó en TESEO y qué salió:
--     encontrada     una tesis cuyo autor se llama, letra a letra (sin tildes
--                    ni guiones), como la persona: nombre y apellidos;
--     varias         dos tesis o más con ese mismo nombre: dos doctorados o
--                    un homónimo; hay que mirarlas;
--     solo_parcial   ninguna con el nombre exacto, alguna con los apellidos y
--                    un nombre parecido (inicial, nombre compuesto a medias);
--     no_encontrada  ninguna tesis con ese nombre en TESEO.
--   motivo: doctorado_declarado | plaza_universitaria | cursos_doctorado.
--   nota: contexto que explica una ausencia (universidad extranjera citada,
--   doctorado probablemente anterior a TESEO, un solo apellido...).
--
-- titulo_tesis: cada tesis de TESEO atribuida a una persona, con su ficha
--   pública (título, universidad, fecha de lectura, director, tribunal).
--   coincidencia: nombre_completo | parcial. Entra como 'candidata'.
--
-- titulo_ruct: cada máster o grado declarado en una universidad española,
--   comparado con el catálogo de títulos oficiales del RUCT:
--     coincide       un título oficial de esa universidad se llama así (las
--                    palabras de la denominación declarada están todas);
--     parecida       comparte al menos el 60 % de las palabras;
--     no_encontrada  ningún título oficial de esa universidad se parece. Un
--                    máster que no está en el RUCT suele ser un título propio
--                    (no oficial), que es legal y frecuente;
--     universidad_no_identificada  no se reconoce la universidad en el texto.
-- =============================================================================

CREATE TABLE titulo_teseo_consulta (
    ente_id         TEXT PRIMARY KEY REFERENCES ente(id),
    motivo          TEXT NOT NULL CHECK (motivo IN ('doctorado_declarado', 'plaza_universitaria', 'cursos_doctorado')),
    textos          TEXT NOT NULL,
    nombre_consulta TEXT NOT NULL,
    consultas       TEXT NOT NULL,
    resultados      INTEGER NOT NULL,
    resultado       TEXT NOT NULL CHECK (resultado IN ('encontrada', 'varias', 'solo_parcial', 'no_encontrada')),
    nota            TEXT,
    ruta_json       TEXT NOT NULL,
    sha256_json     TEXT NOT NULL,
    consultado_en   TEXT NOT NULL
);

CREATE TABLE titulo_tesis (
    id                   TEXT PRIMARY KEY,
    ente_id              TEXT NOT NULL REFERENCES ente(id),
    teseo_id             INTEGER NOT NULL,
    codigo               TEXT,
    coincidencia         TEXT NOT NULL CHECK (coincidencia IN ('nombre_completo', 'parcial')),
    autor_registro       TEXT NOT NULL,
    titulo               TEXT NOT NULL,
    universidad          TEXT,
    centro               TEXT,
    departamento         TEXT,
    programa             TEXT,
    fecha_lectura        TEXT,
    anio                 INTEGER,
    directores           TEXT,
    tribunal             TEXT,
    calificacion         TEXT,
    campo                TEXT,
    universidad_coincide INTEGER,
    edad_lectura         INTEGER,
    estado               TEXT NOT NULL DEFAULT 'candidata' CHECK (estado IN ('candidata', 'confirmada', 'descartada')),
    url                  TEXT NOT NULL,
    fuente_id            TEXT NOT NULL REFERENCES fuente(id),
    ruta_json            TEXT NOT NULL,
    sha256_json          TEXT NOT NULL,
    descubierto_en       TEXT NOT NULL,
    revisado_por         TEXT,
    revisado_en          TEXT,
    UNIQUE (ente_id, teseo_id)
);

CREATE INDEX idx_titulo_tesis_ente ON titulo_tesis (ente_id);

CREATE TABLE titulo_ruct (
    id                     TEXT PRIMARY KEY,
    ente_id                TEXT NOT NULL REFERENCES ente(id),
    texto_literal          TEXT NOT NULL,
    segmento               TEXT NOT NULL,
    nivel                  TEXT NOT NULL CHECK (nivel IN ('master', 'grado')),
    denominacion           TEXT NOT NULL,
    universidad_declarada  TEXT,
    codigo_universidad     TEXT,
    anio_declarado         INTEGER,
    resultado              TEXT NOT NULL CHECK (resultado IN ('coincide', 'parecida', 'no_encontrada',
                                                              'universidad_no_identificada')),
    parecido               REAL,
    ruct_codigo            TEXT,
    ruct_denominacion      TEXT,
    ruct_nivel             TEXT,
    ruct_estado            TEXT,
    fecha_verificacion     TEXT,
    fecha_autorizacion     TEXT,
    fecha_boe              TEXT,
    fecha_extincion        TEXT,
    creditos               TEXT,
    centros                TEXT,
    anterior_al_registro   INTEGER,
    url                    TEXT,
    fuente_id              TEXT REFERENCES fuente(id),
    ruta_html              TEXT,
    sha256_html            TEXT,
    consultado_en          TEXT NOT NULL,
    UNIQUE (ente_id, segmento)
);

CREATE INDEX idx_titulo_ruct_ente ON titulo_ruct (ente_id);
