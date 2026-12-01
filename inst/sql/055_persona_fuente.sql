-- 055 · Fuentes por persona (propuesta del subagente fuentes; aprobada por el usuario y aplicada por el principal, 2026-11-10).
-- Pasa a base lo que hoy está en
-- web/datos/candidatos.json (R/fuentes_personas.R). Sin ella, todo se reconstruye desde las listas archivadas y data-raw/FUENTES/.
-- Una fila por (persona, fuente). `persona_ref` es `ent_<hex>` (ficha de VERDAD) o `cand_<hex>` (candidato sin ficha).
-- `estado`: 'regla' (cruce por regla, publicable) | 'posible' (no se publica) | 'asistente:claude' (sin verificar).
CREATE TABLE IF NOT EXISTS persona_fuente (
    id            INTEGER PRIMARY KEY,
    persona_ref   TEXT NOT NULL,
    nombre        TEXT NOT NULL,
    tipo          TEXT NOT NULL,          -- web | x | instagram | facebook | youtube | tiktok | perfil_oficial | wikidata | boletin | acta
    url           TEXT NOT NULL,
    origen        TEXT,                   -- p. ej. wikidata:Q123:P2002, parl_galicia
    regla         TEXT,                   -- regla:fuentes-wikidata-v1, regla:fuentes-sitio-v1...
    estado        TEXT NOT NULL DEFAULT 'posible',
    cargo         TEXT,
    institucion   TEXT,
    desde         TEXT,
    hasta         TEXT,
    captura       TEXT,                   -- fecha de captura o del volcado
    archivo       TEXT,                   -- ruta relativa en data-raw/FUENTES/
    sha256        TEXT,
    creado_por    TEXT NOT NULL DEFAULT 'regla:fuentes-v1',  -- regla:<nombre>-vN o asistente:claude; nunca a nombre del usuario
    creado_en     TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%SZ','now')),
    UNIQUE (persona_ref, tipo, url)
);
CREATE INDEX IF NOT EXISTS ix_persona_fuente_ref ON persona_fuente(persona_ref);
