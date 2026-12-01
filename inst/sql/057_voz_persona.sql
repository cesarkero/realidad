-- 057 · Nombre de cada voz diarizada (propuesta de hechos, notas/propuestas_hechos/057_voz_persona.md; aplicada por el principal, 2026-11-10).
CREATE TABLE IF NOT EXISTS voz_persona (
  id               TEXT PRIMARY KEY,                    -- 'vzp_' + hash(transcripcion_id, hablante_local, desde, regla)
  transcripcion_id TEXT NOT NULL REFERENCES transcripcion(id),
  hablante_local   TEXT NOT NULL,                       -- 'SPEAKER_07' (la «voz N» es su orden de aparición)
  desde            REAL,                                -- NULL = toda la transcripción; si no, ventana (tramo de entrevista)
  hasta            REAL,
  ente_id          TEXT REFERENCES ente(id),            -- NULL si la persona no tiene ficha
  nombre           TEXT NOT NULL,                       -- nombre tal cual lo dice la fuente (o el de la ficha)
  calidad          TEXT NOT NULL CHECK (calidad IN ('ficha','habitual','habitual_pila','sin_ficha','homonimo')),
  regla            TEXT NOT NULL,                       -- 'regla:voz-v1:saludo-mutuo+soy'
  confianza        TEXT NOT NULL CHECK (confianza IN ('alta','media','baja')),
  aplicada         INTEGER NOT NULL DEFAULT 1,          -- 0 = candidata (no se muestra)
  evidencia        TEXT NOT NULL,                       -- [segundo, voz] texto que la justifica
  creado_por       TEXT NOT NULL,                       -- 'regla:voz-v1' (o 'asistente:claude' si hay juicio)
  creado_en        TEXT NOT NULL,
  verificado_por   TEXT, verificado_en TEXT,            -- persona: solo ella rellena esto
  UNIQUE (transcripcion_id, hablante_local, desde, hasta, nombre));
CREATE INDEX IF NOT EXISTS ix_voz_persona_tr ON voz_persona(transcripcion_id, hablante_local);
