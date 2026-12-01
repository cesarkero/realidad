-- 058 · Crea eurodiputado_lista, que la 056 no llegó a crear (un comentario tras «;» juntó dos sentencias
-- y SQLite solo ejecutó la primera). Principal, 2026-11-10.
CREATE TABLE IF NOT EXISTS eurodiputado_lista (
  id TEXT PRIMARY KEY, programa_id TEXT NOT NULL REFERENCES programa_electoral(id),
  ente_id TEXT REFERENCES ente(id), nombre TEXT NOT NULL, mep_id TEXT, wikidata TEXT,
  desde TEXT, hasta TEXT, fuente TEXT NOT NULL,
  creado_en TEXT NOT NULL, UNIQUE (programa_id, nombre));
