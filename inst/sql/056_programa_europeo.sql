-- 056 · Dimensión europea de las promesas (propuesta de verdad, notas/propuestas_verdad/056_programa_europeo.md;
-- pedida por el usuario y aplicada por el principal, 2026-11-10). Ámbito del programa, eurodiputados por lista y votos del PE.
ALTER TABLE programa_electoral ADD COLUMN ambito TEXT NOT NULL DEFAULT 'general'
  CHECK (ambito IN ('general','europeo','autonomico'));
-- legislatura «PE-2024», «PE-1987»… (comentario en su línea: un comentario tras «;» juntaba dos sentencias; arreglado con 058)
CREATE TABLE IF NOT EXISTS eurodiputado_lista (            -- quién salió elegido por cada lista
  id TEXT PRIMARY KEY, programa_id TEXT NOT NULL REFERENCES programa_electoral(id),
  ente_id TEXT REFERENCES ente(id), nombre TEXT NOT NULL, mep_id TEXT, wikidata TEXT,
  desde TEXT, hasta TEXT, fuente TEXT NOT NULL,            -- BOE de proclamación o data.europarl.europa.eu
  creado_en TEXT NOT NULL, UNIQUE (programa_id, nombre));
CREATE TABLE IF NOT EXISTS pe_votacion (id TEXT PRIMARY KEY, fecha TEXT, titulo TEXT, procedimiento TEXT, celex TEXT,
  resultado TEXT, fuente_url TEXT);
CREATE TABLE IF NOT EXISTS pe_voto (votacion_id TEXT REFERENCES pe_votacion(id), mep_id TEXT, grupo TEXT, voto TEXT,
  PRIMARY KEY (votacion_id, mep_id));
