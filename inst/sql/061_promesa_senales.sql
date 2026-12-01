-- 061 · señales de cumplimiento por promesa y emparejamiento de oposición (propuesta de verdad, aplicada por el principal 2026-11-13)
CREATE TABLE promesa_senal (
    id              TEXT PRIMARY KEY,
    promesa_id      TEXT NOT NULL REFERENCES programa_promesa(id),
    senal           TEXT NOT NULL CHECK (senal IN ('a_boe','b_desarrollo','c_corpus','d_congreso','e_informes','f_externo')),
    voto            TEXT NOT NULL,          -- cumplida | aplicada | norma_probable | cumple | aprobada_sin_aplicar | incumple | sin_desarrollo_localizado ...
    peso            REAL,
    ref             TEXT,                   -- id BOE, «n a favor / m en contra», url…
    detalle         TEXT,
    version_reglas  TEXT NOT NULL,          -- regla:promesa-senales-v1
    creado_por      TEXT NOT NULL,          -- regla:promesa-senales-v1 (sin verificar)
    creado_en       TEXT NOT NULL
);
CREATE INDEX ix_promesa_senal_p ON promesa_senal(promesa_id);

CREATE TABLE promesa_estado_senales (
    promesa_id      TEXT PRIMARY KEY REFERENCES programa_promesa(id),
    estado          TEXT NOT NULL CHECK (estado IN ('cumplida','aprobada','aprobada_sin_aplicar','en_curso','incumplida_posible','sin_senal')),
    confianza       TEXT CHECK (confianza IN ('baja','media','alta')),   -- nº de fuentes independientes que coinciden: 1, 2, 3
    fuentes         TEXT,                   -- p. ej. 'ac'
    version_reglas  TEXT NOT NULL,          -- regla:promesa-combinar-v1
    creado_por      TEXT NOT NULL,
    creado_en       TEXT NOT NULL
);

CREATE TABLE programa_oposicion (
    id              TEXT PRIMARY KEY,
    promesa_id      TEXT NOT NULL REFERENCES programa_promesa(id),
    tipo            TEXT NOT NULL CHECK (tipo IN ('impulsada','voto_afin')),   -- solo «impulsada (posible)» se publica
    votacion_id     TEXT,
    cos             REAL, n_comun INTEGER,
    version_reglas  TEXT NOT NULL,          -- regla:promesa-oposicion-emb-v1
    creado_por      TEXT NOT NULL,
    creado_en       TEXT NOT NULL
);
