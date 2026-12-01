-- 043: segmentos de transcripción que no son lo que se dice en el programa (publicidad, cuñas, sintonías)
-- excluido: motivo («anuncio», «repetida») según modelo/hechos/publicidad.csv; NULL = cuenta
ALTER TABLE transcripcion_segmento ADD COLUMN excluido TEXT;
