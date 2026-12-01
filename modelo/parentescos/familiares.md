# regla:familiares-v1 (2026-11-16, usuario, ficha 17 opción A; asistente:claude lo aplica)

Aplicada en `parentescos_exportar()` (`R/parentescos.R`).

1. **Con nombre y QID** solo quien tiene vida pública propia: ficha en la base, político (Wikidata), rasgo documentado (empresario, dirigente, sindicalista, título) o artículo en alguna Wikipedia (`sitelinks` > 0 del extracto local de Wikidata).
2. **Sin nombre ni QID**: el resto. Aparece como nodo con solo su relación («hija», «cónyuge», «padre»…), con identificador opaco (`x1`…), sin referencias ni literal del vínculo y fuera del buscador. Incluye los vínculos del mismo sexo con un particular.
3. **Menores de 18 años** (`regla:menores-v1`) y los QID de `retirados.csv`: nunca.
4. **«Pareja» (P451)** solo si los dos son públicos y hay referencia.
5. **Lista «Grandes empresarios y política»:** quien no tiene relación con la política va solo en las cifras (`grandes_sin_relacion`), sin nombre.
