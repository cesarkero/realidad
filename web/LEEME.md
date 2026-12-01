# web/ · la web (Quarto)

- **Páginas:** `ahora.qmd` (AHORA), `dicen.qmd` (DICEN, y la vista de campaña con `?v=campana`), `hacen.qmd` (HACEN), `opinan.qmd` (OPINAN), `metapolitica.qmd` y sus subpáginas, `social-lab.qmd` (SOCIAL-LAB), `about.qmd`, `cuaderno.qmd` y `nota-*.qmd` (notas metodológicas).
- **Estilo:** un solo `estilo/base.scss` para toda la web, con un bloque propio por espacio al final.
- **Datos:** `datos/`, lo escriben los exportadores de `R/`; no se editan a mano.
- **Web generada:** `_site/`, con `quarto render`; no se edita. Solo se generan las páginas `.qmd` (`render` en `_quarto.yml`): un `.md` como este no sale como página; los `CREDITOS.md` de `img/` se publican tal cual.
- **No se sube:** `datos/candidatos.json`, intermedio del que salen los trozos de `datos/c/` (`publicar_minipc.sh`).
- **Direcciones antiguas:** `hoy.html`, `hechos.html`, `habla.html`… son redirecciones a los nombres actuales.
- **Comprobar un cambio:** `quarto render <pagina>.qmd` y una captura (ver `CLAUDE.md`).
