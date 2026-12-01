# Cómo contribuir

Gracias por querer mejorar realidad.eu. El proyecto es una hemeroteca de **fuentes primarias**: lo que dicen y hacen las personas públicas, los partidos y los medios, con su contraste. Repositorio: <https://github.com/cesarkero/realidad>.

## Lo que nunca va por una incidencia pública

**Retiradas, datos personales y derechos de protección de datos (RGPD)** van siempre por correo a **contacto@realidad.eu**, nunca por una incidencia (issue) ni una petición de cambio (pull request). Lo que se escribe en GitHub es público y no se puede borrar del todo. Lo mismo vale para los fallos de seguridad (ver `SECURITY.md`).

## Qué puedes proponer

- **Un dato erróneo** (una cifra, un cargo, una fecha, una transcripción): abre una incidencia con la plantilla «Dato erróneo» y **la fuente primaria** que lo corrige (boletín oficial, diario de sesiones, serie estadística, grabación original con minuto).
- **Un cambio de regla** en `modelo/`: abre una incidencia con la plantilla «Regla de modelo/» o, mejor, una petición de cambio que toque solo el CSV o TXT de la regla.
- **Un fallo de la web**: plantilla «Fallo de la web», con la página, el navegador y una captura si puedes.

## Reglas de fondo

1. **Solo fuentes primarias.** Cada dato tiene que poder llevarse a su original (documento oficial, grabación, serie estadística). Las noticias de prensa sirven como pista, no como fuente, salvo el contraste por prensa descrito en la metodología.
2. **Cifras siempre también en relativo.** Toda cifra absoluta o sumada (dinero, gasto, totales) se da también en euros constantes, por habitante o por persona en necesidad, como porcentaje del PIB o del presupuesto, con su tendencia, y distinguiendo lo presupuestado de lo ejecutado. Gastar más no es mejorar.
3. **Respeto a los servidores.** Un conector nuevo respeta `robots.txt`, deja pausas entre peticiones, usa el User-Agent `realidad-proyecto/0.1 (investigacion)` y nunca sortea un bloqueo, una protección anti-robots ni un muro de pago. Lo que no se puede automatizar se documenta como «solo a mano».
4. **Autoría en cada fila.** Lo que sale de una regla fija se firma `regla:<nombre>-vN`; lo que propone un modelo, `asistente:<modelo>`, y queda «sin verificar» hasta que lo revisa una persona. Si cambias lo que hace una regla, sube su versión (`-v2`, `-v3`…).
5. **Particulares, nunca con su nombre.** No se publican domicilios, teléfonos, correos ni datos de quien no es persona pública en su papel público.
6. **Local y abierto primero.** Para clasificar y contrastar se prefieren reglas públicas, léxicos y estadística frente a datos abiertos; un modelo externo solo para lo que no resuelve lo local, y lo que acierta se convierte en regla.

## Cómo es una regla de `modelo/`

- CSV en UTF-8, separado por comas, con cabecera; las líneas que empiezan por `#` al principio explican la regla (autoría, fecha, criterio).
- Una fila por caso, con una columna de nota o motivo que explique el porqué.
- Si la regla viene de una fuente de terceros, añade su procedencia y licencia en `modelo/PROCEDENCIA.md`.
- Las pruebas comprueban que cada CSV se lee y tiene cabecera: `Rscript -e 'devtools::test()'`.

## Estilo

- **Idioma: español**, en el código (nombres de funciones y variables), los comentarios, los textos de la web y los mensajes de commit. Frases cortas y claras.
- R primero; Python solo si no hay alternativa en R o la ganancia es grande.
- Código simple y revisable antes que rápido y opaco.
- Los estilos de la web viven en un solo archivo, `web/estilo/base.scss`; lo propio de cada pestaña va en su bloque al final.
- Los comentarios del código citan a veces notas internas (`notas/…`) que no se publican: no hace falta buscarlas.

## Antes de enviar una petición de cambio

- `Rscript -e 'devtools::test()'` sin fallos.
- Si tocas una página: `cd web && quarto render <pagina>.qmd` sin errores, y mira el resultado.
- No subas datos, bases de datos, claves ni archivos descargados: el `.gitignore` es una lista blanca y los deja fuera, pero revisa `git status` antes de confirmar.

Las contribuciones se publican con las licencias del proyecto: EUPL-1.2 para el código (`LICENSE`) y CC BY 4.0 para reglas y textos (`LICENSE-datos.md`).
