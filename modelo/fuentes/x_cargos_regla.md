# Regla `regla:x-cargos-v1` (2026-12-01)

Qué cuentas de X se leen por API para dar declaraciones propias a AHORA.

1. **Quién entra en la lista** (`x_cargos.csv`), por rango público de cargo:
   nivel 1 presidente del Gobierno; 2 vicepresidentes y líder de la
   oposición; 3 ministros; 4 líderes y portavoces de partidos con grupo
   parlamentario. Dentro de cada nivel, por orden de la columna `rango`.
   Los cargos de la lista los puso `asistente:claude`, sin verificar; hay que
   contrastarlos con la Moncloa y el Congreso cuando cambie el Gobierno.
2. **Qué cuenta se lee:** solo la de la base (`canal`, plataforma `x`) con
   `estado = 'activo'`, `propio = 1`, `comprobado_via` no vacío, ente asociado
   y el mismo nombre de usuario que la lista. Una cuenta «pendiente» no se lee.
3. **Corte:** de las que cumplen, las 20 primeras por `rango`.
4. **Qué se pide:** originales y citas (sin retuits ni respuestas), con
   `start_time` desde la última publicación guardada del canal; la primera
   vez, los últimos 3 días como mucho.
5. **Gasto:** subtope propio de 3 USD al mes de facturación (desde el día
   15), anotado en `fuentes/REDES/x/cargos_gasto.csv`; se para antes de
   superarlo y antes de superar el tope global de 5 USD de `R/x_api.R`
   (2026-12-05, usuario; antes 12 y 22).
6. **Autoría:** lo guarda `regla:x-cargos-v1`; las publicaciones son texto
   literal de la cuenta, archivado con sha256 en `fuentes/REDES/x/`.
