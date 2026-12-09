# fuentes/CERTIFICADOS/

Certificados **intermedios públicos** que algunos servidores oficiales no
envían en su cadena TLS. Sin ellos, curl y httr2 fallan con «unable to get
local issuer certificate» aunque el certificado del servidor sea correcto
(los navegadores lo resuelven solos descargándolo).

Aquí **nunca se desactiva la verificación**: `ca_almacen()`
(`R/certificados.R`) construye un almacén que es el del sistema **más** estos
intermedios, y cada uno está firmado por una raíz que ya viene con el
sistema, así que la comprobación es la de siempre.

| Archivo | Para | Emisor | De dónde sale |
|---|---|---|---|
| `fnmt_ac_componentes.pem` | `www.ine.es` (INE) | AC RAIZ FNMT-RCM | `http://www.cert.fnmt.es/certs/ACCOMP.crt`, la URL que el propio certificado del INE indica en «CA Issuers» (2026-12-05) |

Para añadir otro: `openssl s_client -connect <host>:443 -servername <host>`
da el aviso; la URL del intermedio está en «Authority Information Access ·
CA Issuers» del certificado del servidor. Se descarga, se pasa a PEM
(`openssl x509 -inform DER -in x.crt -out x.pem`) y se comprueba que su
emisor es una raíz conocida.
