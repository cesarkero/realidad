## Notas de método

**Acceso a datos de plataformas (DSA, artículo 40):**
- **Norma:** el acto delegado 2025/2050 está en vigor desde el 29 de octubre de 2025 ([Arcom](https://www.arcom.fr/en/procedures-approving-researchers-access-platform-data)).
- **Vías de acceso:** datos públicos (artículo 40.12) y datos no públicos para investigadores acreditados ante el coordinador nacional de servicios digitales (artículo 40.4).
- **Condiciones:** solo para estudiar riesgos sistémicos, con obligación de publicar los resultados en abierto.
- **Cumplimiento:** desigual por parte de las plataformas en 2026 ([UvA](https://pure.uva.nl/ws/files/296064470/Data_Access_for_Researchers_under_the_Digital_Services_Act.pdf), [OpenMined](https://openmined.org/?p=8937), [Global Partners Digital](https://www.gp-digital.org/publication/data-access-for-researchers-within-digital-platforms-unpacking-the-human-rights-implications-practical-opportunities-and-challenges-for-the-global-majority/)).

**Advertencia de método:** en 2022 YouTube asignó handles automáticos con el formato `@nombreapellidoNNNN` a millones de usuarios reales. Ese patrón por sí solo no indica que una cuenta sea falsa. Solo pesa combinado con otras señales.

### Herramientas y equipos {#herramientas}

- **Transcripción:** Whisper large-v3-turbo (faster-whisper), en dos GPU propias. Las correcciones de oído se aplican al publicar (`modelo/transcripcion/correcciones.csv`).
- **Voces:** pyannote `speaker-diarization-community-1`; cada voz queda como «voz N» hasta que una regla o una persona la atribuye.
- **OCR:** tesseract, para declaraciones de bienes y boletines antiguos.
- **Parecido de sentido:** embeddings multilingual-e5, en local.
- **Modelo de lenguaje local:** qwen3:8b (Ollama), para proponer la magnitud de las cifras y apartar datos sin serie oficial; sin verificar.
- **API de Anthropic:** solo con datos ya públicos y sin datos de contacto; pilotos de clasificación (Sonnet) y la postura de SOCIAL-LAB (Opus). Cada uso va firmado y sin verificar; lo que funciona se convierte en regla pública.
- **Equipos:** un PC propio (transcripción y base de datos) y un mini PC propio que sirve la web a través de Cloudflare. Transcripción de apoyo en servidores alquilados solo dentro del Espacio Económico Europeo.
- **Respaldo:** copia propia de cada fuente con su sha256 y, cuando se puede, Wayback Machine.
