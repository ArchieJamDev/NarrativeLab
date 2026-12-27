<div align="center">

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/logo/narrativelab-logo-dark.svg">
  <img src="docs/logo/narrativelab-logo.svg" alt="NarrativeLab" width="495">
</picture>

*In development / En desarrollo*

<a href="LICENSE"><img src="https://img.shields.io/badge/License-GPLv3-blue.svg" alt="License: GPL v3"></a>
<img src="https://img.shields.io/badge/status-in%20development-E6AC40" alt="Status: in development">
<img src="https://img.shields.io/badge/jamovi-28.14%2B-6B8E23" alt="jamovi 28.14 or later">

</div>

---

**English:** NarrativeLab gives a quantitative view of many interviews and other texts, in clinical practice, marketing and human resources. It accompanies the judgement of whoever works with the person; it does not replace it.

If the text is the instrument (the researcher wrote it to measure: an item, a scenario, an option, a definition), use ItemSemanticLab. If the text is the data (a person produced it: an answer, an interview, a diary), use NarrativeLab.

It is an open-source jamovi module in development: it is being tested and is not yet in the jamovi library.

**Español:** NarrativeLab da una mirada cuantitativa a muchas entrevistas y otros textos, en clínica, mercadeo y recursos humanos. Acompaña el juicio de quien trabaja con la persona; no lo sustituye.

Si el texto es el instrumento (lo escribió quien investiga para medir: un ítem, un escenario, una opción, una definición), use ItemSemanticLab. Si el texto es el dato (lo produjo una persona: una respuesta, una entrevista, un diario), use NarrativeLab.

Es un módulo de código abierto para jamovi, en desarrollo: está en pruebas y todavía no está en la biblioteca de jamovi.

## Status / Estado

| Step | Paso | Status / Estado |
| --- | --- | --- |
| Corpus: one document per row or participant | Corpus: un documento por fila o participante | Built / Hecho |
| 1. Describe the texts | 1. Describir los textos | Built / Hecho |
| 2. Compare groups and moments | 2. Comparar grupos y momentos | Built / Hecho |
| 3. Find the structure: Reinert | 3. Encontrar la estructura: Reinert | Built / Hecho |
| 3. Find the structure: topics (stm) | 3. Encontrar la estructura: temas (stm) | Built / Hecho |
| 4. Measure constructs: seeded topics | 4. Medir constructos: temas con semillas | Built / Hecho |
| 4. Measure emotions and categories | 4. Medir emociones y categorías | Built / Hecho |
| Follow one person along their sessions | Seguir a una persona en sus sesiones | Built / Hecho |
| 5. Relate the scores to the other variables | 5. Relacionar las puntuaciones con las demás variables | Saved columns built / Columnas guardadas, hechas |

*Emotions and Categories* works with your own dictionary and adds negation, coverage, the course within each text and tests by people.

*Emociones y categorías* trabaja con su propio diccionario y añade la negación, la cobertura, el recorrido dentro de cada texto y pruebas por personas.

The module uses CRAN packages only, without Python, pretrained models or downloads, and no text leaves the computer.

El módulo usa solo paquetes de CRAN, sin Python, modelos preentrenados ni descargas, y ningún texto sale del equipo.

## Example texts / Textos de ejemplo

The module comes with eight files of **synthetic** texts, four in Spanish and four in English, in jamovi's Data Library. An AI wrote them for this module; they come from no real person. [What they hold and how they were made](data/README.md).

El módulo trae ocho archivos de textos **sintéticos**, cuatro en español y cuatro en inglés, en la biblioteca de datos de jamovi. Los escribió una IA para este módulo; no proceden de ninguna persona real. [Qué contienen y cómo se hicieron](docs/ayuda/datos-de-ejemplo.md).

## Documents / Documentos

- [Design decisions / Decisiones de diseño](docs/DESIGN.md)
- [Architecture / Arquitectura](ARCHITECTURE.md)
- [Developer guide / Guía de desarrollo](DEVELOPER_GUIDE.md)
- [Code style / Estilo de código](CODE_STYLE.md)
- [Contributing / Cómo contribuir](CONTRIBUTING.md)
- [Help in Spanish / Ayuda en español](docs/ayuda/ayuda-es.md)
- [Manual](docs/manual/manual-en.md) · [Manual en español](docs/manual/manual-es.md)
- [Licences of the libraries / Licencias de las librerías](docs/LICENSES.md)
- [Bibliography / Bibliografía](docs/Bibliography.md)
- [Changes / Cambios](NEWS.md)

## Acknowledgement / Reconocimiento

Reinert's method was first brought to jamovi by [jmvrainette](https://github.com/hgisaac/jmvrainette), by Hugo Isaac Alves Romero.

El método de Reinert llegó antes a jamovi con [jmvrainette](https://github.com/hgisaac/jmvrainette), de Hugo Isaac Alves Romero.

## License / Licencia

[GPL-3.0](LICENSE)
