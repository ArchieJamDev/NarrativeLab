<p align="center">
  <picture>
    <source media="(prefers-color-scheme: dark)" srcset="docs/logo/narrativelab-logo-dark.svg">
    <img src="docs/logo/narrativelab-logo.svg" alt="NarrativeLab" width="495">
  </picture>
</p>

<p align="center">
  <a href="LICENSE"><img src="https://img.shields.io/badge/License-GPLv3-blue.svg" alt="License: GPL v3"></a>
  <img src="https://img.shields.io/badge/version-0.9.1%20in%20development-E6AC40" alt="Version 0.9.1, in development">
  <img src="https://img.shields.io/badge/jamovi-28.14%2B-6B8E23" alt="jamovi 28.14 or later">
  <a href="https://github.com/ArchieJamDev/NarrativeLab/actions/workflows/jamovi-check.yml"><img src="https://github.com/ArchieJamDev/NarrativeLab/actions/workflows/jamovi-check.yml/badge.svg" alt="Validate jamovi module"></a>
  <img src="https://img.shields.io/badge/no%20pretrained%20models-offline-555555" alt="No pretrained models, offline">
</p>

A jamovi module that gives a **quantitative view of many interviews and other texts**, in clinical
practice, marketing and human resources. It accompanies the judgement of whoever works with the
person; it does not replace it.

If the text is the **instrument** (the researcher wrote it to measure: an item, a scenario, an
option, a definition), use [ItemSemanticLab](https://github.com/ArchieJamDev/ItemSemanticLab). If the
text is the **data** (a person produced it: an answer, an interview, a diary), use NarrativeLab.

> **Status:** version 0.9.1, in development. It is being tested: there is no release yet and it is not
> in the jamovi Library. Every change is in [`NEWS.md`](NEWS.md); the design is in
> [`docs/DESIGN.md`](docs/DESIGN.md).

## Contents

- [Why NarrativeLab?](#why-narrativelab)
- [What it does](#what-it-does)
- [Screenshots](#screenshots)
- [Install](#install)
- [Example datasets](#example-datasets)
- [Validation](#validation)
- [For developers](#for-developers)
- [How to cite](#how-to-cite)
- [License & author](#license--author)
- [Resumen en español](#resumen-en-español)

## Why NarrativeLab?

Reading fifty interviews one by one gives depth, and also leaves open how often something is said,
by how many people, and whether it goes with anything else. NarrativeLab turns texts into measurable
variables and relates them to the rest of the data, with tests that take **the person**, and not the
word or the sentence, as the unit. It says what each number is, how many people are behind it, and
when the texts are not enough for it.

## What it does

The analyses are in **Analyses > Narrative Lab**. Texts come from a column of the data set or from a
box where interviews are pasted (`### P01`, `E:` asks, `P:` answers).

| Analysis | What it answers |
|---|---|
| **Method Guide** | Which analysis answers your question, and whether your texts are enough for it |
| **Text Description** | How much is said, most used words and groups of words, variety of the vocabulary, readability |
| **Words in Context** | How a word is used, which words are near it, collocations and a network of words |
| **Compare Groups** | Which words tell groups of people, or moments, apart, and by how much |
| **Lexical Worlds** | Ways of speaking in a few long texts (Reinert), and who speaks in each one |
| **Topics and Variables** | Topics of many texts (stm) and what goes with them |
| **Guided Constructs** | How much each text speaks of constructs that you define with seed words |
| **Emotions and Categories** | Your own dictionary, with negation, coverage, the course within each text and tests by people |
| **Single Case** | One person, or a few, session after session, from a baseline to the phases after it |

Every report has interpretation written from the data, optional helps, a conclusion with sentences for
a report, a method paragraph and the equivalent R code. Scores can be saved as columns. The module
uses CRAN packages only, without Python, pretrained models or downloads, and **no text leaves the
computer**. Solved cases: [manual](docs/manual/manual-en.md).

## Screenshots

<p align="center">
  <img src="docs/narrativelab-demo.gif" width="90%" alt="NarrativeLab in jamovi: one screenshot of each of its nine analyses">
</p>

The nine analyses of version 0.9.1 in jamovi 28.21, in Spanish, with the synthetic example data.

<details>
<summary><strong>Screenshots / Capturas</strong></summary>

<table>
  <tr>
    <td align="center" width="50%">
      <a href="docs/screenshots/01-method-guide.png"><img src="docs/screenshots/01-method-guide.png" loading="lazy" alt="Method Guide: which analysis answers the question, and whether the texts are enough"></a>
      <p>Method Guide: which analysis answers the question, and whether the texts are enough<br><em>Guía de métodos: qué análisis responde a la pregunta y si los textos alcanzan</em></p>
    </td>
    <td align="center" width="50%">
      <a href="docs/screenshots/02-frequent-words.png"><img src="docs/screenshots/02-frequent-words.png" loading="lazy" alt="Text Description: the most frequent words of each group"></a>
      <p>Text Description: the most frequent words of each group<br><em>Descripción de los textos: las palabras más frecuentes de cada grupo</em></p>
    </td>
  </tr>
  <tr>
    <td align="center" width="50%">
      <a href="docs/screenshots/03-vocabulary.png"><img src="docs/screenshots/03-vocabulary.png" loading="lazy" alt="Text Description: how varied the vocabulary is"></a>
      <p>Text Description: how varied the vocabulary is<br><em>Descripción de los textos: la variedad del vocabulario</em></p>
    </td>
    <td align="center" width="50%">
      <a href="docs/screenshots/04-word-network.png"><img src="docs/screenshots/04-word-network.png" loading="lazy" alt="Words in Context: network of words that go together"></a>
      <p>Words in Context: network of words that go together<br><em>Palabras en contexto: red de palabras que van juntas</em></p>
    </td>
  </tr>
  <tr>
    <td align="center" width="50%">
      <a href="docs/screenshots/05-group-differences.png"><img src="docs/screenshots/05-group-differences.png" loading="lazy" alt="Compare Groups: size of the differences"></a>
      <p>Compare Groups: size of the differences<br><em>Comparar grupos: tamaño de las diferencias</em></p>
    </td>
    <td align="center" width="50%">
      <a href="docs/screenshots/06-difference-and-frequency.png"><img src="docs/screenshots/06-difference-and-frequency.png" loading="lazy" alt="Compare Groups: difference and frequency"></a>
      <p>Compare Groups: difference and frequency<br><em>Comparar grupos: diferencia y frecuencia</em></p>
    </td>
  </tr>
  <tr>
    <td align="center" width="50%">
      <a href="docs/screenshots/07-similarity-map.png"><img src="docs/screenshots/07-similarity-map.png" loading="lazy" alt="Compare Groups: similarity map"></a>
      <p>Compare Groups: similarity map<br><em>Comparar grupos: mapa de similitud</em></p>
    </td>
    <td align="center" width="50%">
      <a href="docs/screenshots/08-class-tree.png"><img src="docs/screenshots/08-class-tree.png" loading="lazy" alt="Lexical Worlds: tree of the classes"></a>
      <p>Lexical Worlds: tree of the classes<br><em>Mundos léxicos: árbol de las clases</em></p>
    </td>
  </tr>
  <tr>
    <td align="center" width="50%">
      <a href="docs/screenshots/09-classes-by-person.png"><img src="docs/screenshots/09-classes-by-person.png" loading="lazy" alt="Lexical Worlds: how much each person speaks in each class"></a>
      <p>Lexical Worlds: how much each person speaks in each class<br><em>Mundos léxicos: cuánto habla cada persona en cada clase</em></p>
    </td>
    <td align="center" width="50%">
      <a href="docs/screenshots/10-topic-words.png"><img src="docs/screenshots/10-topic-words.png" loading="lazy" alt="Topics and Variables: words of each topic"></a>
      <p>Topics and Variables: words of each topic<br><em>Temas y variables: palabras de cada tema</em></p>
    </td>
  </tr>
  <tr>
    <td align="center" width="50%">
      <a href="docs/screenshots/11-topic-differences.png"><img src="docs/screenshots/11-topic-differences.png" loading="lazy" alt="Topics and Variables: which topics go with a variable"></a>
      <p>Topics and Variables: which topics go with a variable<br><em>Temas y variables: qué temas van con una variable</em></p>
    </td>
    <td align="center" width="50%">
      <a href="docs/screenshots/12-construct-words.png"><img src="docs/screenshots/12-construct-words.png" loading="lazy" alt="Guided Constructs: seed words and the words that the model adds"></a>
      <p>Guided Constructs: seed words and the words that the model adds<br><em>Constructos guiados: palabras semilla y las que añade el modelo</em></p>
    </td>
  </tr>
  <tr>
    <td align="center" width="50%">
      <a href="docs/screenshots/13-constructs-by-group.png"><img src="docs/screenshots/13-constructs-by-group.png" loading="lazy" alt="Guided Constructs: how much each group speaks of each construct"></a>
      <p>Guided Constructs: how much each group speaks of each construct<br><em>Constructos guiados: cuánto habla cada grupo de cada constructo</em></p>
    </td>
    <td align="center" width="50%">
      <a href="docs/screenshots/14-category-words.png"><img src="docs/screenshots/14-category-words.png" loading="lazy" alt="Emotions and Categories: words of each category of the dictionary"></a>
      <p>Emotions and Categories: words of each category of the dictionary<br><em>Emociones y categorías: palabras de cada categoría del diccionario</em></p>
    </td>
  </tr>
  <tr>
    <td align="center" width="50%">
      <a href="docs/screenshots/15-emotions-within-texts.png"><img src="docs/screenshots/15-emotions-within-texts.png" loading="lazy" alt="Emotions and Categories: from the start to the end of the texts"></a>
      <p>Emotions and Categories: from the start to the end of the texts<br><em>Emociones y categorías: del principio al final de los textos</em></p>
    </td>
    <td align="center" width="50%">
      <a href="docs/screenshots/16-evolution-by-phases.png"><img src="docs/screenshots/16-evolution-by-phases.png" loading="lazy" alt="Single Case: evolution of three people by phases"></a>
      <p>Single Case: evolution of three people by phases<br><em>Caso único: evolución de tres personas por fases</em></p>
    </td>
  </tr>
  <tr>
    <td align="center" width="50%">
      <a href="docs/screenshots/17-words-that-change.png"><img src="docs/screenshots/17-words-that-change.png" loading="lazy" alt="Single Case: words that change most"></a>
      <p>Single Case: words that change most<br><em>Caso único: palabras que más cambian</em></p>
    </td>
  </tr>
</table>

</details>

## Install

**Requirements:** jamovi **28.14 or later**. Nothing else is needed.

There is no release yet. While the module is in development:

- **Windows:** each run of [Build .jmo](https://github.com/ArchieJamDev/NarrativeLab/actions/workflows/build-jmo.yml)
  leaves a `.jmo` as an artifact (a GitHub account is needed). Open it with **Modules (+) > Sideload**.
- **From source:** with R and [jmvtools](https://github.com/jamovi/jmvtools),
  `jmvtools::install(home = "<jamovi folder>")`.
- On macOS and Linux the package passes its tests; the `.jmo` for those systems is the one the jamovi
  Library builds.

## Example datasets

jamovi's Data Library has eight files of **synthetic** texts, four in Spanish and four in English:
interviews with caregivers, open answers on working from home, stories of moving to another city and
sessions of three people along fourteen weeks. An AI wrote them for this module; they come from no
real person. [What they hold and how they were made](data/README.md).

## Validation

[`docs/VALIDATION.md`](docs/VALIDATION.md) says what was checked by simulation, with the script of each
result: false positives of the tests, stability of the guided constructs and how many texts the models need.

## For developers

- [`ARCHITECTURE.md`](ARCHITECTURE.md), [`DEVELOPER_GUIDE.md`](DEVELOPER_GUIDE.md) and
  [`CODE_STYLE.md`](CODE_STYLE.md) follow the other Lab modules. [`CONTRIBUTING.md`](CONTRIBUTING.md).
- [`docs/Bibliography.md`](docs/Bibliography.md) and [`docs/LICENSES.md`](docs/LICENSES.md) (every
  library and language resource).
- [Help in Spanish](docs/ayuda/ayuda-es.md). The workflows in `.github/workflows/` run the checks.

Other modules brought the analysis of texts to jamovi before this one:

- [wowordcount](https://github.com/gdc0000/wowordcount), by Gabriele Di Cicco, counts the words of a dictionary
  of the user in each text. *Emotions and Categories* also tells denied words apart and says how much of the
  text the dictionary recognises.
- [MEDA](https://sebastien-le.github.io/medasite/index.html), by Sébastien Lê and others, describes the
  categories of a variable by their words. *Compare Groups* tests the differences by shuffling whole people.
- [jmvrainette](https://github.com/hgisaac/jmvrainette), by Hugo Isaac Alves Romero, brought Reinert's method.

## How to cite

Chacón Chacón, A. (2026). *NarrativeLab: A jamovi Module for the Quantitative Analysis of Texts*
(Version 0.9.1) [Computer software]. https://github.com/ArchieJamDev/NarrativeLab

There is no DOI yet. Cite also the methods and libraries that you use, as listed in
[`docs/Bibliography.md`](docs/Bibliography.md). `CITATION.cff` and `citation("NarrativeLab")` give the
same reference.

## License & author

GNU General Public License v3.0 or later. See [`LICENSE`](LICENSE).

Arquímedes De León Chacón Chacón (ORCID 0000-0002-7014-7513), Universidad Católica Andrés Bello
(UCAB), Caracas, Venezuela.

## Resumen en español

NarrativeLab es un módulo de jamovi que da una **mirada cuantitativa a muchas entrevistas y otros
textos**, en clínica, mercadeo y recursos humanos. Acompaña el juicio de quien trabaja con la persona;
no lo sustituye. Si el texto es el **instrumento** (lo escribió quien investiga para medir: un ítem, un
escenario, una opción, una definición), use ItemSemanticLab. Si el texto es el **dato** (lo produjo una
persona: una respuesta, una entrevista, un diario), use NarrativeLab.

Está en **Análisis > Narrative Lab**: Guía de métodos, Descripción de los textos, Palabras en contexto,
Comparar grupos, Mundos léxicos, Temas y variables, Constructos guiados, Emociones y categorías y Caso
único. Las pruebas toman a la persona como unidad, cada informe trae interpretación, conclusión y
párrafo de método, y ningún texto sale del equipo: no usa modelos preentrenados ni descarga nada.

**Estado:** versión 0.9.1, en desarrollo. Todavía no hay una versión publicada ni está en la biblioteca
de jamovi. Para probarlo en Windows, abra el `.jmo` de la compilación con **Módulos (+) > Sideload**.
Hay un [manual con un caso resuelto por análisis](docs/manual/manual-es.md), una
[ayuda](docs/ayuda/ayuda-es.md) y [datos de ejemplo](docs/ayuda/datos-de-ejemplo.md) sintéticos en la
biblioteca de datos de jamovi.
