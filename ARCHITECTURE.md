# NarrativeLab Architecture

**Version:** 1.0 (2026-12-25: adopted from ItemSemanticLab's ARCHITECTURE.md v1.0,
keeping every rule that came out of jamovi's official reviews of the suite;
sections 1, 6, 10, 11, 14 and 16 rewritten for quantitative text analysis)  
**Project:** NarrativeLab  
**License:** GNU General Public License v3.0  
**Author:** Arquímedes De León Chacón Chacón

---

# Table of Contents

1. Introduction
2. Architectural Philosophy
3. High-Level Architecture
4. Directory Structure
5. Module Architecture
6. Data Flow
7. Analysis Lifecycle
8. Report Generation Architecture
9. Interpretation Engine
10. Graphical Architecture
11. Methodological Library
12. Internationalization
13. Documentation Architecture
14. Future Expansion
15. Design Principles
16. Text-Specific Architecture

---

# 1. Introduction

NarrativeLab is a modular scientific software platform that turns texts (open
answers, interviews, narratives) into measurable variables and relates them to
the rest of the data of a study. The texts are the material; the strategy is
quantitative.

The architecture prioritizes

• scientific rigor;

• modularity;

• maintainability;

• educational value;

• reproducibility.

Every component has a clearly defined responsibility.

-------------------------------------------------------------------------------

# Introducción

NarrativeLab es una plataforma científica modular que convierte textos
(respuestas abiertas, entrevistas, narraciones) en variables medibles y las
relaciona con el resto de los datos de un estudio. Los textos son el material;
la estrategia es cuantitativa.

La arquitectura prioriza

• rigor científico;

• modularidad;

• mantenibilidad;

• valor educativo;

• reproducibilidad.

Cada componente posee una responsabilidad claramente definida.

-------------------------------------------------------------------------------

# 2. Architectural Philosophy

The architecture follows five fundamental principles.

### Separation of responsibilities

Each file performs one well-defined task.

### Progressive workflow

Every analysis follows the same logical sequence.

### Educational software

The software explains statistical decisions rather than merely producing
results.

### Scientific transparency

Every methodological decision can be identified inside the source code.

### Scalability

New analyses should integrate without modifying the existing architecture.

-------------------------------------------------------------------------------

# Filosofía arquitectónica

Cada nuevo módulo debe adaptarse a la arquitectura existente.

La arquitectura nunca debe adaptarse a un módulo específico.

-------------------------------------------------------------------------------

# 3. High-Level Architecture

```
                USER

                  │

                  ▼

        User Interface (.yaml)

                  │

                  ▼

        Analysis Engine (.R)

                  │

                  ▼

    Statistical Computations

                  │

                  ▼

      Diagnostic Evaluation

                  │

                  ▼

 Methodological Interpretation

                  │

                  ▼

        Report Generation

                  │

                  ▼

            Final Output
```

-------------------------------------------------------------------------------

# Arquitectura general

Toda información sigue un flujo unidireccional.

No existen ciclos innecesarios.

-------------------------------------------------------------------------------

# 4. Directory Structure

```
NarrativeLab/

│

├── R/

├── jamovi/

│   └── icons/

├── inst/

│   └── i18n/

├── data/

├── data-raw/

├── docs/

├── tests/

├── validation/

├── .github/

├── README.md

├── LICENSE

├── CODE_STYLE.md

├── DEVELOPER_GUIDE.md

├── ARCHITECTURE.md

├── CONTRIBUTING.md

├── NEWS.md

├── DESCRIPTION

└── NAMESPACE
```

-------------------------------------------------------------------------------

## Responsibilities

### R/

Implements every algorithm. `R/shared-helpers.R` holds every small function
(`.nl_*()`) duplicated identically across two or more analysis files —
translation, Markdown, notices and guides. `R/corpus.R` prepares the texts,
`R/measures.R`, `R/frequencies.R`, `R/context.R` and `R/compare.R` calculate and `R/plots.R`
draws, all without jmvcore; `R/interpret.R`, `R/interpret-compare.R`, `R/interpret-plots.R` and `R/interpret-close.R` (conclusion and method) put the results into words, with `R/portrait.R` for what the words of a side say together. `R/guide.R` knows what each analysis answers and needs, for the Method Guide (words in `R/interpret-guide.R`), `R/dictionary.R` counts the categories of the user, `R/single-case.R` compares the phases of each person, `R/effects.R` tests by people what goes with a score, and `R/scores-output.R` holds what Topics and Variables and Guided Constructs share in jamovi (moments, differences, saved columns). A new duplicate belongs there,
not copy-pasted into a third file. See DEVELOPER_GUIDE.md §13.

### jamovi/

Defines analysis options and user interfaces. Also holds the ribbon icon,
`jamovi/icons/narrativelab.svg`, which `menuIcons:` in `0000.yaml` maps to the
*Narrative Lab* menu group; it is the module's only icon route (jamovi does not
read an `icon:` key), and the translations in `jamovi/i18n/`.

### inst/

Package-installed resources: the translations (`inst/i18n/`) and the plain-text
`CITATION` file.

### data/ and data-raw/

`data/` holds the synthetic example texts shown in jamovi's Data Library
(registered under `datasets:` in `jamovi/0000.yaml`) and `data/README.md`, which
says how they were made and what was put in them on purpose. `data-raw/` holds the
script that writes them, `make_example_texts.R`, and its sentences
(`example-texts/`). The files of `data/` are never edited by hand.

### docs/

Contains project documentation, including `docs/DESIGN.md` (design of the
module) and `docs/Bibliography.md`.

### tests/ and validation/

`tests/` stores the edge-case tests. `validation/` is created with the first
method: its scripts prove numerical equivalence with direct calls to the
package.

-------------------------------------------------------------------------------

# 5. Module Architecture

Every analysis consists of four primary components.

```
analysis.a.yaml

↓

analysis.u.yaml

↓

analysis.r.yaml

↓

analysis.b.R
```

-------------------------------------------------------------------------------

## analysis.a.yaml

Defines

• options

• variables

• controls

• defaults

-------------------------------------------------------------------------------

## analysis.u.yaml

Defines

• layout

• groups

• visibility

• interface organization

-------------------------------------------------------------------------------

## analysis.r.yaml

Defines

• result tables

• images

• HTML outputs

• textual reports

-------------------------------------------------------------------------------

## analysis.b.R

Implements

• validation

• computations

• diagnostics

• graphics

• interpretations

• reporting

-------------------------------------------------------------------------------

# 6. Data Flow

```
Interviews in the box or a text column, and optionally a participant ID, a language and the lists of
words to leave out or keep (the same options, with the same names, in every
analysis)

↓

Input validation (Category A: a column without text or without words)

↓

Corpus (R/corpus.R): cleaning, one document per row or per participant,
words, stop words. Done once per run and shared by everything below

↓

The method of the analysis, on the words or on the document-term matrix

↓

One value per document, back to the rows of the data set (saved columns)

↓

Tables, plots (state = what is drawn only), teaching guides

↓

Interpretation Engine (four questions) and key findings

↓

Reproducibility record: versions, seed and R code, never a text

↓

Output
```

-------------------------------------------------------------------------------

# Flujo de datos

Cada etapa depende únicamente de la anterior. El corpus se prepara una sola vez
por ejecución, en un único lugar del código, para que una palabra y un
documento sean lo mismo en todos los análisis. El registro de reproducibilidad
nombra las columnas, pero nunca contiene un texto de los participantes.

-------------------------------------------------------------------------------

# 7. Analysis Lifecycle

Every module should follow exactly the same lifecycle.

```
Initialization

↓

Validation

↓

Preparation

↓

Analysis

↓

Diagnostics

↓

Interpretation

↓

Recommendations

↓

Report

↓

Finish
```

This workflow must remain consistent throughout the project.

-------------------------------------------------------------------------------

# Ciclo de vida del análisis

La experiencia del usuario debe ser idéntica en todos los módulos.

-------------------------------------------------------------------------------

# 8. Report Generation Architecture

Reports are generated after every statistical computation has been completed.

The report is composed of

Introduction

↓

Descriptive Statistics

↓

Assumption Diagnostics

↓

Interpretation

↓

Recommendations

↓

References

Each section should be generated independently.

A report is only ever fully blocked (`jmvcore::reject()`) by a condition
that prevents the whole analysis from running. A single failed diagnostic
test never blocks the report — its row always renders, tiered "Not
computable" with a specific footnote. See CODE_STYLE.md §19.1.

-------------------------------------------------------------------------------

# Arquitectura del informe

La generación del informe nunca debe mezclarse con los cálculos estadísticos.

Un informe solo queda completamente bloqueado (`jmvcore::reject()`) por
una condición que impide ejecutar todo el análisis. Una única prueba
diagnóstica fallida nunca bloquea el informe — su fila siempre se
renderiza, como "No computable" con una nota al pie específica. Ver
CODE_STYLE.md §19.1.

-------------------------------------------------------------------------------

# 9. Interpretation Engine

The interpretation engine represents one of the most important components of
NarrativeLab.

Its objective is to transform statistical outputs into methodological
recommendations.

```
Statistical Results

↓

Methodological Rules

↓

Interpretation Templates

↓

Educational Explanation

↓

Recommendations
```

The engine should never merely reproduce numerical values.

-------------------------------------------------------------------------------

# Motor de interpretación

Toda interpretación debe responder

¿Qué ocurrió?

¿Por qué?

¿Qué significa?

¿Qué debe hacer ahora el investigador?

-------------------------------------------------------------------------------

# 10. Graphical Architecture

The plots are drawn by `R/plots.R` and the `.plot*` methods of each analysis. The rules are
those of the suite and `test-audit.R` checks them on every analysis: every plot is built with ggplot on `+ ggtheme`, follows jamovi's
Theme/Palette, takes its series colours from `jmvcore::colorPalette()` and
reads only `image$state`, which holds what is drawn (words, frequencies,
coordinates) and never a text of a participant. There is no module palette
option. `.nl_global_palette()` and `.nl_no_axes()`, in `R/shared-helpers.R`, come
from ItemSemanticLab.

-------------------------------------------------------------------------------

# Arquitectura gráfica

El único gráfico por ahora es la red de prueba de la Comprobación de la
instalación. Rigen las reglas de la suite, que `test-audit.R` comprueba en cada análisis:
ggplot sobre `+ ggtheme`, colores de la paleta de jamovi y solo lo dibujado en
`image$state`, nunca un texto de un participante.

-------------------------------------------------------------------------------

# 11. Methodological Library

Teaching lives inside every analysis rather than in a separate library
analysis, in two kinds of text that never mix:

- **Fixed text, the helps** (`R/help-texts.R`): what the analysis is for, how to read
  each table, why it matters, what to report and the explanation of the choices. It never
  changes with the data. One option, *Helps*, shows or hides all of it. It
  appears as native `Text` results titled "Guide: ...", after the results it explains. When
  jamovi has a help panel, this file moves there and the option goes.
- **Dynamic text** (`R/texts.R`, section `read`, written by the `R/interpret*.R` files): the
  interpretations of each block and each plot, the conclusion, the sentences for a report and the Method paragraph. Each sentence carries a value of the data or is only
  written when the data call for it. Four questions: what was found and in whom, what it means
  here, how far it can be trusted, what to do next.

A new analysis brings both. `test-audit.R` checks that hiding the helps leaves none of the
fixed text, and `test-interpret.R`, that the interpretations change with the data. The full
explanation is in `jamovi/docs/`, with a Spanish version in `docs/ayuda/`. All of it is
wrapped in `.()` and translated through jamovi's catalog (§12).

Per-analysis citations use jamovi's native mechanism (`jamovi/00refs.yaml` +
`refs:` on each `Table`). The reference list in APA 7th edition lives in
`docs/Bibliography.md`. There is no Bibliography analysis in the menu.

-------------------------------------------------------------------------------

# Biblioteca metodológica

La enseñanza vive dentro de cada análisis, en dos clases de texto que no se mezclan. El
**texto fijo, las ayudas** (`R/help-texts.R`), nunca cambia con los datos: una sola opción,
«Ayudas», lo muestra o lo oculta entero, y pasará al panel de ayuda cuando jamovi
lo tenga. El **texto dinámico** (`R/interpret.R`, con las frases de `R/texts.R`) son las
interpretaciones y las frases para el informe: cada frase lleva un valor de los datos o solo se
escribe cuando los datos la piden. La explicación completa está en el panel de ayuda (`jamovi/docs/`), con
versión en español en `docs/ayuda/`. Las citas usan el mecanismo nativo de
jamovi y la lista completa vive en `docs/Bibliography.md`.

-------------------------------------------------------------------------------

# 12. Internationalization

NarrativeLab follows a bilingual philosophy, implemented as two separate
mechanisms that must not be confused with one another.

```
Source code                    Interface and report
comments                       (jamovi i18n)

English, then a Spanish        Follows jamovi's own language setting.
"# ES:" block below            jamovi/i18n/es.po holds:
(CODE_STYLE.md)                 - every title/description/label in
                                  .a.yaml/.u.yaml/.r.yaml/0000.yaml,
                                  extracted with no markup;
                                - every .("...") string in R/*.R
                                  (texts.R, *.b.R, shared-helpers.R).
                               inst/i18n/es.json is built from es.po.
```

Both the interface and the report use jamovi's own catalog, not a custom
reimplementation. The compiler extracts the yaml strings and every `.()`
literal in the R sources; `jmvtools::i18nUpdate("es")` re-syncs `es.po` as
strings change, and `jmvtools::prepare()` writes `inst/i18n/es.json`. Because
gettext's model is one source string to one translation, every source string
is written in English.

Report text lives in `R/texts.R` as `.nl_text_table(.)`, a function of the
translator, so every entry is a `.()` literal the compiler can see. Each run
builds it once with `.nl_lang(options)` and reads it with `.nl_text(lang,
section, key)`.

`.()` does not freeze: `jmvcore::Options$translate()` creates its translator
for each `Options` object from the language jamovi sends with each run, so a
change of jamovi's language reaches the next run without a restart. The
module has no language option of its own.

The language of the texts is independent of the interface language: it is an
option of the analysis and only chooses the list of stop words.

-------------------------------------------------------------------------------

# Internacionalización

La arquitectura de NarrativeLab sigue una filosofía bilingüe, implementada
como dos mecanismos separados que no deben confundirse entre sí:

• los comentarios del código fuente van en inglés, seguidos de un bloque
  "# ES:" en español (CODE_STYLE.md);

• la interfaz y el informe usan el catálogo i18n de jamovi (`es.po`); todo string fuente se escribe en inglés y el compilador extrae
  los strings de los `.yaml` y cada literal `.()` de los fuentes R.

El texto del informe vive en `R/texts.R`. El módulo no tiene opción de idioma propia: para leer los resultados en otro
idioma, el usuario cambia el idioma de jamovi.

El idioma de los textos es independiente del de la interfaz: es una opción del
análisis y solo elige la lista de palabras vacías.

-------------------------------------------------------------------------------

# 13. Documentation Architecture

Documentation exists at four levels.

```
Repository

↓

Module

↓

Source File

↓

Function
```

Each level should answer progressively more detailed questions.

Repository

What is NarrativeLab?

Module

What analysis is implemented?

Source File

How is the analysis organized?

Function

How is each task performed?

-------------------------------------------------------------------------------

# Arquitectura documental

La documentación constituye un componente de la arquitectura.

No un elemento accesorio.

-------------------------------------------------------------------------------

# 14. Future Expansion

What is decided, what is pending and why live in `docs/DESIGN.md`.

| Step | Analysis | Engine | State |
| --- | --- | --- | --- |
| Corpus | shared preparation (`R/corpus.R`) | quanteda | built |
| 1. Describe | Text Description (`textdesc`), Words in Context (`wordcontext`) | quanteda, quanteda.textstats, igraph | built |
| 2. Compare groups | Compare Groups (`comparegroups`) | own calculation (`R/compare.R`) | built |
| 3. Structure | Lexical Worlds (`lexicalworlds`) | rainette (`R/reinert.R`) | built |
| 3. Structure | Topics and Variables (`topics`) | stm (`R/topics.R`), test by people (`R/effects.R`) | built |
| 4. Measure | Guided Constructs (`constructs`) | seededlda (`R/constructs.R`), test by people (`R/effects.R`) | built |
| 4. Measure | emotions and categories | not fixed | pending |
| 5. Relate to the data | saved columns in every analysis | jmvcore `Output` | mechanism built |

quanteda is the internal engine, never an analysis by itself. A new analysis
opens with the same corpus options, calls `R/corpus.R` and adds its own
`.a/.u/.r.yaml`, `.b.R` and section of `R/texts.R`, without structural changes.

-------------------------------------------------------------------------------

# Expansión futura

Lo decidido, lo pendiente y sus motivos están en `docs/DESIGN.md`. El paso de
estructura tiene tres métodos decididos: Reinert (rainette) para pocas
entrevistas largas, stm para muchos textos con variables y seededlda para
constructos definidos por el investigador. quanteda es el motor interno. Un
análisis nuevo empieza con las mismas opciones del corpus y no exige cambios
estructurales.

-------------------------------------------------------------------------------

# 15. Design Principles

Every architectural decision should satisfy the following principles.

### Scientific

Algorithms should faithfully implement accepted statistical procedures.

### Educational

Users should understand every methodological decision.

### Modular

Components should remain independent whenever possible.

### Transparent

Every important decision should be documented.

### Maintainable

Future developers should understand the architecture without external guidance.

### Consistent

Every module should behave as part of the same software ecosystem.

### Reproducible

Analyses should produce reproducible results from identical data.

-------------------------------------------------------------------------------

# Principios de diseño

La arquitectura de NarrativeLab pretende equilibrar

ingeniería del software,

metodología estadística,

experiencia del usuario

y

valor educativo.

Estos principios deberán preservarse durante toda la evolución del proyecto.

-------------------------------------------------------------------------------

# 16. Text-Specific Architecture

Six conditions shape every NarrativeLab analysis.

**CRAN only, no Python, no pretrained model.** Nothing is downloaded and no
text leaves the computer.

**One preparation.** `R/corpus.R` is the only place where a text becomes words.
It does not depend on jmvcore and is tested on its own.

**The unit is the participant.** With a participant ID, the rows of one person
are one document. A saved value goes to the first row of the participant and the
others stay empty, so that jamovi's ANOVA, regression or correlations count each
person once. Rows are never dropped in silence.

**The texts are personal data.** The reproducibility record, the plot states and
the saved results hold counts and words, never the text of a participant. An
analysis that must show a passage (concordances, typical segments) does so only
when the user asks for it, and says that the passage will be saved in the .omv.

**Heavy work.** A method that takes seconds (topic models, hierarchical
classification) starts with a button (`Action` option), shows its seed, calls
`private$.checkpoint()` between slow steps and keeps only small results in the
state. Light counts run at once.

**Known quirks, handled explicitly.** `.init()` receives a data set without
rows, so what depends on the data is computed in `.run()`. With no column chosen
jmvcore fails to read a data set without columns, so `readDataset()` returns an
empty one. In `visible:` a `&&` accepts only true/false options: a variable
option there ends in an error, so R hides those sections in `.init()`. R only
hides; it never shows what an option hides.

-------------------------------------------------------------------------------

# Arquitectura específica de textos

Seis condiciones dan forma a cada análisis: solo paquetes de CRAN, sin Python ni
modelos preentrenados; una única preparación del corpus; el participante como
unidad, con cada valor guardado una sola vez por persona; los textos tratados
como datos personales, que nunca van al código R ni a los estados guardados;
trabajo pesado con botón, semilla y resultados pequeños; y peculiaridades de
jamovi tratadas explícitamente.

-------------------------------------------------------------------------------

# Final Statement

NarrativeLab is designed so that a text can be measured without losing sight of
what was measured: every number it reports can be traced to a rule written in
plain language and repeated outside jamovi.

-------------------------------------------------------------------------------

# Declaración final

NarrativeLab está diseñado para medir un texto sin perder de vista qué se
midió: cada número que informa puede rastrearse hasta una regla escrita en
lenguaje claro y repetirse fuera de jamovi.

-------------------------------------------------------------------------------

**End of document**
