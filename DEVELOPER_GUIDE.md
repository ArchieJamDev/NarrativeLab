# NarrativeLab Developer Guide

**Version:** 1.0 (2026-12-25: adopted from ItemSemanticLab's DEVELOPER_GUIDE.md
v1.0; sections 8, 18 and 19 rewritten for text analysis)  
**Project:** NarrativeLab  
**License:** GNU General Public License v3.0  
**Author:** Arquímedes De León Chacón Chacón

---

# Table of Contents

1. Introduction
2. Project Philosophy
3. Project Structure
4. Understanding a Jamovi Module
5. Development Workflow
6. Creating a New Analysis
7. User Interface Standards
8. Statistical Workflow
9. Report Generation
10. Graphical Standards
11. Methodological Interpretations
12. Documentation Standards
13. Coding Standards
14. Testing
15. Version Control
16. Scientific Integrity
17. Release Checklist
18. Future Development
19. jamovi Packaging

---

# 1. Introduction

Welcome to the NarrativeLab development team.

This guide explains how every new analysis should be designed, implemented,
documented and maintained.

The objective is to ensure that every module developed for NarrativeLab
maintains the same scientific quality, user experience and editorial style.

This document complements **CODE_STYLE.md**.

---

# Introducción

Bienvenido al equipo de desarrollo de NarrativeLab.

Esta guía explica cómo debe diseñarse, implementarse, documentarse y mantenerse
cada nuevo análisis.

Su objetivo es garantizar que todos los módulos mantengan la misma calidad
científica, experiencia de usuario y estilo editorial.

Este documento complementa a **CODE_STYLE.md**.

-------------------------------------------------------------------------------

# 2. Project Philosophy

NarrativeLab is not simply a statistical software package.

It is an educational platform designed to improve statistical decision making.

Every module must therefore:

• teach;

• justify;

• explain;

• recommend;

• document.

Every programming decision should reflect these principles.

-------------------------------------------------------------------------------

# Filosofía del proyecto

NarrativeLab no es simplemente un programa estadístico.

Es una plataforma educativa diseñada para mejorar la toma de decisiones
metodológicas.

Cada módulo debe:

• enseñar;

• justificar;

• explicar;

• recomendar;

• documentar.

Toda decisión de programación debe reflejar estos principios.

-------------------------------------------------------------------------------

# 3. Project Structure

The project follows the standard Jamovi architecture.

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

│

├── README.md

├── LICENSE

├── CODE_STYLE.md

├── DEVELOPER_GUIDE.md

├── ARCHITECTURE.md

├── NEWS.md

└── DESCRIPTION
```

-------------------------------------------------------------------------------

# Estructura del proyecto

Cada directorio tiene una responsabilidad específica.

**R/**

Statistical algorithms.

**jamovi/**

User interface definitions, plus the ribbon icon `jamovi/icons/narrativelab.svg`
(declared with `menuIcons:` in `0000.yaml`) and the translations in `jamovi/i18n/`.

**inst/**

Package-installed translations (`inst/i18n/`) and the plain-text `CITATION` file.

**data/ and data-raw/**

`data/` holds the synthetic example texts shown inside jamovi; `data-raw/`, the script
and the sentences that produce them (`Rscript data-raw/make_example_texts.R`).

**docs/**

Project documentation.

**tests/**

Validation scripts.

-------------------------------------------------------------------------------

# 4. Understanding a Jamovi Module

Every statistical analysis consists of four main files.

```
analysis.a.yaml

analysis.u.yaml

analysis.r.yaml

analysis.b.R
```

-------------------------------------------------------------------------------

## analysis.a.yaml

Defines the analysis options available to the user.

Responsibilities

• Variables

• Factors

• Covariates

• Checkboxes

• Radio buttons

• Option defaults

-------------------------------------------------------------------------------

## analysis.u.yaml

Defines the visual interface.

Responsibilities

• Layout

• Groups

• Controls

• Icons

• User experience

-------------------------------------------------------------------------------

## analysis.r.yaml

Defines the result objects.

Responsibilities

• Tables

• Images

• HTML

• Text

• References

-------------------------------------------------------------------------------

## analysis.b.R

Implements the statistical engine.

Responsibilities

• Validation

• Data preparation

• Statistical analysis

• Diagnostics

• Graphics

• Interpretations

• Report generation

-------------------------------------------------------------------------------

# 5. Development Workflow

Every new module should follow the same workflow.

```
Research

↓

Design

↓

Interface

↓

Implementation

↓

Interpretation

↓

Graphics

↓

Documentation

↓

Testing

↓

Review

↓

Release
```

Never implement a module without first defining its methodological objective.

-------------------------------------------------------------------------------

# Flujo de desarrollo

Todo módulo debe seguir exactamente este proceso.

Nunca comenzar programando.

Siempre comenzar diseñando el análisis.

-------------------------------------------------------------------------------

# 6. Creating a New Analysis

Recommended sequence.

Step 1

Define the methodological objective.

Step 2

Check that no jamovi module already offers it (docs/DESIGN.md), and define the functions of the underlying package and the methodological decisions involved.

Step 3

Identify required diagnostics.

Step 4

Design the interface.

Step 5

Implement calculations.

Step 6

Develop graphical diagnostics.

Step 7

Write methodological interpretations.

Step 8

Generate report.

Step 9

Document code.

Step 10

Validate results.

-------------------------------------------------------------------------------

# 7. User Interface Standards

The interface should always be intuitive.

Recommended order.

```
Variables

↓

Grouping variables

↓

Statistical options

↓

Diagnostics

↓

Graphs

↓

Report options
```

Avoid crowded interfaces.

Group related options.

Use consistent terminology.

-------------------------------------------------------------------------------

# Estándares de interfaz

La interfaz debe ser consistente entre todos los módulos.

El usuario nunca debe aprender una nueva organización al cambiar de análisis.

-------------------------------------------------------------------------------

# 8. Statistical Workflow

Every analysis should follow the same internal sequence.

```
Corpus (.nl_documents, .nl_tokens, .nl_drop_stop in R/corpus.R) and input
validation (Category A: a column without text or without words)

↓

The method, on the words or on the document-term matrix. Package errors ->
reject or Category B; package warnings -> translated jamovi notices

↓

Tables (Category B rows on failure, with the specific reason)

↓

Saved columns (.nl_to_rows: one value per participant), only if isNotFilled(),
with setRowNums(rownames(self$data))

↓

Plots (state = what is drawn only)

↓

Key findings, guides and interpretation (texts.R, four questions)

↓

Reproducibility record: versions, seed and R code, never a text
```

-------------------------------------------------------------------------------

# Flujo estadístico

Este flujo constituye la arquitectura lógica oficial de NarrativeLab.

No debe alterarse sin una justificación metodológica.

-------------------------------------------------------------------------------

# 9. Report Generation

Reports should be educational.

Every report should answer four questions.

What happened?

Why?

How should it be interpreted?

What should the researcher do next?

Never report numbers without interpretation.

A blocking condition (missing variable, wrong factor-level count, a model
that fails to fit entirely) is not the same failure as one diagnostic test
failing while the rest of the analysis succeeds. See CODE_STYLE.md §19.1
for the Category A/Category B distinction — the first calls
`jmvcore::reject()`, the second always renders its row as "Not computable"
with a specific footnote. Never silently drop a row.

-------------------------------------------------------------------------------

# Generación del informe

El informe constituye el principal producto del análisis.

Debe ser útil tanto para estudiantes como para investigadores.

Una condición bloqueante no es la misma falla que una prueba diagnóstica
individual que falla mientras el resto del análisis se completa. Ver
CODE_STYLE.md §19.1 para la distinción entre Categoría A y Categoría B —
la primera llama a `jmvcore::reject()`, la segunda siempre renderiza su
fila como "No computable" con una nota al pie específica. Nunca descartar
una fila en silencio.

-------------------------------------------------------------------------------

# 10. Graphical Standards

Graphics are methodological tools.

They are not decorative elements.

Recommended order.

Description of the corpus

↓

Comparison and structure

↓

Relation with the variables of the study

All graphics should maintain a consistent visual identity.

Visual identity comes from jamovi itself, not from a module-level
reimplementation. Every render function signature is
`function(image, ggtheme, theme, ...)`; build the plot on `+ ggtheme` so it
follows the user's own jamovi Theme/Palette settings. Derive fixed colors
(point, line, alert, ref) from `theme$color`/`theme$fill` via a small
`.plotColors(theme)` helper — see AssumptionsLab's `logcheck.b.R` for the
reference pattern. Series colours come from jamovi's palette through `.nl_global_palette()`
(`jmvcore::colorPalette()`); never add a module palette or `plotStyle`
option, which would duplicate jamovi's own Theme and Palette controls. When a manual N-category
scale is needed, apply it via `scale_color_manual()`/`scale_fill_manual()`
placed *after* `+ ggtheme` in the chain — ggtheme's own discrete scale
otherwise silently wins.

-------------------------------------------------------------------------------

# Estándares gráficos

Los gráficos deben apoyar la interpretación metodológica.

Nunca deben incluirse únicamente por motivos estéticos.

La identidad visual proviene del propio jamovi, no de una reimplementación
a nivel de módulo. Toda función de render tiene la firma
`function(image, ggtheme, theme, ...)`; construir el gráfico sobre
`+ ggtheme` para que siga los ajustes de Tema/Paleta que el usuario ya
tiene configurados en jamovi. Derivar los colores fijos (punto, línea,
alerta, referencia) desde `theme$color`/`theme$fill` mediante un pequeño
ayudante `.plotColors(theme)` — ver `logcheck.b.R` de AssumptionsLab como patrón de
referencia. Los colores de las series vienen de la paleta de jamovi
mediante `.nl_global_palette()` (`jmvcore::colorPalette()`); nunca agregar
una opción de paleta o `plotStyle` propia, que duplicaría los controles de
Tema y Paleta de jamovi. Cuando se necesite una escala manual de N categorías, aplicarla
vía `scale_color_manual()`/`scale_fill_manual()` colocada *después* de
`+ ggtheme` en la cadena — de lo contrario, la escala discreta propia de
ggtheme gana en silencio.

-------------------------------------------------------------------------------

# 11. Methodological Interpretations

Every statistical result should include an interpretation.

Interpretations should explain

what,

why,

importance,

limitations,

recommendations.

Never interpret only p-values.

Always explain methodological implications.

-------------------------------------------------------------------------------

# Interpretaciones metodológicas

NarrativeLab is an educational project.

Interpretations therefore have higher priority than numerical results.

-------------------------------------------------------------------------------

# 12. Documentation Standards

All source files must comply with CODE_STYLE.md.

Documentation must explain

purpose,

design,

methodology,

architecture,

limitations.

Comments should answer questions that code alone cannot answer.

-------------------------------------------------------------------------------

# Estándares de documentación

Toda documentación debe mantenerse bilingüe.

English

↓

Spanish

NarrativeLab has two separate bilingual mechanisms — do not confuse
them.

1. **Source comments.** Every `.R`/`.yaml` comment: English, then a
   Spanish `# ES:` block immediately below. Governed by CODE_STYLE.md.
2. **Interface and report.** jamovi's own native i18n mechanism
   (`jamovi/i18n/es.po`). It covers option-panel titles,
   descriptions, result and table headers, and every `.()` string of the
   report (`R/texts.R`). Everything follows jamovi's language setting;
   there is no module language option. See ARCHITECTURE.md §12.

-------------------------------------------------------------------------------

# ES:

NarrativeLab tiene dos mecanismos bilingües separados — no
confundirlos.

1. **Comentarios de código fuente.** Cada comentario `.R`/`.yaml`: inglés,
   seguido de un bloque `# ES:` en español inmediatamente debajo. Regido
   por CODE_STYLE.md.
2. **Interfaz e informe.** El propio mecanismo nativo de i18n de jamovi
   (`jamovi/i18n/es.po`). Cubre los títulos del panel de
   opciones, las descripciones, los encabezados de resultados y tablas, y
   cada string `.()` del informe (`R/texts.R`). Todo sigue el idioma
   configurado en jamovi; el módulo no tiene opción de idioma. Ver
   ARCHITECTURE.md §12.

-------------------------------------------------------------------------------

# 13. Coding Standards

Code must be

Readable.

Modular.

Consistent.

Maintainable.

Avoid duplicated code.

Avoid unnecessary complexity.

Prefer explicit names.

Document methodological decisions.

A small helper (formula-quoting, a `Table$addRow()` wrapper, an HTML
block builder) declared identically as a local closure in two or more
`.b.R` files belongs in `shared-helpers.R` instead, as a top-level `.nl_*()`
function. This is not only style: a formula-quoting bug that crashed on
variable names with spaces went unnoticed for months because one file's
local copy of the fix was simply never written — a duplicated helper is a
duplicated place to forget the fix. Alias it locally
(`qname <- .nl_qname`) rather than rewriting every call site, so the
shared logic still reads with a short name.

-------------------------------------------------------------------------------

# Estándares de programación

El objetivo no es escribir menos código.

El objetivo es escribir mejor código.

Un ayudante pequeño (entrecomillado de fórmulas, un envoltorio de
`Table$addRow()`, un constructor de bloque HTML) declarado idéntico como
closure local en dos o más archivos `.b.R` pertenece en `shared-helpers.R`
en su lugar, como función `.nl_*()` de nivel superior. Esto no es solo
estilo: un bug de entrecomillado de fórmulas que se caía con nombres de
variable con espacio pasó desapercibido por meses porque a un archivo
simplemente le faltaba la copia local del arreglo — un ayudante duplicado
es un lugar duplicado donde olvidar el arreglo. Crear un alias local
(`qname <- .nl_qname`) en vez de reescribir cada punto de llamada, para
que la lógica compartida se siga leyendo con un nombre corto.

-------------------------------------------------------------------------------

# 14. Testing

Before releasing any module verify

□ Compiles correctly.

□ No warnings.

□ No runtime errors.

□ Numerical validation completed.

□ Graphics generated correctly.

□ Interpretations consistent.

□ Documentation updated.

□ Translation verified.

□ User interface reviewed.

□ Plots render correctly under jamovi's default theme and at least one
  other jamovi palette.

□ If any `.a.yaml`/`.u.yaml`/`.r.yaml` text or any `.("...")` string in `R/` changed, `jmvtools::i18nUpdate("es")`
  was run and every new string has a translation.

-------------------------------------------------------------------------------

# Pruebas

Ningún módulo debe considerarse terminado sin completar esta lista.

-------------------------------------------------------------------------------

# 15. Version Control

Every significant modification should include

Description

Reason

Files modified

Potential impact

Future considerations

Maintain a clear project history.

-------------------------------------------------------------------------------

# Control de versiones

Todo cambio debe poder justificarse.

-------------------------------------------------------------------------------

# 16. Scientific Integrity

Never

modify calculations to obtain expected results.

Never

hide methodological limitations.

Never

remove observations without justification.

Always

prioritize methodological transparency.

Scientific integrity has priority over software convenience.

-------------------------------------------------------------------------------

# Integridad científica

La credibilidad del proyecto depende de la transparencia de sus decisiones.

-------------------------------------------------------------------------------

# 17. Release Checklist

Before publishing a new version verify

□ GPL header.

□ Documentation updated.

□ CODE_STYLE compliance.

□ Bilingual comments.

□ NEWS updated.

□ README updated.

□ Version updated.

□ Tests completed.

□ Examples verified.

□ Repository synchronized.

□ `jamovi/i18n/es.po` regenerated if any interface text
  or report text changed (`jmvtools::i18nUpdate("es")`).

□ `R/*.h.R` and `R/00jmv.R` regenerated with `jmvtools::prepare()` after any
  `.yaml` change.

□ Numerical agreement with direct calls to the package of each method confirmed
  (`validation/`).

□ No text of a participant in the R code, the plot states or the saved results.

□ `.jmo` built with `build-jmo.yml` and tried in jamovi (section 19).

-------------------------------------------------------------------------------

# Lista de publicación

Una versión solo se considera lista cuando todos los elementos anteriores han
sido completados.

-------------------------------------------------------------------------------

# 18. Future Development

The scope and the state of each step are in `docs/DESIGN.md` and ARCHITECTURE.md
§14. One pull request per step, each with its tests, its translations, its help
page and its numerical validation.

Every new analysis should integrate seamlessly with the existing project.

-------------------------------------------------------------------------------

# 19. jamovi Packaging

Rules observed in the earlier Lab modules, mostly in ItemSemanticLab; the ones
marked (here) were observed while building this base.

- **Generated files.** `R/*.h.R` and `R/00jmv.R` come from
  `jmvtools::prepare()` and `inst/i18n/es.json` from the build; never edit them
  by hand. The check workflow compares `R/textdesc.h.R` with what the compiler
  writes.
- **`jmvtools::prepare()` needs jamovi (here).** jmvtools 29.3 stops when jamovi
  is not installed. The compiler's `index.js` accepts `--assume-app-version
  28.14.0` to work without it.
- **Same R version.** A .jmo must be built with the R version that jamovi
  bundles, or jamovi rejects it. `build-jmo.yml` installs jamovi and builds with
  its R.
- **Packages missing from jamovi's CRAN copy.** jamovi's compiler may resolve
  dependencies from a frozen copy of CRAN. If a package is missing there, call
  the compiler with `--mirror`, as ItemSemanticLab does for edgemodelr. For
  jamovi 28.21 (R 4.6) that copy is the Posit snapshot of 2026-05-11, and it has
  quanteda 4.4, quanteda.textstats 0.97.2, rainette 0.3.3, stm 1.3.8 and seededlda
  1.4.3, all with Windows binaries, so `--mirror` is not needed for them.
- **Weight of the dependencies (here).** Measured on 2026-12-25 with jamovi 28.21: with every
  library of the plan the .jmo weighs 14.6 MB and takes 31.9 MB once installed, with 26 packages
  besides the module. rainette and what only it needs (shiny and httpuv the heaviest) are about
  half of it. The estimate of the plan, 43 MB, was too high: jamovi already brings igraph,
  ggplot2, data.table and others. `build-jmo.yml` writes the table of each build in the summary of
  its run.
- **jamovi removes the data of the packages (here).** The compiler leaves out the `data/`
  folder of every package it puts in the .jmo. A function that reads the data of its own package loads and
  then fails, only in jamovi. It happened with `stopwords::stopwords()`, and it will happen with
  `nsyllable()` in English, hence with `textstat_readability()`. The module carries what it needs
  in its own code (`R/stopword-lists.R`), and `test-audit.R` rejects those calls.
- **Loading in jamovi (here).** `build-jmo.yml` loads every package of the .jmo with the R that
  jamovi bundles and with jamovi's own library, and asks each library for a known answer (`R/library-checks.R`). It proves that the packages
  load and calculate, not that the panel and the results look right: that is checked
  by hand in jamovi.
- **macOS (here).** The .jmo is built and loaded in jamovi on Windows only. macOS runs the tests of the package; its .jmo is built by the jamovi
  library, which builds every platform, and is checked there by hand before it is announced.
- **Versions of the tests (here).** `jamovi-check.yml` uses jamovi's copy of CRAN
  (2026-05-11) on Linux and Windows. Change the date there when jamovi changes its copy.
- **Licences (here).** A library enters DESCRIPTION together with its line in
  `docs/LICENSES.md`; `test-audit.R` checks it.
- **A new analysis** is added to `example_options()` in `tests/testthat/test-audit.R`, and from then on
  every rule of jamovi's reviews is checked on it.
- **Tables are filled in `.run()`.** `.init()` receives header-only data.
- **`compilerMode: tame`** in every hand-written `.u.yaml`.
- **`permitted` in every `VariableSupplier`**, with all the types its boxes accept. jamovi does not
  take them from the `.a.yaml`, and long texts are of type ID: without `id` they cannot be moved.
- **Ribbon icon and help in the .jmo.** jmvtools does not copy `jamovi/icons/`
  nor `jamovi/docs/`. `build-jmo.yml` adds both; after a local build run
  `Rscript tools/add_menu_icons.R NarrativeLab_<version>.jmo` for the icon.
- **After installing a .jmo over an open jamovi,** restart jamovi before judging
  a change: the engines keep the old R code.

-------------------------------------------------------------------------------

# 19. Empaquetado en jamovi

Reglas observadas en los módulos Lab anteriores: los archivos generados no se
editan a mano; `jmvtools::prepare()` necesita jamovi instalado o
`--assume-app-version`; el .jmo se compila con la versión de R de jamovi; un
paquete ausente de la copia de CRAN de jamovi se resuelve con `--mirror` (no hace falta
para quanteda, quanteda.textstats, rainette, stm ni seededlda: están en la copia
del 2026-05-11 que usa jamovi 28.21); con todas las librerías del
plan, el .jmo pesa 14,6 MB y ocupa 31,9 MB instalado (medido el 2026-12-25 con jamovi 28.21);
el compilador quita los datos de los paquetes que incluye,
así que el módulo lleva dentro los que necesita (`R/stopword-lists.R`); `build-jmo.yml` carga cada paquete con el R de jamovi y ejecuta la Comprobación de la instalación;
una librería entra en DESCRIPTION junto con su línea en `docs/LICENSES.md`; el icono y
la ayuda se añaden al .jmo después de compilar; y hay que reiniciar jamovi tras
instalar una versión nueva.

-------------------------------------------------------------------------------

# Final Statement

NarrativeLab is designed to become a reference for turning texts into measurable
variables through transparent, reproducible and educational software.

Every contributor shares the responsibility of preserving these principles.

-------------------------------------------------------------------------------

# Declaración final

NarrativeLab aspira a convertirse en una referencia para convertir textos en
variables medibles mediante un software transparente, reproducible y educativo.

Todo desarrollador que contribuya al proyecto comparte la responsabilidad de
preservar estos principios.

-------------------------------------------------------------------------------

End of document.
