# NarrativeLab: design decisions

This document records what the module does, why, what is decided and what is not. The
architecture is in [`ARCHITECTURE.md`](../ARCHITECTURE.md), the rules of the code in
[`CODE_STYLE.md`](../CODE_STYLE.md), and the changes in [`NEWS.md`](../NEWS.md).

## Purpose

To study texts as a research strategy from a quantitative approach: turn open answers,
interviews and narratives into measurable variables, and relate them to the rest of the
data of the study.

## The path of the module

| Step | Question | State |
| --- | --- | --- |
| Corpus | What is a document, what is a word, what is left out? | Built |
| 1. Describe | How large is the corpus, and what does it hold? | Built: Text Description and Words in Context |
| 2. Compare groups | Which words tell the groups apart, and by how much? | Built: Compare Groups |
| 3. Structure | Which lexical worlds or topics organise the texts? | Built: Lexical Worlds, Topics and Variables |
| 4. Measure | How much of a construct does each participant express? | Built: Guided Constructs, Emotions and Categories, and Single Case (change of one person) |
| 5. Relate | Do the scores go with the other variables? | Built inside each analysis, and saved columns |

### Decided (2026-12-25)

- **Structure has three methods**, each for a different situation:
  - *Reinert's descending hierarchical classification* (rainette): a few long
    interviews.
  - *Structural topic model* (stm): many texts, with variables of the participants.
  - *Seeded topics* (seededlda): constructs that the researcher defines with words.
- **quanteda is the internal engine**, not an analysis by itself.
- **Nothing that already exists in jamovi is repeated.** Before a method is added, the
  jamovi library and the modules on GitHub are checked, and the result is written here.
- CRAN packages only, without Python and without pretrained models in this version.
- Texts in Spanish and in English.
- Teaching is central, and so are the graphics: they are part of each analysis, not an
  addition at the end.

### Decided in phase 0 (2026-12-25)

- **All the libraries go in**, rainette included: the installer weighed 14.6 MB with them (25 December 2026; 25.8 MB and 59.9 MB installed with 35 packages on 26 December, version 0.9.0: rainette
  brings shiny and httpuv, which it imports)
  (DEVELOPER_GUIDE.md §19).
- **Licences:** [`LICENSES.md`](LICENSES.md) answers each library and each language resource. The
  lemmas will come from FreeLing (Spanish) and WordNet (English). The NRC lexicon stays out until its author
  gives permission.
- **The libraries are checked in the build**, not in the menu: `load-in-jamovi.R` loads them with the R of jamovi and asks each one for a
  known answer (`R/library-checks.R`). The *Installation Check* analysis of the development versions left the module in 0.9.1.
- **stm starts with the spectral method.** With 24 short texts on two separate themes it recovered
  them with 40 of 40 seeds; the LDA start missed them with 3 of 4.
- **Seeded constructs need several seed words.** On the same texts, with two words per construct the
  two constructs came out exchanged with 2 of 40 random seeds; with four words, with none. Phase 4 has to
  warn about it.
- Networks are drawn with igraph and ggplot2, without ggraph.

### Decided in phase 1 (2026-12-26)

- **Two analyses, not one:** Text Description says how much; Words in Context, how a word is used.
- **What quanteda does, quanteda does.** MATTR, TTR, entropy, frequencies, co-occurrences and collocations are
  compared with it in the tests. MTLD is ours, because quanteda has none.
- **Syllables are counted with rules of the module.** jamovi leaves out the dictionary that quanteda's
  formulas use (DEVELOPER_GUIDE.md §19). Spanish: 143 words divided by hand, all right. English: a heuristic
  tested on texts it was not tuned with, with more than 95 % of the words right.
- **A frequent word shows its people.** The tables say how many people use it and how much is of one person,
  because the words of one person are not independent. For the same reason z is not offered as a test.
- **Turns are separated by a mark** (`.nl_turn`), so that no group of words or sentence joins two turns.
- **Passages are off** until the user asks for them, with a notice that they are saved in the .omv.

### Decided in phase 2 (2026-12-26)

- **The unit of the test is the person.** Groups: whole people are shuffled. Moments: the interviews within each
  person. The statistic is the difference of the pooled rates divided by its error between people, so it holds also
  when the groups speak different amounts (Chung and Romano, 2013). `keyperm` (CRAN) shuffles documents too, but does
  not divide by the error nor compare within people, so the calculation is ours.
- **The interval is a jackknife over people.** In the simulations it holds the true value 94 to 96 % of the times; the
  linear approximation, 90 to 96 %.
- **G² and chi-square have no p.** They equal quanteda.textstats, and a note tells how many words they would mark.
- **The words are chosen on the whole corpus**, never by looking at the groups.
- **More than two groups:** each one against the rest, in one correction.
- **What is compared decides the document,** so the analysis does not ask for *A document is*.
- **`si` and `cada` join the Spanish stop words**: Snowball has their English pairs (*if*, *each*). Numbers (*dos*) stay,
  because they can mean something; the user can add them.
- Not built: whether a change differs between groups (group by moment).
- Keyness was not found in any module of jamovi (search of 2026-12-26).

### Decided in phase 3 (2026-12-26)

- **The classes are the ones of rainette**, called as they are. rainette signals its progress (progressr), and that signal is
  where jamovi can stop it: in the segments, the divisions and the crossing of the double one. A loop of our own, one
  division at a time, was tried and left out: rainette keeps the segments in the order of its last division, and
  without that order some classes changed.
- **The words of a class have no p.** The classes were built with them, so it would always be small. χ² counts segments, like
  the percentages beside it; `rainette_stats()` counts uses.
- **A second classification, with segments 1.5 times longer, measures how much the classes depend on that choice.** The limits
  of the sentence (80 % steady, 60 % half) are ours and are only a way of saying the percentage, which is always given.
- **The comparison of groups is by people**, with the mean of their parts and `.nl_shuffles()`. The classes are made without
  the groups, so shuffling afterwards is fair. Holm, because the classes are few.
- **The unbalanced solution** (80 % or more in one class) gives a warning with a cause: short texts, one person, or other.
- jmvrainette is cited in the help and the README. No other module of jamovi with Reinert was found (2026-12-26).

### Decided in phase 4 (2026-12-26)

- **The variables do not enter the topic model.** With them, stm draws the scores of each person towards their group, and the test finds
  in part what the model put there: up to 13.8 % of false positives in our simulation (`validation/topic_false_positives.R`).
- **The test is by people** (`R/effects.R`): one mean per person, shuffling with the effect of the other variables in place (Freedman and Lane),
  HC3 intervals, Holm in each question. The usual one of stm, which counts texts, gave 20 to 25 % with four texts per person; ours, about 5 %.
- **One model for all the interviews**, never one for each moment: two models have different topics, and cannot be compared.
- **stm goes in chunks of five steps**, because it only prints with cat and gives no signal where jamovi could stop it. The result differs from
  a single run by less than 1e-10.
- **seededlda is run several times, and the run most like the others is shown.** It cannot be stopped inside a run, and a run can lose a
  construct: 2 to 20 % of them with the example stories, against none of the 80 chosen this way (`validation/construct_runs.R`). A mean of the
  runs was left out, because no run of seededlda gives it and it could not be reproduced with its own code.
- **A seed word is always counted**, also when it is a stop word or few texts have it: the user asked for it.
- **Agreement with its seeds** is given for each construct, because a stable score can be of something else.
- **The constructs are cut into segments by default**: the usual text is a long interview. A short answer stays whole.
- The seed words are single words. A name with a space would need the texts to be tokenised in another way.

### Decided after the tests in jamovi (2026-12-26)

- **A Text carries its title as its first line**, in bold, because the export to PDF and Word leaves out the title of a Text.
- **What is saved with a table names no word:** it uses the places of the words, so that the file never holds more than what is shown.

### Decided in phase 5 (2026-12-26)

- **Emotions and Categories uses only the dictionary of the user.** No emotion lexicon is inside the module or the repository until there is
  written permission.
- **Single Case leaves the calculations to SingleCaseES and scan**, and does not rewrite them. Its own part is putting the sessions in order,
  choosing which baseline each phase is compared with, and saying what each design allows.
- **The baseline is the phase of the first session of each person.** A baseline that comes back is the one of the phase after it.
- **The randomisation test is off** until the user says that the start was drawn at random: without a draw its p means nothing.
- **The regression takes the sessions as independent by default.** With autocorrelation it finds false changes, and the AR(1) correction is
  worse in short series (`validation/single_case.R`). Both are said in the report.
- **With one person nothing is attributed to the phase**, except with a design that allows it.

### Decided in phase 6 (2026-12-26)

- **The Method Guide reads and counts, and shows nothing of what the texts say.** Its limits are those of `validation/sample_size.R`, made with
  four clearly different topics, so they are told as a minimum.
- **The manual quotes numbers of the module**, obtained with `tools/manual_cases.R`; run it again when a calculation changes.
- **Phase 6 is closed by a person outside the project** who completes one case in each language with the help alone (`docs/manual/revision.md`).

### Texts of the report (2026-12-26)

- **Fixed and dynamic text are apart.** Fixed is what never changes with the data: `R/help-texts.R`, one option, and later
  jamovi's help panel. Dynamic is what is written with the data: `R/interpret.R`, a block under each group of results.
- **The depth is the one of AssumptionsLab** (result, why it matters, caution, decision). There the interpretation mixes
  fixed paragraphs with the ones of the data; here it does not.
- **The helps are on by default**, as in AssumptionsLab, until the panel exists.

**Rule for every analysis of the module, built or to come** (asked for by the author, 2026-12-26):

1. The option is called *Helps*, without parentheses, and its box, *Report Content* («Contenido del reporte»).
2. The interpretation goes to the depth of Compare Groups: named paragraphs with what was found, what each side or class
   says and in how many people, how far it can be trusted, what is shared and what to do next.
3. Every abbreviation or symbol of a table has a name in the table and a note that explains it, also with the helps hidden.
4. Every plot has its own interpretation under it (`<plot>Reading`), with what can be seen in it with these data.
5. The report closes with a conclusion, which includes *For your report*, and a Method paragraph written from what the run did, as in
   ItemSemanticLab. Key findings, at the start, holds neither of them.
6. The columns of a table fit in the results panel, and each column has the same decimals.

`test-audit.R` checks 1, 4 and 5 in every analysis.

### Pending

- Lemma tables: build them from the original files when the option enters the panel.

## What already exists in jamovi

| Module | What it offers | Consequence |
| --- | --- | --- |
| [jmvrainette](https://github.com/hgisaac/jmvrainette) | Reinert's method with rainette; on GitHub, not in the jamovi library | NarrativeLab offers Reinert too and cites it. It cannot be called the first in jamovi |
| [wowordcount](https://github.com/gdc0000/wowordcount) | Counts the words of a dictionary of the user | A simple dictionary count alone would repeat it. It is in the jamovi library: *Emotions and Categories* cites it |
| [MEDA](https://sebastien-le.github.io/medasite/index.html) | Describes the categories of a variable by their words (FactoMineR); in the jamovi library | *Compare Groups* cites it and tests by people |
| snowLatent | Word cloud, among analyses of latent classes; in the jamovi library | A word cloud alone would repeat it |
| [Jamovi-TM](https://github.com/ps0101/Jamovi-TM) | Text mining with tm, word cloud | A word cloud alone would repeat it |

Search of 2026-12-25, repeated on 2026-12-31 before 1.0.0 (88 modules in the library, by their descriptions). NarrativeLab is not
the first module for texts in jamovi and must not be presented so. Repeat the search before each new method.

## Decisions

### Texts and documents
- **Two ways in (decided 2026-12-26).** Interviews are pasted in a box, which is the first choice of
  the panel, because researchers have transcripts and not a column. The open answers of a survey are
  a column. The code of each person links the box with the data.
- **Marks:** `###` and a code open a person; `### P01 | 2` or `### P01 | after`, another interview of the same
  person; `### P01 | 8 | B`, the phase of a session, kept for the single-case analysis of phase 5;
  `E:` and `P:` say who speaks. Two things were adjusted for real transcripts. The labels are
  two lists that the user can change, because *P:* is the participant in some and the question
  (*pregunta*) in others, and the tables show who was taken for whom. And a single `#` does not open a
  person, because an answer can start with a hashtag; it gives a notice.
- **Nothing is dropped in silence:** each line that belongs to no one is named by its number. Notices
  never quote what was said.
- **The unit is a person or an interview**, chosen by the user, in the box and in the column. Saved
  with one row per person, there is one column per interview.
- **Interviews of one person are not independent.** Every document keeps its `person` and `moment`.
  From phase 2 on, a test between documents must use them (compare within the person, permute whole
  people, or refuse), and must never count two interviews of a person as two people.
- **The limit of the box is 900 KB.** jamovi sends the options to its R engine in one nanomsg message, and
  the engine keeps the default maximum of 1 MB (`engine/coms.cpp` sets no other). A test program with
  the same library received 1024 KB and lost 1025 KB. The editor itself is not the limit: in Chromium,
  890 KB are pasted in less than 0.1 s, and R reads and splits 1 MB in about 1.5 s.
- **Each analysis keeps its own copy of the text**, because jamovi has no option shared between analyses. A
  button copies the interviews from another analysis, so they are pasted once. The .omv grows with each copy,
  and correcting one copy does not correct the others.
- In a column, a document is a row or, with *Participant ID*, all the rows of a participant
  joined in the order of the data. A row without an identifier stays as a document of its own, with a
  notice.
- The number of words, the distinct words and the length count every word; stop words are
  left out only of what is counted afterwards.
- The stop words are the Snowball list of the language. It holds pronouns and negations, which
  a study of narratives may need, so there is a box to keep words and another to add them.

### Saved columns
- One value per participant, on their first row; the other rows stay empty, so that no
  person counts twice in an ANOVA, a regression or a correlation.

### Example texts
- They are synthetic, because no interview with permission to be published was available, and
  they say so in three places: their name and description in the Data Library, the first column
  of every row, and the documentation.
- The structure put in on purpose is documented and is a column of the data, so that a user, or
  a test, can compare what an analysis finds with what is there.
- CSV and not .omv, as in most of the Lab modules. UTF-8 with a byte order mark: jamovi guesses the
  encoding from the first 4096 bytes. `age` and `satisfaction` have 50 or more different values
  because jamovi's CSV reader takes whole numbers with fewer than that as nominal.
- They show how the methods work. They do not validate them: real texts are less tidy.

### Privacy
- The reproducibility record, the plot states and the saved results never hold the text of a
  participant. A result that shows passages will be off by default.

### Interface
- Every analysis opens with the same options (the texts, Participant ID, Text Preparation) and
  ends with *Save to the Data Set* and *Report Content*.
- A slow method starts with a button; light counts run at once.

## The common structure of the Lab modules

Reviewed on 2026-12-25 in AssumptionsLab, DataQualityLab, EGAnetLab, FiabilityLab,
ItemSemanticLab, MokkenLab, PLSsemLab and ThurstoneLab.

- **Documents:** README, ARCHITECTURE, CODE_STYLE, DEVELOPER_GUIDE, CONTRIBUTING, NEWS,
  CITATION.cff, .zenodo.json, inst/CITATION and a master document or bibliography in `docs/`.
- **Code:** one `.b.R` per analysis, `R/shared-helpers.R` with a two-letter prefix per module
  (`.al_`, `.dq_`, `.el_`, `.fl_`, `.is_`, `.mk_`, `.pl_`, `.tl_`; here `.nl_`), and, except in
  FiabilityLab, report text in `R/texts*.R`.
- **Language:** sources in English, Spanish in `jamovi/i18n/es.po`, comments in both.
- **Report:** key findings, choices explained, guides, interpretation and reproducibility
  record, in a *Report Content* box.
- **Image:** icon of 74 x 44 for the ribbon, light and dark logos, blue `#6B9DE8`, amber
  `#E6AC40`, grey `#9F9F9F`.
- **Checks:** `jamovi-check.yml` in all of them.

## What comes from ItemSemanticLab

| Part of ItemSemanticLab 1.10.0 | Here | Why |
| --- | --- | --- |
| Governance documents | Adapted | Common rules kept; the domain sections rewritten |
| Translation, Markdown, notices, guides (`shared-helpers.R`) | Reused | They do not depend on the subject |
| Cleaning of texts (`.is_clean_text()`) | Adapted | It cleaned one editor text; now a whole column |
| Report Content box, saved analysis record, help panel | Adapted | The record names the columns and never copies the texts |
| Check workflow, UI compiler script, icon script | Adapted | Without the model steps |
| Plots, permutation tests, saved results (`.is_memo()`) | Later | Ported with the first analysis that needs them |
| Text editor in the panel (`items-editor.js`, brace) | Adapted | The box of the interviews: one editor, saves on pasting, has a size limit |
| GGUF models, edgemodelr, NLI, `models.csv` | Removed | The module has no pretrained model |
| Factor model, DIF, semantic factor analysis, SJT, definitions | Removed | They belong to scale items |
| Validation scripts, example data, screenshots | Removed | They describe the other module |

The .jmo build for Windows comes from DataQualityLab, because ItemSemanticLab has none, and the
saved columns follow MokkenLab.

---

# Resumen en español

**Propósito.** Estudiar textos como estrategia de investigación desde lo cuantitativo:
convertir respuestas abiertas, entrevistas y narraciones en variables medibles y
relacionarlas con el resto de los datos.

**Decidido.** El paso de estructura tiene tres métodos: Reinert (rainette) para pocas
entrevistas largas, stm para muchos textos con variables y seededlda para constructos que
define el investigador. quanteda es el motor interno. No se repite nada que ya exista en
jamovi. Solo paquetes de CRAN, sin Python ni modelos preentrenados en esta versión. Textos en
español e inglés. La enseñanza y los gráficos forman parte de cada análisis.

**Decidido en la fase 0.** Entran todas las librerías, también rainette: el instalador pesa 14,6 MB.
Las licencias están respondidas en `LICENSES.md`: los lemas vendrán de FreeLing (español) y WordNet
(inglés), y el diccionario NRC queda fuera hasta tener permiso. La Comprobación de la instalación
muestra en jamovi que cada librería funciona y sale del menú antes de la 1.0.0. stm usará el inicio
espectral, que recuperó los temas de prueba con todas las semillas. Los constructos guiados necesitan
varias palabras semilla: con dos salieron intercambiados en 2 de 40 ejecuciones.

**Decidido en la fase 1.** Dos análisis: la Descripción de los textos dice cuánto, y Palabras en contexto,
cómo se usa una palabra. Los cálculos se comparan con quanteda en las pruebas. Las sílabas se cuentan con
reglas propias, comprobadas con una lista revisada a mano, porque jamovi deja fuera el diccionario de
quanteda. Las tablas dicen cuántas personas usan cada palabra. Una marca separa los turnos, para que ningún
grupo de palabras una dos. Los pasajes solo salen si el usuario los pide.

**Decidido en la fase 2.** La unidad de la prueba es la persona: entre grupos se barajan personas completas y entre
momentos, las entrevistas de cada persona. El intervalo sale de la variación entre personas. G² y chi-cuadrado se
muestran sin p. «si» y «cada» pasan a ser palabras vacías; los números, no.

**Decidido en la fase 3.** Mundos léxicos llama a rainette tal cual, así que las clases son las suyas, y jamovi puede
detenerlo en cada división. Las palabras de una clase no llevan p, porque las clases se hicieron con ellas. Los grupos
se comparan por personas. Una segunda clasificación dice cuánto dependen las clases de la longitud de los segmentos. Si
casi todo cae en una clase, un aviso da la causa probable.

**Decidido en la fase 4.** Las variables no entran en el modelo de temas, porque acercan las puntuaciones a los grupos y la prueba
hallaría lo que el modelo puso. La prueba cuenta personas y no textos: unos 5 % de falsos positivos, frente a un 20 a 25 % de la habitual.
Hay un solo modelo para todas las entrevistas. seededlda usa azar y a veces pierde un constructo, así que se ejecuta varias veces y se
muestra la ejecución más parecida a las demás. Una palabra semilla siempre se cuenta. Cada constructo dice cuánto sigue a sus semillas.

**Decidido en la fase 5.** Emociones y categorías usa solo el diccionario del usuario. Caso único deja los cálculos a SingleCaseES y scan.
La línea base es la fase de la primera sesión de cada persona. La prueba de aleatorización está apagada hasta que el usuario diga que el inicio
se sorteó. La regresión toma las sesiones como independientes: la corrección AR(1) se equivoca más en series cortas.

**Tras las pruebas en jamovi.** Cada texto lleva su título dentro, porque al exportar a PDF jamovi lo deja fuera.

**Textos del informe (2026-12-26).** El texto fijo y el dinámico van separados. Fijo es lo que nunca cambia con los
datos: vive en `R/help-texts.R`, se muestra u oculta con una sola opción y pasará al panel de ayuda de jamovi.
Dinámico es lo que se escribe con los datos: `R/interpret.R`, un bloque debajo de cada grupo de resultados. La
profundidad es la de AssumptionsLab (resultado, por qué importa, cautela y decisión), pero allí la
interpretación mezcla párrafos fijos con los del dato, y aquí no. Las ayudas están encendidas por defecto, como en
AssumptionsLab, hasta que exista el panel.

**Norma para todos los análisis del módulo, hechos o por hacer** (pedida por el autor, 2026-12-26): la opción se llama
«Ayudas», sin paréntesis, y su caja, «Contenido del reporte»; la interpretación llega a la profundidad de Comparar grupos; cada
sigla o símbolo de una tabla tiene un nombre en ella y una nota que lo explica, también con las ayudas ocultas; cada gráfico
lleva debajo su propia interpretación; el informe cierra con una conclusión, que incluye «Para su informe», y un párrafo de
método escrito con lo que hizo la ejecución; y las tablas caben en el panel, con los mismos decimales en cada columna.

**Pendiente.** Construir las tablas de lemas cuando la opción entre en el panel.

**Entrada de los textos (2026-12-26).** Las entrevistas se pegan en una caja, que es la primera opción;
las respuestas abiertas son una columna. `###` y un código abren cada persona; `### P01 | 2`, otra
entrevista suya; `E:` y `P:` dicen quién habla. Las etiquetas se pueden cambiar, porque «P:» es el
participante en unas transcripciones y la pregunta en otras. La caja admite 900 KB, porque el motor de
jamovi pierde los mensajes de más de 1 MB. Cada análisis guarda su copia del
texto; un botón la trae de otro análisis, para pegarlo una sola vez.

**Unidad.** Un documento es una persona o una entrevista. Las entrevistas de una misma persona no son
independientes: desde la fase 2, toda prueba entre documentos debe tenerlo en cuenta. En una columna, un
documento es una fila o, con el ID del participante, todas sus filas unidas.
Cada columna guardada lleva un valor por persona, en su primera fila.

**Privacidad.** El código R, los gráficos y los resultados guardados nunca contienen el texto
de un participante.

**De ItemSemanticLab** se reutilizan la traducción, los avisos, las guías y las reglas de los
documentos; se adaptan la limpieza de textos, el informe y los flujos de trabajo; y se retiran
los modelos, el NLI y toda la parte de ítems de escala.
