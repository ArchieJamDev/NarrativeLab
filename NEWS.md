# NarrativeLab 1.0.0

First published version.

* Nine analyses in English and Spanish: *Method Guide*, *Text Description*, *Words in Context*, *Compare Groups*, *Lexical Worlds*,
  *Topics and Variables*, *Guided Constructs*, *Emotions and Categories* and *Single Case*.
* A manual with one solved case for each analysis (`docs/manual/`, also inside the module) and eight synthetic example data sets.
* The documentation cites the earlier jamovi modules for texts (wowordcount, MEDA, jmvrainette).
* No pretrained model and no download; no text leaves the computer.

# NarrativeLab 0.9.1 (development)

* The interviews and the dictionary are limited together: when both do not fit in what jamovi can send, the panel says by how much.
* Constructs without any seed word and categories without any use are not calculated; their tables say so.
* New icon and logo.
* The *Installation Check* left the menu; the build checks the libraries.
* The module says whom it is for and where ItemSemanticLab begins.

There are no versions 0.7 or 0.8: the plan gave phase 6 the number 0.9.0.

# NarrativeLab 0.9.0 (development)

* New analysis: *Method Guide*. It says which analysis answers a question, what it needs and, with the texts in front, whether they are enough.
* The limits of the warnings come from simulations (`validation/sample_size.R`): *Topics and Variables* and *Guided Constructs* warn with fewer
  than 500 words that count for each topic, and *Lexical Worlds* with fewer than 100 segments.
* A manual with one solved case for each analysis, in Spanish and in English (`docs/manual/`, also inside the module).
* From a review of two printed reports of 0.6.0:
  * Tall plots fit on a page with their title.
  * *Emotions and Categories*: the plot without groups is titled as of the texts, its reading compares the numbers and not the positions, the
    tables cite their references, and several sentences are clearer.
  * *Single Case*: long lists of words are cut into lines in the equivalent code; with no direction said, the overlap is told for the side where
    most sessions go; the figures of the warning on the AR(1) regression now match the simulation.

# NarrativeLab 0.6.0

* New analysis: *Emotions and Categories*. The researcher writes a dictionary of categories, and it counts how much of each one there is,
  leaves out the denied words, says how much of the dictionary was found, and follows the change along the texts, between moments and
  between groups. No emotion lexicon comes inside the module.
* New analysis: *Single Case*. It follows each person along their sessions and compares the phases: the size of the change, how apart
  the phases are (NAP, Tau-BC), a regression by phases and, when the start was drawn at random, a randomisation test. It uses SingleCaseES
  and scan, and says what each design allows to conclude.
* The regression by phases finds false changes when neighbouring sessions resemble each other, and the report says so
  (`validation/single_case.R`).
* New example data: 42 diary entries of 3 people before and during a workshop, in Spanish and in English. The box of interviews takes
  `### person | session | phase`.

# NarrativeLab 0.5.1

* *Topics and Variables* no longer closes jamovi's engine when several numbers of topics are compared: the plot of the comparison had two
  colour scales and could not be drawn. In every analysis, a plot that cannot be drawn now leaves a message in its place and
  the rest of the report stays.
* Before an installer is published, every analysis runs with the example data, its plots and its saved state in the R that jamovi bundles for Windows.
* *Guided Constructs*: the example has more seed words for the emotional burden, and its score now follows them. When a construct goes away from its
  seed words and each segment takes the previous one into account, the report says that this option can be the cause. The tables name each construct
  only once.

# NarrativeLab 0.5.0

* New analysis: *Topics and Variables*. It finds what many texts speak of with a topic model (stm), says how well each topic holds
  when some people are missing, and helps to choose how many. It tests which topics go with the variables of the people, their
  crossings and the time between interviews.
* The test counts people and not texts. In simulations without differences it gives about 5% of false positives, against up to 25%
  of the usual one (`validation/topic_false_positives.R`).
* The part of each topic can be saved in the data set, by text or by interview.
* New analysis: *Guided Constructs*. The researcher writes some seed words of each construct, and seededlda measures how much each
  text speaks of it. It says which seeds were found and in how many people, whether the score still follows them, how stable it is, which
  constructs go with the variables or with time, and how they change from the start to the end of the texts. The sequential version
  is an option.
* seededlda draws random numbers, and in our tests up to 20% of the runs lost a construct. The model is fitted several times and the run most
  like the others is shown: none of the 80 chosen this way lost one (`validation/construct_runs.R`).
* *Insert example interviews* also writes three constructs with their seed words.
* From a review of a printed report of 0.4.0: a notice says that each row counts as a different person when no participant ID is given.
  With several groups, the table and the plot of *Compare Groups* show the words of each group first. The names of the word network
  are no longer crossed by its lines, the typical fragments no longer begin or end with loose marks, and plurals, percentages and
  sentences with only one case are written well.

# NarrativeLab 0.4.0

Phase 3, Structure: the ways of speaking.

* **New analysis, *Lexical Worlds*:** Reinert's method, with rainette, for a few long texts. Simple and double
  classification, tree of the classes with their words, typical fragments (only when asked for), how much each person speaks in each
  class, and a comparison of groups or interviews that shuffles whole people. The main class and the part of each class
  can be saved in the data set. It warns when almost everything falls into one class, with the likely cause.
* **Deeper interpretations, in every analysis.** *Compare Groups* now says what the words of each side tell together and how many people
  they reach, which differences are firm, small or of a few people, what the sides share, which words set them apart and what
  the design allows concluding. The helps explain how to weigh a difference, with an example of reading. *Lexical Worlds* follows the same pattern.
* **Each plot has its own interpretation** under it, written with what can be seen in it with your data.
* **Conclusion and Method paragraph** at the end of every analysis. *For your report* moves there from the key findings.
* **No abbreviation without its meaning:** TTR, MATTR, MTLD, entropy, SD, INFLESZ, lambda, z, G² and χ² have a name in the table and a note that explains them.
* The values of each document are two tables, vocabulary and readability, so that no column is cut; the measures have the same decimals.
* New option in *Compare Groups*: passages with the words of each group, off by default.
* The option for the fixed text is now called *Helps*.
* **Corrected after the test of 0.3.0 and 0.3.1 in jamovi 28.21:** the plots of *Compare Groups* grow with the number of
  groups, so that the words no longer overlap; a value that does not exist is an empty cell and not NaN; every text
  carries its title inside, because jamovi leaves it out of a PDF; the line before the R code is no longer cut; showing one more plot does
  not repeat the shuffles; the moments go in their order in the table; the texts left out because they are empty are
  said; and small numbers are no longer written as 0.0.

## Internal changes

* `R/reinert.R` calls rainette and lets jamovi stop it at each division, through the progress that it signals.

# NarrativeLab 0.3.1 (development)

The texts of the report, with the depth of AssumptionsLab.

* **Interpretation of your results:** under each block of results, a text written with your data: what was
  found and in how many people, what it means here, how far it can be trusted and what to look at next. It
  changes with the data and can be turned off.
* **For your report:** sentences with the numbers, ready to be adapted, in *Text Description* and *Compare Groups*.
* **Helps (fixed text):** one option shows or hides everything that never changes with the data: what the analysis is
  for, how to read each table, why it matters, what to report and the explanation of your choices. It replaces
  *About your choices* and *How to read each table*, and it is on until jamovi has a panel for these texts.
* The guides go after the results they explain, and no longer before all of them.
* A warning when the texts seem to be in the other language: the stop words and the readability would be wrong.
* **Corrected:** in *Words in Context*, one word that was not in the texts stopped the analysis.

## Internal changes

* `R/help-texts.R` holds the fixed text and `R/interpret.R` writes the interpretations, with the texts of
  `R/texts.R`. `test-interpret.R` checks each sentence with data whose answer is known.

# NarrativeLab 0.3.0 (development)

Phase 2, Compare.

* **New analysis, *Compare Groups*:** the words that tell groups of people, or the interviews of the same people,
  apart. Log-ratio with an interval, a test that shuffles whole people (or the interviews of each person),
  two corrections for many words, similarity between groups and three plots.
* G² and chi-square, the usual keyness, are shown only as a description. In simulations without differences their
  p called 21 to 34 % of the words different; the test by people, 5 % or less.
* Spanish: *si* and *cada* are stop words, as *if* and *each* already were in English.
* *Text Description*: in the plot of the change, the names of two people with close values no longer hide each other.

## Internal changes

* `R/compare.R` calculates; `validation/compare_false_positives.R` repeats the simulations.
* Matrix, which comes with R, is now called directly.

# NarrativeLab 0.2.0 (development)

Phase 1, Describe.

* *Text Description* adds the most frequent words, or groups of two and three words, with their rate per
  1000 words, how many people use them and by group; the variety of the vocabulary (TTR, MATTR, MTLD,
  entropy); and readability (Szigriszt-Pazos with the INFLESZ scale in Spanish, Flesch in English).
* Plots of the frequencies, of rank and frequency, of the documents and of the change between interviews.
* MATTR, MTLD, entropy and readability can be saved in the data set.
* **New analysis, *Words in Context*:** where the words you look for appear, the words near them, their
  passages (only when asked for), the words that go together and a network of words.
* *Use the ones of the other analysis* fills the box with the interviews pasted in another analysis.
* Groups of words and sentences never cross from one turn, row or interview to the next.

## Internal changes

* `R/measures.R`, `R/frequencies.R` and `R/context.R` calculate, `R/plots.R` draws; none depends on jmvcore.
* The syllables are counted with rules of the module, tested against a list revised by hand, because jamovi
  leaves out the dictionary that quanteda uses.

# NarrativeLab 0.1.3 (development)

Corrections after the first use of the box inside jamovi (28.21).

* *Text Description*: the notice about the interviews saved in the file is shown whole; it was cut at
  the edge of the panel. The boxes for words and labels use the width of the panel.
* The lists of labels are shorter, so that they can be read whole. *Moderator*, *Question*,
  *Respondent* and other whole words that can only be one side are recognised without being listed.
* The equivalent R code has short lines: a long one was cut in the exported PDF.

# NarrativeLab 0.1.2 (development)

* **Interviews are pasted in a box.** *Text Description* reads transcripts with `###` and a code before each
  person and a label at the start of each turn (`E:` asks, `P:` answers; the labels can be changed). It
  shows the people, turns and words it recognised, and names the lines that belong to no one. The
  turns of the interviewer are left out unless the user keeps them. A column of the data is still
  the way for open answers.
* **Several interviews of one person:** `### P01 | before`, `### P01 | after`, or a column *Interview or
  Moment*. A document can be the person or the interview, and the number of words is saved in one
  column per interview.
* *Insert example interviews* fills the box with the synthetic interviews.
* The box takes up to 900 KB, because jamovi loses longer texts.
* jamovi's syntax mode does not copy the interviews.

## Internal changes

* `R/transcripts.R` reads the box, `R/corpus-input.R` gives every analysis its documents, and
  `jamovi/js/interviews-editor.js` is the editor, adapted from ItemSemanticLab.

# NarrativeLab 0.1.1 (development)

Corrections after the first test inside jamovi (28.21).

* *Text Description*: open answers and other long texts, which jamovi reads as ID, can now be
  moved to the *Text* box. Before, their measure type had to be changed to Nominal.
* *Installation Check*: the test plot no longer shows a legend with internal code.
* `test-audit.R` checks that the list of variables accepts every type its boxes accept, and draws
  every plot with jamovi's own theme to look for internal names in it.

# NarrativeLab 0.1.0 (development)

First step of the module. Nothing is released yet.

## Changes visible to users

* New analysis *Narrative Lab › Describe › Text Description* (`textdesc`). It takes a
  text column, with one document per row or per participant, and shows the size of the corpus and
  the length of the documents. Texts in Spanish and English, with their stop words, a box to
  add words and another to keep them.
* The number of words can be saved in the data set, one value per participant.
* New analysis *Narrative Lab › Development › Installation Check* (`libcheck`), only for the
  development versions: each library of the module makes a small calculation with a known
  answer, and a test plot shows whether plots are drawn and exported well.
* Interface and report in English and Spanish, following jamovi's language.
* Example texts in jamovi's Data Library, in Spanish and in English: eight interviews, 300
  open answers and 120 stories. They are **synthetic**, written by an AI for this module, and
  say so in their name, their description and a column of the data. What was put in them on
  purpose is in `data/README.md`.

## Internal changes

* Base adapted from ItemSemanticLab 1.10.0: documents, shared helpers (prefix `.nl_`),
  workflows and icon script. What was reused, adapted and removed is in `docs/DESIGN.md`.
* `data-raw/make_example_texts.R` writes the example texts with fixed seeds, and
  `test-example-data.R` checks that the files of `data/` are the ones it writes.
* `R/corpus.R` holds the preparation of the texts, shared by every future analysis.
* The .jmo for Windows is built by `build-jmo.yml`, adapted from DataQualityLab.
* The libraries of the plan are declared: quanteda.textstats, stm, seededlda, rainette, igraph and
  ggplot2. The installer weighs 14.6 MB with them.
* The lists of stop words are in the module (`R/stopword-lists.R`): jamovi's compiler removes the data of
  the packages, so *Text Description* stopped with an error in jamovi with its default options.
* `docs/LICENSES.md` answers the licence of every library and language resource.
* `tests/testthat/test-audit.R` has a test for each observation that jamovi made to the other
  modules of the suite, and reads every analysis of the module.
* `build-jmo.yml` measures the installer and loads each package with jamovi's own R.
