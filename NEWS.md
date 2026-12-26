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
