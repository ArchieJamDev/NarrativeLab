# NarrativeLab 0.1.0 (development)

First step of the module. Nothing is released yet.

## Changes visible to users

* New analysis *Narrative Lab › Describe › Text Description* (`textdesc`). It takes a
  text column, with one document per row or per participant, and shows the size of the corpus and
  the length of the documents. Texts in Spanish and English, with their stop words, a box to
  add words and another to keep them.
* The number of words can be saved in the data set, one value per participant.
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
