# NarrativeLab 0.1.0 (development)

First step of the module. Nothing is released yet.

## Changes visible to users

* New analysis *Narrative Lab › Describe › Text Description* (`textdesc`). It takes a
  text column, with one document per row or per participant, and shows the size of the corpus and
  the length of the documents. Texts in Spanish and English, with their stop words, a box to
  add words and another to keep them.
* The number of words can be saved in the data set, one value per participant.
* Interface and report in English and Spanish, following jamovi's language.

## Internal changes

* Base adapted from ItemSemanticLab 1.10.0: documents, shared helpers (prefix `.nl_`),
  workflows and icon script. What was reused, adapted and removed is in `docs/DESIGN.md`.
* `R/corpus.R` holds the preparation of the texts, shared by every future analysis.
* The .jmo for Windows is built by `build-jmo.yml`, adapted from DataQualityLab.
