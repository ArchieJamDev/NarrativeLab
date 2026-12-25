# Text Description

## Overview

Prepares a column of texts and describes the size of the corpus and the length of
the documents.

## Data

- **Text:** a column with one text per cell. Keep only what the participant said: the
  questions of the interviewer would count as their words.
- **Participant ID (optional):** joins the rows of each participant, in the order of the
  data, into one document. A row without an ID stays as a separate document.

## Text Preparation

- **Language of the texts:** chooses the list of stop words. It does not depend on the
  language of jamovi.
- **Leave out numbers:** tokens made only of digits do not count as words.
- **Leave out stop words:** leaves out articles, prepositions, pronouns and other very
  frequent words (Snowball lists). The lists hold words such as *I*, *me* and *not*. Write
  the ones your study needs in **Never leave out**, and any other word to drop in **Also
  leave out**.

Capitals, punctuation, symbols and web addresses never count.

## Results

- **Corpus:** documents, documents without text, words, distinct words, and the words and
  distinct words kept without the stop words. Distinct words grows with the length of the
  texts, so it does not compare the vocabulary of texts of different length.
- **Words per document:** mean, median, standard deviation, minimum and maximum, counting
  every word.
- **Reproducibility record:** versions and the equivalent R code. The code names your columns
  and holds none of the texts.

## Save to the Data Set

**Number of words** adds a column that other analyses of jamovi can use. When a participant has
several rows, the value goes to the first one and the others stay empty, so that the person
counts once.

## Reference

Benoit, K., Watanabe, K., Wang, H., Nulty, P., Obeng, A., Müller, S., & Matsuo, A. (2018).
quanteda: An R package for the quantitative analysis of textual data. *Journal of Open Source
Software, 3*(30), 774. https://doi.org/10.21105/joss.00774
