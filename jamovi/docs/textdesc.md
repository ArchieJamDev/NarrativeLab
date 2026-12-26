# Text Description

## Overview

Prepares the texts, from interviews pasted in a box or from a column, and describes the size of
the corpus and the length of the documents.

## Interviews pasted in the box

For interviews and other transcripts. Copy them from your word processor and mark who speaks:

```
### P01
E: How did you start caring for your mother?
P: At first I thought it would be temporary.

### P02
E: ...
P: ...
```

- **People:** a line with `###` and a code opens each person. Use codes, not names.
- **Several interviews of one person:** repeat the code and say which one it is after a bar:
  `### P01 | 1` and `### P01 | 2`, or `### P01 | before` and `### P01 | after`. The same line twice is
  joined, with a notice, because it may be a double paste. A third part, `### P01 | 8 | B`, notes the
  phase of a single-case design; it is shown in the table and not used yet.
- **Turns:** a label and a colon at the start of the line. A line without a label goes on with the
  turn above it. *P01* in *P01:* also counts as the participant. Bold labels, times and Word tables
  are read too.
- **Labels:** *E*, *I*, *Q* or *Interviewer* ask; *P*, *R*, *A* or *Participant* answer. Transcripts differ
  (*P:* can be the question), so write yours in **Who Speaks in the Interviews**.
- **Leave out the interviewer** and **Leave out notes in square brackets**, as [laughs], are ticked.
- **Insert example interviews** fills the empty box with synthetic ones, in the language of the texts.

Look first at **Interviews recognised** and **Labels found**: they show what was read. Lines that
belong to no one are named by their number, the one at the left of the box.

**Privacy:** the text is saved inside the .omv file, and whoever receives it can read it. Each analysis
keeps its own copy.

**Size:** the box takes up to 900 KB, about 150,000 words. jamovi loses longer texts, so they are not
read, and a line under the box says so.

## Texts in a column

For the open answers of a survey. Choose *A column of the data set* in **Where the texts are**.

- **Text:** a column with one text per cell. Keep only what the participant said: the
  questions of the interviewer would count as their words.
- **Participant ID (optional):** joins the rows of each participant, in the order of the
  data, into one document. A row without an ID stays as a separate document.

## Joining the texts with the data

- **Participant ID** links each interview of the box with its row, by the code. Capitals do not
  matter. Without it the interviews are analysed too, but nothing can be saved.
- **Interview or Moment (optional):** the column that says which interview each row is, when the data
  have a row per interview.
- **A document is:** a person, with their interviews together, to compare people; or an interview, to
  see change. Interviews of one person are not independent.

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

With one row per person and an interview as the document, there is one column per interview (*Words:
before*, *Words: after*), as the repeated measures ANOVA of jamovi needs.

## Reference

Benoit, K., Watanabe, K., Wang, H., Nulty, P., Obeng, A., Müller, S., & Matsuo, A. (2018).
quanteda: An R package for the quantitative analysis of textual data. *Journal of Open Source
Software, 3*(30), 774. https://doi.org/10.21105/joss.00774
