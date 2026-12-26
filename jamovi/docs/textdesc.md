# Text Description

## Overview

Prepares the texts, from interviews pasted in a box or from a column, and describes them: their size,
the words used most, how varied the vocabulary is and how easy they are to read. It describes and does
not test: a difference between groups may be chance. To see how a word is used, open
[Words in Context](wordcontext.md).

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
- **Use the ones of the other analysis** copies the interviews already pasted in another analysis of the
  module, so that they are not pasted twice.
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

### Most Frequent Words

- **Single words**, or **groups of two or three words** formed on everything that was said: a group never
  crosses a full stop or the turn of another person.
- **Per 1000 words** compares texts and groups that did not speak the same amount.
- **People** and **Largest part** say whether the word belongs to the group or to one talkative person.
- **Group (optional)** gives the rate in each group. With an interview as the document, use a column that has
  one value per interview.
- **Rank and frequency (Zipf)** draws all the words, from the most used to the least. In most texts the points
  follow a line.

### Vocabulary and Readability

- **Share of distinct words (TTR**, type-token ratio**)** falls as a text grows: do not compare it between texts of different length.
- **Diversity in equal windows (MATTR**, moving-average type-token ratio**)** is the mean of that ratio in windows of the same number of words (50 unless you change it). Texts
  shorter than the window have no value.
- **Words before repeating (MTLD**, measure of textual lexical diversity**)** is how many words are said, on average, before the vocabulary repeats enough. It needs at least
  100 words.
- **Spread of the use (entropy**, in bits**)** is higher when the use is spread over many words. It also grows with the length.
- **Readability** is Szigriszt-Pazos' formula in Spanish, read with INFLESZ, a scale made for texts in Spanish, and Flesch's reading ease in
  English. Higher is easier. The full stops of a transcript are of whoever transcribed: compare only texts
  transcribed in the same way.
- The notes under each table say what every abbreviation means, also with the helps hidden.
- **Table of each document**, **Plot of the documents** and **Plot of the change between interviews** show the values
  one by one. The last one needs *An interview* in **A document is**, and draws a line for each person.

### Report

- **Interpretation of your results:** under each block, a text written with your data. It says what was found and in
  how many people, what it means here, how far it can be trusted and what to look at next.
- **What each plot shows:** under each plot, a text written with what can be seen in it with your data.
- **Conclusion**, at the end: what was found as a whole and how far it goes with these people. It includes **For your
  report**: sentences with your numbers, to adapt.
- **Method paragraph:** a paragraph for the Method section, written from what the analysis did: texts and people, what was
  left out, preparation, measures or tests, and versions.
- **Helps:** what the analysis is for, how to read each table, what to report and your choices. These texts
  never change with the data; untick the option for a short report.
- **Reproducibility record:** versions and the equivalent R code. The code names your columns
  and holds none of the texts.

## Save to the Data Set

**Number of words**, **Vocabulary (MATTR)**, **Vocabulary (MTLD)**, **Entropy** and **Readability** add columns that
other analyses of jamovi can use. When a participant has
several rows, the value goes to the first one and the others stay empty, so that the person
counts once.

With one row per person and an interview as the document, there is one column per interview (*Words:
before*, *Words: after*), as the repeated measures ANOVA of jamovi needs.

## References

Benoit, K., Watanabe, K., Wang, H., Nulty, P., Obeng, A., Müller, S., & Matsuo, A. (2018).
quanteda: An R package for the quantitative analysis of textual data. *Journal of Open Source
Software, 3*(30), 774. https://doi.org/10.21105/joss.00774

Barrio-Cantalejo, I. M., Simón-Lorda, P., Melguizo, M., Escalona, I., Marijuán, M. I., & Hernando, P. (2008).
Validación de la Escala INFLESZ para evaluar la legibilidad de los textos dirigidos a pacientes. *Anales
del Sistema Sanitario de Navarra, 31*(2), 135-152.

Covington, M. A., & McFall, J. D. (2010). Cutting the Gordian knot: The moving-average type-token ratio
(MATTR). *Journal of Quantitative Linguistics, 17*(2), 94-100. https://doi.org/10.1080/09296171003643098

Flesch, R. (1948). A new readability yardstick. *Journal of Applied Psychology, 32*(3), 221-233.
https://doi.org/10.1037/h0057532

McCarthy, P. M., & Jarvis, S. (2010). MTLD, vocd-D, and HD-D: A validation study of sophisticated approaches
to lexical diversity assessment. *Behavior Research Methods, 42*(2), 381-392.
https://doi.org/10.3758/BRM.42.2.381
