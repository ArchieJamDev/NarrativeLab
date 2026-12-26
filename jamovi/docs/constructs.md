# Guided Constructs

## Overview

Measures how much each text speaks of what you are looking for. You write a few words of each construct, its **seed words**;
the program finds the others that are said with them and gives each text a score in every construct. Then it says which
constructs go with the variables of the people, change between their interviews, or change from the start to the end of the text.

Use it when the theory tells you what to look for: autonomy, support, stigma. If you want the texts to say what is in
them, use [Topics and Variables](topics.md) or [Lexical Worlds](lexicalworlds.md). The texts and their preparation work as in
[Text Description](textdesc.md).

To try it: *Insert example interviews* also writes three constructs with their seed words, if you have written none.

## Constructs

- **Construct and seed words.** A name and its words, separated by commas. An asterisk stands for any ending: `decid*`. They are
  single words. A seed word is always counted, also if few texts have it or it is a stop word.
- **How to choose them.** Words that the participants would use and not the ones of the theory. Four or more for each construct,
  and none in two.
- **Table of the seed words:** what each one finds, how many times and in how many people. Look at it first: an asterisk can also find
  what you did not want.
- **Words of each construct.** The ones that take most room. *Seed* is a word of yours; *Added*, one that the model joined because
  it is said with them.
- **Agreement with its seeds:** the correlation between the score of each text and the percentage of its words that are seeds. Near
  0, the model used that place for another subject.
- **Stability:** the model draws random numbers. It is fitted several times, and this is the mean correlation between the scores
  shown and the ones of the others. From 0.80 they hardly change; below 0.60, do not compare people with them.
- **Typical texts** (off): what the participants said where the construct takes most room. They are saved in the file: untick
  the option before sharing it.

The score says how much a construct is spoken about, and not whether the person has it.

## What the Constructs Go With

The plot of each text or group, the differences with their intervals and the test by people work as in
[Topics and Variables](topics.md): each person counts once. Only the constructs are tested, and not the free topics.

## Texts Cut Into Segments

- **Cut long texts into segments** (on): in a whole interview everything is spoken about. The score of each text is the mean of its
  segments, by their number of words. A short answer stays whole.
- **Changes from start to end of the texts** (off): each text is divided into three parts, and the change from the first to
  the last is tested inside each person. It needs three segments for each text. In an interview, the order of the questions
  can make this change by itself.
- **Take the previous segment into account** (off): the sequential version of seededlda. What follows usually goes on with the same
  subject, which helps with short segments.

## How the Constructs Are Formed

- **Free topics for the rest:** where the model puts what is of no construct. With 0, the constructs also take what is not theirs.
- **Weight of the seed words:** how much the model holds on to them. 0.01 is the usual value of seededlda.
- **Repetitions with other random numbers.** The run shown is the one that most resembles the others. In our tests with the example
  stories, between 2% and 20% of the single runs lost a construct, and none of the 80 chosen this way did
  (`validation/construct_runs.R`). It is one of the runs of seededlda and not a mean: the equivalent code of the report gives the
  same numbers.

## Report

- **Interpretation of your results:** under each block, a text written with your data: what each construct
  gathers and in how many people, whether it still follows your words, which differences are clear and which are not,
  and what to look at next.
- **What each plot shows:** under each plot, a text written with what can be seen in it with your data.
- **Conclusion**, at the end: what was found as a whole and how far it goes with these people. It includes **For your
  report**: sentences with your numbers, to adapt.
- **Method paragraph:** a paragraph for the Method section, with all the seed words, written from what the analysis did.
- **Helps:** what the analysis is for, how to read each table, what to report and your choices. These texts never change
  with the data; untick the option for a short report.

## References

Watanabe, K., & Baturo, A. (2023). Seeded sequential LDA: A semi-supervised algorithm for topic-specific analysis of
sentences. *Social Science Computer Review, 42*(1), 224-248. https://doi.org/10.1177/08944393231178605

Freedman, D., & Lane, D. (1983). A nonstochastic interpretation of reported significance levels. *Journal of Business &
Economic Statistics, 1*(4), 292-298. https://doi.org/10.1080/07350015.1983.10509354
