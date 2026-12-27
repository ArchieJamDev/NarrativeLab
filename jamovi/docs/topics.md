# Topics and Variables

## Overview

Finds what many texts speak of. A topic is a group of words that tend to appear in the same texts, and each text has a
part of every topic. Then it says which topics go with the variables of the people, or change between their interviews.

Use it with many texts, about ten or more for each topic: the open answers of a survey, or interviews cut into segments.
With a few long interviews, [Lexical Worlds](lexicalworlds.md) suits them better. The texts and their preparation work
as in [Text Description](textdesc.md).

## Topics

- **Number of topics.** There is no right number. *Compare several numbers of topics* forms them once for each number and
  shows which ones hold when some people are missing. Among those, choose the number whose topics you can tell apart by
  reading.
- **Words that return (of 10).** The topics are formed again several times without one person in five: how many of the 10
  first words of each topic come back, as a mean. From 7 it is firm; below 5, another sample could give another topic.
- **Coherence** says whether the first words of a topic are said in the same texts, and **exclusivity**, whether they are of
  this topic and not of others. They compare models of the same texts and have no value that is good by itself.
- **Words of each topic.** How much of the topic each word takes, and how much of its use is of the topic. The order can be the
  most used ones or **FREX** (frequency and exclusivity), which puts first the ones that set the topic apart.
- **Plot of the topics that go together** (off): the correlation between the parts of the topics. As the parts add up to 100,
  some correlations below 0 are expected.
- **Typical texts** (off): what the participants said where the topic takes most room. They are saved in the file: untick the
  option before sharing it.

## What the Topics Go With

- **Plot of the topics of each text or group:** each bar is a text or, with more than 30, the mean of a group.
- **Differences**, in percentage points: how much more of what they say goes to the topic. For a number, such as age, how
  much it moves when the number goes up by one standard deviation (SD).
- **The test counts people and not texts.** Each person counts once, and p comes from shuffling whole people with the effect
  of the other variables left in place (Freedman and Lane). The usual test of topic models counts texts: with several
  texts per person and no real difference, it found one in up to 25% of the cases in our simulations, against 5% of
  this one (`validation/topic_false_positives.R`).
- **The variables do not enter the model.** When they do, the scores of each person are drawn towards their group, and the
  test would find in part what the model had put there.
- **Cross the group with the other variables** asks whether the difference between groups is the same for everyone.
- **Time.** With *A document is: An interview*, the change between interviews is tested inside each person, and also whether it
  differs with the variables.
- **Save to the Data Set:** the main topic and the part of each topic, for a correlation, a regression or an ANOVA.

## How the Topics Are Formed

- **Cut long texts into segments.** In a long interview everything is spoken about and the topics cannot be told apart. The
  score of each text is the mean of its segments, by their number of words.
- **Words used in at least:** a word of a single text cannot join two texts.

The topics are the ones of the R package stm with the same seed: the equivalent code of the report gives the same ones.

## Report

- **Interpretation of your results:** under each block, a text written with your data: what each topic
  gathers and in how many people, how well it holds, which differences are clear and which are not, and what to look
  at next.
- **What each plot shows:** under each plot, a text written with what can be seen in it with your data.
- **Conclusion**, at the end: what was found as a whole and how far it goes with these people. It includes **For your
  report**: sentences with your numbers, to adapt.
- **Method paragraph:** a paragraph for the Method section, written from what the analysis did: texts and people, what was
  left out, preparation, measures or tests, and versions.
- **Helps:** what the analysis is for, how to read each table, what to report and your choices. These texts never change
  with the data; untick the option for a short report.

## References

Roberts, M. E., Stewart, B. M., & Tingley, D. (2019). stm: An R package for structural topic models. *Journal of
Statistical Software, 91*(2), 1-40. https://doi.org/10.18637/jss.v091.i02

Freedman, D., & Lane, D. (1983). A nonstochastic interpretation of reported significance levels. *Journal of Business &
Economic Statistics, 1*(4), 292-298. https://doi.org/10.1080/07350015.1983.10509354
