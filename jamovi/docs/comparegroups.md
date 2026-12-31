# Compare Groups

## Overview

Finds the words that one group says more than another, or that change between the interviews of the same
people, and by how much. The texts and their preparation work as in [Text Description](textdesc.md). **Use the
ones of the other analysis** fills the empty box with the interviews that you already pasted there.

## What is compared

- **Groups of people:** move the column that separates them to **Group**. With interviews in the box, **Participant
  ID** links each code with its row. Each person counts once, with all their interviews together.
- **Interviews of the same people:** each person is compared with themselves. In the box, say which interview each one
  is: `### P01 | before`, `### P01 | after`. In a column, use **Interview or Moment**. People with one moment are left
  out.

With two groups or moments there is one comparison; with more, each one is compared with the rest.

## Why not the usual keyness

G² and chi-square take every word as independent, but the words of one person are not: someone who repeats a word
makes a "difference" between groups. In our simulations, without any difference, their p called 21 to 34 of every
100 words different. Here whole people are shuffled between the groups or, for moments, the interviews of each
person. In the same simulations the share was 5 of 100 or less. G² and chi-square can be shown, without p.

## Words Compared

- **Per 1000 words** and **People who use it**, in each group. A word of few people is not how a group talks.
- **Log-ratio:** the size of the difference. 0 is the same use, 1 is twice as much, 2 is four times and -1 is half.
- **Interval:** from the variation between people. It is not given when a group never says the word.
- **p:** how often shuffling gives a difference as clear as this one. With few people every arrangement is tried and
  p is exact.
- **Corrected p:** takes into account that many words are compared. The *usual* one lets about 5 of
  every 100 marked words be false, and is for exploring; with the *strict* one, 5 in 100 is the probability of even
  one false word, for when each word supports a conclusion.
- **Used at least** and **Used by at least** choose the words on all the texts, without looking at the groups.

In the plots, a filled point is a word that differs after the correction.

**How many people?** With fewer than 4 people per group, or 6 people with two moments, p cannot go below 0.05 and a
notice says so. That is only the arithmetic limit: comparing many words needs more people.

## What the interpretation tells

- **What each side says more:** its clearest words, how many of its people say at least one of them, and which ones the
  same people say (correlation between people of 0.2 or more), because they may be one subject.
- **How far it can be trusted:** the firmest words are said at least twice as much even in the least favourable case, by
  half of the people or more. The small ones and those of fewer than 5 people are named apart.
- **What they share:** the words whose whole interval is between half and double. Not to differ is not enough.
- **Passages with the words of each group** (off by default): up to five for each group. They are what the participants
  said, and they are saved in the .omv file.

## Similarity Between Groups

Compares all the words at once: 1 is the same words in the same proportions and 0 is none in common. It is lower in
short texts, so read it next to the value **with the people shuffled**. Only a clearly lower one means that the
groups talk in another way.

## Report

- **Interpretation of your results:** under each block, a text written with your data. It says what was found and in
  how many people, what it means here, how far it can be trusted and what to look at next.
- **What each plot shows:** under each plot, a text written with what can be seen in it with your data.
- **Conclusion**, at the end: what was found as a whole and how far it goes with these people. It includes **For your
  report**: sentences with your numbers, to adapt.
- **Method paragraph:** a paragraph for the Method section, written from what the analysis did: texts and people, what was
  left out, preparation, measures or tests, and versions.
- **Helps:** what the analysis is for, how to read each table, what to report and your choices. These texts
  never change with the data; untick the option for a short report.

## References

[MEDA](https://sebastien-le.github.io/medasite/index.html), by Sébastien Lê and others, described groups by their words in
jamovi before this analysis. This one adds the test that shuffles whole people.

Chung, E., & Romano, J. P. (2013). Exact and asymptotically robust permutation tests. *The Annals of Statistics,
41*(2), 484-507. https://arxiv.org/abs/1304.5939

Hardie, A. (2014). *Log Ratio: An informal introduction*. ESRC Centre for Corpus Approaches to Social Science,
Lancaster University. https://cass.lancs.ac.uk/?p=1133

Mildenberger, T. (2023). *Assessing keyness using permutation tests*. arXiv. https://arxiv.org/abs/2308.13383
