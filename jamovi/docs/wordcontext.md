# Words in Context

## Overview

Shows how a word is used, which words appear near it, and which words go together in the whole corpus.
Use it after [Text Description](textdesc.md), before giving a meaning to a frequent word.

The texts, the participant and the text preparation work as in Text Description. **Use the ones of the
other analysis** fills the empty box with the interviews that you already pasted there.

## Words to Look For

Write the words with commas between them. An asterisk stands for any ending: *work\** finds *work*,
*works* and *working*. Two or three words together, as *my mother*, are looked for as a phrase. Capitals do
not matter; accents do.

- **Words you looked for:** the forms that were found, how many times, the rate per 1000 words, and in how
  many documents and people. Check **Found as**: an asterisk can bring words that you did not mean.
- **Where they appear in each document:** a mark for each use, from the start of the document to its end.
- **Words near them:** the words within the distance you choose. **Expected** is how many times the word would fall
  there if it were spread evenly along the corpus, and **Strength**, how many times that value is doubled:
  1 is twice as many, 2 is four times as many. With few uses the strength is unstable; look at **Times near** too.
- **Passages:** the words before and after each use. They are what participants said, so they are not ticked.
  When there are more than you ask for, they are taken at equal steps along the corpus, not the
  first ones.

**Privacy:** the passages are saved in the .omv file and appear in any report you export. They can identify a
person even without a name.

## Words That Go Together

Two or three words that are said one after the other more often than chance would give. **Lambda** is the
strength (lambda) and **z** takes the number of uses into account; the table is ordered by z. It is not a
test of significance, because the words of one person are not independent. A group of words said by one
person is a habit of that person.

## Network of Words

Joins the most used words when they are said near each other. The size of a circle is how many times the word is
used, and the width of a line, how many times the two are near. The colours are communities:
words joined more to each other than to the rest.

- **Position of each word:** **Bridge** says how often a word is on the shortest path between two others,
  from 0 to 1.
- The distance between circles has no exact meaning. The drawing does not change when you run the analysis again.
- Words that do not reach the minimum are left out, and a note says how many.

A community is a group of words to read, not a theme already found.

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

Clauset, A., Newman, M. E. J., & Moore, C. (2004). Finding community structure in very large networks.
*Physical Review E, 70*, 066111. https://doi.org/10.1103/PhysRevE.70.066111

Blaheta, D., & Johnson, M. (2001). Unsupervised learning of multi-word verbs. *Proceedings of the ACL/EACL
Workshop on the Computational Extraction, Analysis and Exploitation of Collocations*, 54-60.
https://cs.longwood.edu/~dblaheta/research/dpb-colloc01.html
