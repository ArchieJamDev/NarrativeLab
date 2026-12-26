# Lexical Worlds

## Overview

Finds the ways of speaking in a few long texts, with Reinert's method: it cuts the texts into segments and separates,
again and again, the ones that do not use the same words. Each class that remains is a group of segments with a
vocabulary in common, which Reinert called a lexical world. Nothing is decided before about the subjects.

Use it with long interviews or narratives. With short answers there are few words in each text, and almost everything
may fall into one class; the analysis warns you when that happens, with its likely cause. The texts and their
preparation work as in [Text Description](textdesc.md).

## Classes

- **Classification.** *Simple* divides, at each step, the class with most segments. *Double* does it twice, with
  segments of different length, and keeps what both put together: the classes are firmer and some segments are left
  without one.
- **Number of classes.** It is your decision. Go up while you can tell the new classes apart by reading them.
- **Tree of the classes.** It is read from the left: the first division separates the two ways of speaking that are
  most apart. Beside each class are its size and its most typical words.
- **Words of each class.** *In the class* and *In the rest* are percentages of segments that have the word. χ² orders
  the words and is not a test: the classes were made with these same words. It counts segments, so it is not the
  same number as in `rainette_plot()`, which counts uses.
- **Largest part of one person** warns you when a class is one person's way of speaking.
- **Typical fragments** (off): the segments with most words of their class, one per person when possible. They are what the
  participants said, and they are saved in the file: untick the option before sharing it.

## Who Speaks in Each Class

- **Table and plot:** how the segments of each text are shared among the classes. With more than 30 texts, the plot
  shows the groups.
- **Compare the groups, or the interviews:** with a **Group**, whether a class takes more room in one of them; without it,
  and with *A document is: An interview*, whether it changes between the interviews of the same people. The test
  shuffles whole people, or the interviews of each person, because the segments of one person resemble each other.
  The corrected p (Holm) takes into account that there are several classes.
- **Save to the Data Set:** the main class of each person, for a contingency table, and the part of each class, for a
  correlation or an ANOVA. With one row per person and several interviews, there is one column per interview.

## How the Classes Are Formed

- **Words of a segment:** about 40. The text is cut near that number, at a full stop if there is one.
- **Join segments with fewer kept words than:** the ones with few words that count are joined to the next one of the same
  text. The interpretation repeats the classification with a larger number and says how many segments stay in the same class.
- **Divide a class from** and **Words used in at least** avoid tiny classes and words that cannot join anything.

The classes are the ones of the R package rainette: the equivalent code of the report gives the same ones.

## Report

- **Interpretation of your results:** under each block, a text written with your data: what separates the first
  division, what gathers each class and in how many people, how much the classes depend on your choices, and what to look
  at next.
- **What each plot shows:** under each plot, a text written with what can be seen in it with your data.
- **Conclusion**, at the end: what was found as a whole and how far it goes with these people. It includes **For your
  report**: sentences with your numbers, to adapt.
- **Method paragraph:** a paragraph for the Method section, written from what the analysis did: texts and people, what was
  left out, preparation, measures or tests, and versions.
- **Helps:** what the analysis is for, how to read each table, what to report and your choices. These texts never change
  with the data; untick the option for a short report.

## References

Reinert's method was first brought to jamovi by [jmvrainette](https://github.com/hgisaac/jmvrainette), by Hugo Isaac
Alves Romero.

Barnier, J. (2023). *rainette: The Reinert method for textual data clustering* [R package].
https://cran.r-project.org/package=rainette

Reinert, A. (1983). Une méthode de classification descendante hiérarchique : application à l'analyse lexicale par
contexte. *Les cahiers de l'analyse des données, 8*(2), 187-198. https://numdam.org/item/CAD_1983__8_2_187_0/

Reinert, M. (1990). Alceste une méthodologie d'analyse des données textuelles et une application : Aurelia de Gerard
de Nerval. *Bulletin of Sociological Methodology, 26*(1), 24-54. https://doi.org/10.1177/075910639002600103
