# Emotions and Categories

## Overview

Counts how much each text uses the words of a dictionary that you bring: emotions or any other set of categories. It tells
apart what is denied, says how much of the text the dictionary recognises, and then which categories go with the variables of the
people, change between their interviews, or change from the start to the end of the text.

Use it when you know which words count for each category, or have a published dictionary with permission to use it. If you only
know some of the words, use [Guided Constructs](constructs.md). The texts and their preparation work as in
[Text Description](textdesc.md).

**The module brings no dictionary.** The best known ones ask not to be redistributed. *Insert example dictionary* writes a short
one, made for the example texts: it has not been validated, and is for learning and not for concluding.

## Dictionary

It can be written or pasted in any of these ways:

```
Sadness (-): sad*, cry*, broken heart
Joy (+): joy, happ*, laugh*
```

- One category in each line, with its words separated by commas; or its name after `#`, and the words in the lines below.
- Two columns copied from a spreadsheet, word and category. A third column with 0 leaves the word out.
- The content of a `.dic` file of LIWC, if you have a licence for it.

- **An asterisk** stands for any ending. **Expressions** of several words are allowed: *broken heart*.
- **(+) and (-)** after the name say that a category is pleasant or unpleasant. They are only needed for the balance.
- **Ignore accents** (off): in Spanish an accent can change the word. Tick it if the texts were written without care for them.

## Denied Words

*I was not afraid* says no fear. A word is taken as denied when *no*, *not*, *never*, *without* or a similar one goes a few
words before it, with no punctuation in between; *No, I am happy* denies nothing. You choose how many words a negation reaches,
other words that deny, and what is done with the denied ones: they count in no category (the usual choice), on the other side of the
balance, or as any other.

It is a simple rule and it fails with some sentences. **Words in their passage** (off) shows some uses, with the denied ones first. They
are saved in the file: untick the option before sharing it.

## Categories

- **Categories:** uses in each 100 words, people who use it, denied uses, and how many of your entries are in the texts.
- **How much the dictionary recognises**, of all the words and without the stop words.
- **Frequent words not in it:** to complete the dictionary. Do it before looking at the differences between groups.
- **Words of each category:** which ones are behind each number. If one word is most of a category, that word is what is measured.

The counts are the ones of `quanteda::tokens_lookup()`, with each word counted once in each category.

## What the Categories Go With

The plot of each text or group, the differences with their intervals and the test by people work as in
[Topics and Variables](topics.md): each person counts once.

**From the start to the end of the texts:** each text is divided into three parts with the same number of words, and the change from the
first to the last is tested inside each person. With a group, it is also tested whether the groups change in a different way: when some
stories improve and others get worse, the change of all of them is zero. In an interview, the order of the questions can make this
change by itself. A text needs 30 words.

## Report

- **Interpretation of your results**, under each block, and **what each plot shows**, under each plot: written with your data.
- **Conclusion**, at the end, with **For your report**: sentences with your numbers, to adapt.
- **Method paragraph**, for the Method section, written from what the analysis did.
- **Helps:** how to read each table, what to report and your choices. These texts never change with the data.
- **Save:** the score of each category, the balance and the percentage recognised, as columns of the data set.

A dictionary counts words. It does not understand irony, and it does not say what a person feels nor whether they have a disorder.

## References

[wowordcount](https://github.com/gdc0000/wowordcount), by Gabriele Di Cicco, counted the words of a dictionary of the user in
jamovi before this analysis. For the counts and percentages alone, it is enough.

Benoit, K., Watanabe, K., Wang, H., Nulty, P., Obeng, A., Müller, S., & Matsuo, A. (2018). quanteda: An R package for the quantitative
analysis of textual data. *Journal of Open Source Software, 3*(30), 774. https://doi.org/10.21105/joss.00774

Freedman, D., & Lane, D. (1983). A nonstochastic interpretation of reported significance levels. *Journal of Business &
Economic Statistics, 1*(4), 292-298. https://doi.org/10.1080/07350015.1983.10509354
