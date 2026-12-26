# Single Case

## Overview

Follows one person, or a few, session after session: how what they say, or a score, changes from a baseline to the phases that come after it,
such as a treatment, a course or a new situation.

Use it when you have many sessions of few people. With two or three interviews of many people, use [Emotions and Categories](emotions.md),
which compares the moments by people.

## Sessions

- **In the box:** each session opens with its person, its number and its phase: `### P01 | 8 | B`. *Insert example interviews* writes the
  ones of three people.
- **In the data:** one row per session, with its text or its score in a column, the phase in **Phase** and, if the rows are not in order, the
  number or the date in **Session**. With **Participant ID**, several people.
- **The baseline** is the phase of the first session of each person. Each other phase is compared with the baseline before it.

## What Is Measured

One measure at a time: the percentage of words of a category that you write, the number of words said, the variety of the vocabulary (MATTR)
or a score of the data set, such as a scale or the columns that other analyses save. **What was expected** gives the direction of the change
before looking at the data.

## Results

- **Phases:** sessions, mean, standard deviation, median, range and change per session of each person and phase.
- **Size of the change:** difference of means, percentage of change and standardised mean difference, with their intervals.
- **Overlap:** NAP and Tau-BC, which takes the trend of the baseline away first. They are the ones of `SingleCaseES`.
- **Regression by phases:** trend of the baseline, jump at the start of the phase and change of the trend, with `scan`.
- **Randomisation test:** only if the start of the phase was drawn at random. With one person and at least five sessions in each phase, 29
  sessions are needed to reach p = .05.
- **Words that change most:** from the baseline to the phases, only to describe.

With fewer than three sessions in a phase only the means are given; five are recommended.

## What Can Be Concluded

With one change in one person it can be said that it changed, and not what caused it. To attribute it to the phase it has to be seen three
times: by going back to the baseline, or with three people who begin at different moments. The report describes how each person speaks: it is
not a diagnosis nor a clinical improvement.

## References

Pustejovsky, J. E. (2018). Using response ratios for meta-analyzing single-case designs with behavioral outcomes. *Journal of School
Psychology, 68*, 99-112. https://doi.org/10.1016/j.jsp.2018.02.003

Parker, R. I., & Vannest, K. (2009). An improved effect size for single-case research: Nonoverlap of all pairs. *Behavior Therapy, 40*(4),
357-367. https://doi.org/10.1016/j.beth.2008.10.006

Tarlow, K. R. (2017). An improved rank correlation effect size statistic for single-case designs: Baseline corrected Tau. *Behavior
Modification, 41*(4), 427-467. https://doi.org/10.1177/0145445516676750
