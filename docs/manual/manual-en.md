# NarrativeLab manual

One solved case for each analysis, with the example data of the module. All the texts are **synthetic**: no real person said any of this
(`data/README.md`). The numbers come from `LANGUAGE=en Rscript tools/manual_cases.R en` with version 0.9.0.

## Getting started

1. Open an example file: in jamovi, **Open › Data Library › NarrativeLab**.
2. In the Analyses tab, open the **Narrative Lab** menu and choose the analysis.
3. Choose **Where the texts are**: "A column of the data set" for these files. Interviews can also be pasted in the box (`### P01` opens each
   person; `E:` asks and `P:` answers).
4. Put the text column in **Text** and the code of the person in **Participant ID**. Without an ID, each row counts as one person.
5. In **Language of the texts** choose the one of the texts, which may not be the one of jamovi.

Each report has **Interpretation** blocks, which speak of your data, and **Guides**, which are fixed text (hide them with "Helps" in Report
Content). It ends with a conclusion, a method paragraph and the equivalent code.

## 1. Method Guide

**Question:** which analysis tells what 300 answers about working from home speak of?

File *Open answers on working from home*. Text `answer`, ID `id`. In **What do you want to know?** choose "What many texts speak of".

The guide counts 296 texts of 296 people, with 8100 words that are not stop words, and recommends **Topics and Variables**. The map also says the
texts are enough for almost everything, but not for Single Case, because nobody has six sessions.

**Caution:** the guide counts words; it cannot tell whether the texts speak of what you study.

## 2. Text Description

**Question:** what are these answers like?

Same file. Group `work_mode`; turn readability on.

The corpus has 296 documents and 16100 words, 574 distinct; 4 people wrote nothing. The most used are *family, without, home, work, now*. The
middle text is fairly easy (Flesch 80).

**Reading it:** variety depends on length; compare texts of similar length or use MATTR. No word is said by half of the people, so there is no
common vocabulary to describe.

## 3. Words in Context

**Question:** what do caregivers speak of when they speak of the night?

File *Interviews with caregivers*. Text `answer`, ID `participant`. In the search write `night*`.

"night*" appears 24 times, in 7 of the 8 people. Near it, two people or more also say *phone* and *one*. The network joins 29 words in 7
communities.

**Caution:** the words nearby are not what people mean. Turn the passages on and read them; before sharing them, check that they identify no one.

## 4. Compare Groups

**Question:** do people who work remotely and in a hybrid way speak alike?

Answers file. Text `answer`, ID `id`, group `work_mode`.

3 of 404 words differ after the correction, all said more when remote: *forgot*, *talking* and *face*. The similarity of the whole is 0.90; with
the same people shuffled it would be about 0.95.

**Reading it:** the test counts people, not words. The group need not be the reason: its people may differ in other things.

## 5. Lexical Worlds

**Question:** which ways of speaking are there in eight long interviews?

Interviews file. Text `answer`, ID `participant`, 4 classes.

156 segments fall into 4 classes: health care (20%: *doctor, tests, hospital*), money and family work (30%: *pay, sisters, work*), what is felt
(23%: *felt, cried, sometimes*) and daily care (27%: *bathroom, bed, clothes*). The researcher names the classes.

**Caution:** with segments of another length only 75% stay in the same class. Take the classes as a proposal and confirm them by reading.

## 6. Topics and Variables

**Question:** what do they speak of and what changes with the work mode?

Answers file. Text `answer`, ID `id`, variable `work_mode`, 6 topics.

The largest topics are family and home (34%) and coworkers and distance (24%). The coworkers topic weighs 20.2 points more when remote
(interval 12.9 to 27.6; corrected p = .001). The report warns that topics 1 and 5 do not hold when some people are missing: do not conclude from
them.

**Caution:** a topic is a group of words that appear together, not an idea of a person. Name it after reading its texts.

## 7. Guided Constructs

**Question:** how much do people telling a move speak of autonomy, competence and relatedness?

File *Stories of moving to a new city*. Text `story`, ID `id`, variable `path`. Constructs:

- Autonomy: `decid*, choos*, chose, freedom`
- Competence: `learn*, achiev*, solv*, managed`
- Relatedness: `friend*, neighbo*, family, colleague*`

Competence takes 30% of what is said, Autonomy 23% and Relatedness 21%. The report **warns** that fewer than 4 seed words were found in
Relatedness and that Competence and Relatedness change from one run to another. This is how to use the warning: add words that people do say
and run again.

## 8. Emotions and Categories

**Question:** which emotions appear in the stories, and do they change with the path?

Stories file. Text `story`, ID `id`, variable `path`. Press **Insert example dictionary** (not validated: it is for learning).

The dictionary recognises 7.0% of the words (14.0% without stop words). Joy 1.8 of each 100 words, Sadness 1.5, Fear 1.0, Affection 0.9, Anger
0.8, Calm 0.4 and Guilt 0.1; 49 of 822 uses were denied. The total of each story does not differ between paths, but the **course** inside the text
does: some go from unpleasant to pleasant and others the other way.

**Caution:** it says which words are used, not what each person feels. With texts of about 96 words, trust the means of the groups.

## 9. Single Case

**Question:** does the distress of three people go down when they begin a workshop in different weeks?

File *Sessions by phases*. Text `diary`, ID `case`, session `week`, phase `phase`. Category "Distress" with `overwhelm*, insomnia, anxi*,
anguish, exhaust*, tension, cried, afraid, worry, pressure, irritable`. It was expected to go down, and the start was drawn at random.

Distress went down in all 3: from 4.3 to 1.7 (NAP 1.00), from 3.3 to 1.4 (NAP 0.98) and from 3.3 to 2.7 (NAP 0.71, a small change). The
randomisation test gives p = .011. Since each person begins in a different week, the design allows attributing the change to the phase.

**Caution:** what is measured is how each person speaks. It is not a diagnosis nor a clinical improvement.

## When something does not work

- **"None of the words of the categories is in the texts":** check the language and the endings (`cry*` finds *crying*).
- **Odd characters on opening a CSV:** save it as UTF-8 with BOM.
- **jamovi is slow with many texts:** lower the repetitions; the box takes up to 900 KB.
- **A table does not appear:** check the boxes of the panel and the notice at the top of the report.
