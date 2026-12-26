# Example texts

> **These texts are synthetic.** They were written for this module by an AI assistant
> (Claude, Anthropic) in December 2026. No sentence comes from a real person, an interview, a
> survey or a published text, and any resemblance is a coincidence. They are for learning and
> for testing the module. They support no conclusion about caregivers, remote work or migration.

In Spanish: [Datos de ejemplo](../docs/ayuda/datos-de-ejemplo.md).

Eight files, four in Spanish and four in English, in jamovi's Data Library (**Open > Data
Library > NarrativeLab**). They are synthetic by their name and description there, and in the first
column of every row (`origin` or `origen`).

| Data set | Spanish | English | Rows | Words per document (mean) |
| --- | --- | --- | --- | --- |
| Interviews | `narrativelab_entrevistas_es.csv` | `narrativelab_interviews_en.csv` | 64 answers of 8 people | 714 / 784 |
| Open answers | `narrativelab_respuestas_es.csv` | `narrativelab_answers_en.csv` | 300 people, 4 without text | 50 / 54 |
| Stories | `narrativelab_relatos_es.csv` | `narrativelab_stories_en.csv` | 120 people | 87 / 98 |
| Sessions by phases | `narrativelab_sesiones_es.csv` | `narrativelab_sessions_en.csv` | 42 sessions of 3 people | 116 / 125 |

## How they were made

- **Interviews:** each answer was written whole, and is used as it was written.
- **Open answers and stories:** the AI wrote a bank of sentences with alternatives
  (`data-raw/example-texts/`), and a program chose and joined them at random, with a fixed seed. So
  the same sentence appears in several texts: in the open answers, 1,379 sentences of which
  503 are different.
- **Both languages have the same design.** Row 25 in Spanish and row 25 in English are the same
  invented person, with the same variables and the same sentences, translated. They are not two
  samples: do not put them together in one analysis or compare them as groups.
- `Rscript data-raw/make_example_texts.R` writes the eight files again, identical. Do not edit them by
  hand.

## Which one for each analysis

| Analysis | Data set |
| --- | --- |
| Description, words in context | Any. The interviews show how to join rows with *Participant ID* |
| Compare groups | Open answers: `work_mode` (different) and `survey_time` (no difference) |
| Lexical worlds (Reinert) | Interviews |
| Topics and variables (stm) | Open answers |
| Seeded constructs | Stories |
| Emotions and categories | Stories |
| Single case | Sessions by phases |

## Interviews: caring for a sick relative

Columns: `origin`, `participant` (`E01` to `E08`), `turn` (1 to 8), `lives_with` (whether they live
with the relative), `planted_world`, `answer`. In Spanish: `origen`, `participante`, `turno`,
`convive`, `mundo_introducido`, `respuesta`.

Put in on purpose:

- **Four lexical worlds**, 16 answers each: *routine* (washing, meals, pills), *health care*
  (hospital, prescriptions, insurance), *work* (wages, expenses, turns among relatives) and *feelings*
  (sadness, guilt, fear, love).
- **A difference between groups.** Those who live with the relative (`E01` to `E04`) have three
  answers on routine, three on feelings, one on health care and one on work. The others (`E05` to
  `E08`) have one, one, three and three.

The questions of the interviewer are not included, because they would count as words of the
participant. With 8 people no test between groups makes sense: they are to be described.

## Open answers: working from home

Columns: `origin`, `id`, `age` (20 to 71), `children`, `work_mode` (remote or hybrid), `survey_time`
(morning or afternoon), `satisfaction` (0 to 100), `planted_topic`, `answer`. In Spanish: `origen`,
`id`, `edad`, `hijos`, `modalidad`, `momento_encuesta`, `satisfaccion`, `tema_introducido`,
`respuesta`.

Put in on purpose:

- **Five topics:** family, isolation, technology, overload and autonomy. Each answer has 3 to 6
  sentences. Each sentence belongs to the main topic with probability 0.7; otherwise its topic is
  drawn again, and may be the same. `planted_topic` is the main one.
- **What the topics depend on.** The probability of each topic follows a multinomial logit, with
  these coefficients and a random variation of each person (SD 0.4):
  - children raise *family* (1.3);
  - working only remotely raises *isolation* (1.1);
  - age raises *technology* (0.7 for every 15 years).
- **A variable with no effect:** `survey_time` was drawn at random. What an analysis finds there
  is chance.
- **Satisfaction** = 55 + 35 × autonomy + 15 × family − 30 × isolation − 35 × overload + error (SD
  10), where each topic is the proportion of the sentences of the answer, limited to 0 to 100.
- **One person who distorts a comparison.** `R137`, hybrid, says *printer* 12 times and nobody else
  says it. The usual keyness test gives it as the word that most distinguishes the hybrid group. It
  is the reason to look at how many people use a word.
- **Four people without text** (`R041`, `R118`, `R203`, `R266`), as in a real survey.

## Stories: the year I moved to another city

Columns: `origin`, `id`, `path` (improves or worsens), `wellbeing` (1 to 7), `planted_resource`,
`resource_sentences` (1 to 4), `negated_emotion`, `story`. In Spanish: `origen`, `id`, `trayectoria`,
`bienestar`, `recurso_introducido`, `frases_recurso`, `emocion_negada`, `relato`.

Put in on purpose:

- **An emotional path.** Of the 120 stories, 60 *improve* (unpleasant emotions at the start, pleasant
  ones at the end) and 60 *worsen* (the reverse). The total does not tell them apart: in Spanish,
  those that improve have 3.8 pleasant and 4.3 unpleasant words, and those that worsen 4.6 and 3.8. The
  order does.
- **Three constructs**, 40 stories each, inspired by self-determination theory: *autonomy* (decide,
  choose, freedom), *competence* (learn, achieve, solve) and *relatedness* (friends, neighbors,
  family). Each story has 1 to 4 sentences of its main construct and one of another.
- **Negated emotions.** In 40 stories the end has a sentence such as "I did not feel fear at any
  moment". A count that ignores the negation takes it for the opposite.
- **Wellbeing** = 2.7 + 1.2 if the story improves + 0.4 × `resource_sentences` + error (SD 0.6),
  limited to 1 to 7. It does not depend on which construct it is.

## Sessions by phases: a workshop on stress

Columns: `origin`, `case` (`C01` to `C03`), `week` (1 to 14), `phase` (A, the baseline; B, the workshop), `distress` (0 to 10, one decimal),
`distress_sentences`, `diary`. In Spanish: `origen`, `caso`, `semana`, `fase`, `malestar`, `frases_malestar`, `diario`.

Put in on purpose:

- **A multiple baseline across people:** `C01` begins the workshop in week 6, `C02` in week 8 and `C03` in week 10.
- **A clear change in two people and a small one in the third.** The sentences of distress of a diary are about 5, 4.5 and 4 before the workshop
  and 1.5, 1.5 and 3 during it; the score follows them.

## What the libraries find

Checked in R 4.3.3 on 2026-12-25, with the words of `R/corpus.R` and without stop words. It is a check
of the data, not of the module, which does not have these analyses yet.

- **Reinert** (rainette, 4 classes, segments of about 30 words): the four classes are the four worlds. Of
  the segments, 99 % in Spanish and 93 % in English fall in the class of their world.
- **stm in Spanish**, 5 topics: they are the five planted ones (93 % of the answers).
- **stm in English**, 5 topics: it joins isolation and technology in one and splits autonomy in two
  (78 %). With 6 topics all five appear (93 %). It is a good example of why the number of topics has
  to be examined and not assumed.
- **stm with variables:** in both languages, children go with family, and remote work with the topic that
  holds isolation.
- **Seeded constructs** (seededlda, one seed list and one run): the largest of the three constructs is
  the planted one in 71 % of the stories, in both languages; chance would give 33 %.

## Limits

- The texts are tidier than real ones: no spelling mistakes, no unfinished sentences, and topics
  better separated. A method that works here can fail with real texts, so these data do not
  validate it.
- The repeated sentences make the vocabulary of the open answers and the stories poorer than
  that of real people. For lexical diversity, use the interviews.
- `age` and `children` were drawn independently, so some combinations are unlikely.

Licence: that of the module, [GPL-3.0](../LICENSE).
