# -----------------------------------------------------------------------------
# NarrativeLab
# A jamovi module for the quantitative analysis of texts as a research
# strategy.
#
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
#
# This file is part of NarrativeLab.
#
# NarrativeLab is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 3 of the License,
# or (at your option) any later version.
#
# NarrativeLab is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
# See the GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with NarrativeLab.
# If not, see https://www.gnu.org/licenses/.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# Fixed text: the helps.
# ES: Texto fijo: las ayudas.
#
# Everything here explains the method or the option chosen, and never changes with the data.
# What speaks of the data is in R/texts.R and is written by R/interpret.R. The two are kept in
# different files on purpose: when jamovi has a help panel, this file moves there and the report
# keeps only the dynamic text. Until then one option, 'Helps', shows or hides
# all of it. Nothing outside this file reads these texts.
#
# ES: Todo lo de aquí explica el método o la opción elegida, y nunca cambia con los datos. Lo que
# habla de los datos está en R/texts.R y lo escribe R/interpret.R. Van en archivos distintos a
# propósito: cuando jamovi tenga un panel de ayuda, este archivo pasa allí y el informe se queda
# solo con el texto dinámico. Hasta entonces una opción, «Ayudas», lo muestra o lo
# oculta entero. Nada fuera de este archivo lee estos textos.
# -----------------------------------------------------------------------------
.nl_help_table <- function(.) list(

    guide = list(
        intro = .("Helps to choose the analysis before analysing: what each one answers, what it needs and, with your texts in front, whether they are enough."),
        intro_when = .("Use it at the start of a study, or when you are not sure that a method suits your data. It does not analyse the content of the texts."),
        guide_title = .("How to choose a method"),
        guide_question = .("Start with the question, not with the technique: write in one sentence what you want to know and about whom."),
        guide_design = .("Ask first about the design. Many people with a few interviews each lead to conclusions about the group. One person with many sessions leads to conclusions about that person: use Single Case."),
        guide_repeat = .("Interviews of the same person resemble each other. Never count two interviews as two people."),
        guide_length = .("Then look at how many texts there are and how long. Few long interviews suit Lexical Worlds; many answers suit Topics and Variables."),
        guide_limits = .("The limits of this guide come from simulations with made texts whose topics are clearly different. Real texts are harder: take them as a minimum."),
        guide_read = .("'Enough' means that the method can work with those texts, not that it will find something.")
    ),
    corpus = list(
        guide = .("Guide: %s"),
        choices_title = .("Your choices"),
        two_kinds = .("The blocks called Interpretation speak of your data and change with them. The guides are fixed text: untick 'Helps' in Report Content to hide them."),
        h_box_person = .("Document: one per person."),
        box_person = .("All the interviews of a person are joined into one document. It is the unit to compare people or to relate the texts with their other variables."),
        h_interview = .("Document: one per interview."),
        interview = .("Each interview is a document, also when a person has several. It is the unit to see change between moments. Interviews of one person resemble each other, so tests that take the documents as independent do not apply."),
        h_session = .("Document: one per session."),
        session = .("Each session has its value, and the sessions of a person are read in their order."),
        h_drop_asked = .("Interviewer: left out."),
        drop_asked = .("Only what the participant said is counted. The questions repeat the same words in every interview and would hide those of the participants."),
        h_keep_asked = .("Interviewer: counted."),
        keep_asked = .("The questions count as words of the document. The most frequent words may be those of the interview guide."),
        h_drop_notes = .("Notes in square brackets: left out."),
        drop_notes = .("What the transcriber wrote, as [laughs] or [pause], is not counted as words of anyone. If your transcripts mark speech with square brackets, untick the option."),
        h_unit_row = .("Document: one per row."),
        unit_row = .("Every row of the data is one document. If a participant has several rows (the turns of an interview, several open answers), put their identifier in Participant ID so that the rows are joined into one document."),
        h_unit_id = .("Document: one per participant (%s)."),
        unit_id = .("The rows with the same identifier are joined, in the order of the data, into one document. Check that the column holds only what the participant said: the questions of the interviewer would count as their words."),
        h_stop = .("Stop words: %d words on the list are left out."),
        stop = .("They are the Snowball list of the language, plus two words in Spanish (si, cada), with your changes. The list holds pronouns and negations (I, me, not), which may be what a study of narratives looks at: write them in 'Never leave out' to keep them. The number of words, the distinct words and the length of the documents always count every word."),
        h_nostop = .("Stop words: all kept."),
        nostop = .("Articles, prepositions and pronouns stay in the corpus. They are usually the most frequent words, and they say more about the style than about the topic."),
        h_numbers = .("Numbers: left out."),
        numbers = .("Tokens made only of digits (ages, dates, amounts) do not count as words."),
        h_nonumbers = .("Numbers: kept."),
        nonumbers = .("Tokens made only of digits (ages, dates, amounts) count as words.")
    ),

    textdesc = list(
        intro = .("Describes the texts: their size, the words they use most, how varied their vocabulary is and how easy they are to read. It describes and does not test: a difference seen here may be chance."),
        intro_when = .("Use it first, before comparing or classifying. It shows whether there is enough text, whether one person speaks for the rest and which words deserve a closer look."),
        guide_title = .("How to read the corpus tables"),
        guide_box = .("Interviews recognised shows what was read in the box. Check that no one is missing and that the turns match your transcript; Labels found shows who was taken as interviewer and as participant."),
        guide_docs = .("Documents is the number of texts analysed; Without text counts the empty ones, which are left out of every calculation."),
        guide_words = .("Words counts every word, repeated or not; Distinct words counts each one once. Distinct words grows with the length of the texts, so it does not compare the vocabulary of texts of different length."),
        guide_kept = .("Words kept is what remains without the stop words. No value is right or wrong: it depends on the language and on the kind of text."),
        guide_length = .("Words per document shows whether the documents are of similar length. When they are not, raw frequencies favour the long ones: compare rates instead."),
        guide_once = .("In a corpus, many of the distinct words appear only once. They say how varied the texts are, but no pattern can be read in them."),
        guide_corpus_matter = .("Why it matters: everything that follows is counted on these texts. A word said once weighs much more in a text of 30 words than in one of 3000, and the longest texts decide what is frequent in the whole."),
        guide_terms_title = .("How to read the frequencies"),
        guide_rate = .("Per 1000 words divides the times by all the words said, stop words included. It is the value to compare texts or groups that did not speak the same amount."),
        guide_people = .("People is how many use the word, and Largest part, how much of its use comes from the person who says it most. A word with one person, or with a large part, describes that person and not the group."),
        guide_terms_matter = .("Why it matters: words are counted, but people are studied. A hundred uses by one person are one case, and ten uses by ten people are ten."),
        guide_terms_plot = .("In the plot of the words, look for a step: a bar much longer than the next one separates what everyone talks about from the rest. With groups, compare the same word from one panel to another."),
        guide_mistake = .("A common mistake: a frequent word is not an important one. Look at how it is used, in Words in Context, before giving it a meaning."),
        guide_zipf = .("Rank and frequency: in almost any text the points fall near a straight line, few words used often and many used once. It is a property of language, not a finding about your participants."),
        guide_terms_report = .("In your report, give the rate and the number of people of each word, and say which words were left out."),
        guide_measures_title = .("How to read vocabulary and readability"),
        guide_ttr = .("Distinct words / words (TTR) falls as a text grows, because words come back. Do not compare it between texts of different length."),
        guide_mattr = .("MATTR is the mean of that ratio in windows of the same number of words, so it does compare texts of different length. From 0 to 1: higher, fewer repetitions."),
        guide_mtld = .("MTLD is how many words in a row, on average, a person says before repeating enough for the ratio to fall below 0.72. Higher, more varied."),
        guide_entropy = .("Entropy is higher when the use is spread over many words, and lower when a few take most of it. It also grows with the length of the text."),
        guide_which = .("Which one to use: MATTR to compare texts of different length, and MTLD to confirm it in texts of 100 words or more. If both point the same way, the conclusion is firmer. TTR and entropy describe one text, and are not for comparing long ones with short ones."),
        guide_reading_es = .("Readability goes up when the text is easier. INFLESZ scale: below 40, very hard; 40 to 55, somewhat hard; 55 to 65, normal; 65 to 80, fairly easy; above 80, very easy."),
        guide_reading_en = .("Readability goes up when the text is easier: 60 to 70 is standard English, below 30 very hard and above 90 very easy."),
        guide_transcript = .("In a transcript, the full stops were written by whoever transcribed. Readability and Words per sentence depend on them, so compare only texts transcribed in the same way. A varied vocabulary or an easy text is not better: it is a description."),
        guide_docs_plot = .("In the plot of the documents, each point is one. Look first at how much the groups overlap, and only then at their medians: two groups can have different medians and still be mostly alike."),
        guide_change_plot = .("In the plot of the change, each thin line is a person. If the lines go the same way, the change is of the group; if they cross, the median hides that some go up and others down."),
        guide_measures_report = .("In your report, name the measure and its window, the number of documents that have a value and, for readability, the formula and the language."),
        h_groups = .("Groups of words: formed on everything that was said."),
        groups = .("The ones that start or end with a stop word are left out, so 'bank of England' stays and 'of the' does not. No group joins two sentences or two turns."),
        h_group = .("Group: %s."),
        group = .("The rates of each group are divided by the words of that group. Differences are described, not tested: a few talkative people can create them."),
        h_window = .("Windows of %d words for MATTR."),
        window = .("Texts with fewer words have no value, instead of shortening the window for all of them. Use the same number to compare with another study.")
    ),

    context = list(
        intro = .("Shows how a word is used and which words go with it, and which words go together in the whole corpus."),
        intro_when = .("Use it when you already know which words matter, from Text Description or from your own question, and before giving them a meaning: the same word can be a complaint in one person and a memory in another."),
        guide_search_title = .("How to read the words you looked for"),
        guide_targets = .("Found as shows the forms that each entry found. With an asterisk, check that none is another word: cas* finds casa, but also castigo."),
        guide_place = .("Where they appear: each line is a document from its start to its end, and each mark, one use. Marks close together show a moment in which the person speaks about it."),
        guide_strength = .("Strength compares the times a word is near with the times expected by chance: 1 is double, 2 is four times, 0 is what chance gives. With two or three uses it is very unstable."),
        guide_near_people = .("People is how many say the word there. With one person, the association belongs to that person."),
        guide_search_example = .("An example of reading: 'tired' near 'work' 12 times when 3 would be expected (strength 2), in 9 people, supports that many link the two. The same 12 times in one person say something about that person."),
        guide_search_matter = .("Why it matters: a frequency says that a word is there, not what is said with it. The words around it, and then the passages, are what supports an interpretation."),
        guide_passages = .("The passages show what the participants said. Before sharing the report, check that nobody can be recognised."),
        guide_search_report = .("In your report, give the number of words at each side, the times each word appears and how many people say it. Quote passages only with the consent of the participants."),
        guide_together_title = .("How to read the words that go together"),
        guide_winner = .("These lists show only the strongest of very many pairs of words, so their first values are larger than they would be in new texts. Use them to know where to read, not to prove."),
        guide_colloc = .("Words that go together are said one after the other more often than their separate frequencies explain: names, set phrases, ideas that people express in the same way."),
        guide_z = .("Lambda is the strength of the association, and z divides it by its error: a large z needs both strength and enough uses."),
        guide_network = .("In the network, two words are joined when they are said close to each other. Size: how much the word is used. Width: times that the two are close. Colour: community. The distance on the paper measures nothing."),
        guide_central = .("Words joined to it is with how many a word appears. Bridge is how often it lies on the shortest path between others: a word can be little used and still link two subjects."),
        guide_mistake = .("A common mistake: a community of words is not a topic that the participants chose. It is a group of words that are said close together, and you give it a meaning after reading the passages."),
        guide_together_report = .("In your report, give the window, the number of words of the network and the times asked for to join two of them: with other values the communities change."),
        h_window = .("Near: up to %d words at each side."),
        window = .("The distance is the one of the text: stop words and punctuation count as places. A small number shows set phrases; a large one, subjects."),
        h_passages = .("Passages: shown."),
        passages = .("The results, and the file that is saved, hold sentences of the participants. Untick the option before sharing them.")
    ),

    compare = list(
        intro = .("Finds the words that one group says more than another, or that change between the interviews of the same people, and by how much. The test counts people and not words, so one talkative person does not make a difference."),
        intro_when = .("Use it when the groups or the moments were decided before looking at the words. The groups must be made of different people; to follow the same people, compare moments."),
        guide_words_title = .("How to read the words that differ"),
        guide_ratio = .("The log-ratio is the size of the difference: 0 is the same use, 1 is twice as much, 2 is four times and -1 is half. Look at it before p: a small difference can be significant with many people."),
        guide_three = .("Three questions decide what a difference is worth, and none replaces the others: how large it is (log-ratio), how sure it is (corrected p and interval) and how many people it belongs to (People who use it)."),
        guide_example = .("An example of reading: with a log-ratio of 2, an interval from 1 to 3 and 12 people of 20 against 3 of 20, the first group says the word four times more, between twice and eight times, and most of its people do. With the same log-ratio, an interval from -0.5 to 4.5 and 3 people, there is only a clue."),
        guide_interval = .("The interval comes from how much people differ within each side. When it is wide, the size of the difference is not known well; when it holds 0, neither is its direction."),
        guide_p = .("p is how often a difference as clear as this one appears when the people are shuffled. The corrected p takes into account that many words are compared at once: without it, 1 in 20 words would look different by chance."),
        guide_people = .("People who use it says whether a word belongs to the group. A word of three people out of thirty is not how the group talks."),
        guide_zero = .("When a side never says the word, 'how many times more' has no answer: any number is infinitely more than zero. The log-ratio is then computed with half a use, serves only to order the table and has no interval. Read the rate and the people of the side that does say it."),
        guide_no_difference = .("A word that does not differ is not a word used the same: it may be that there are too few people to see it. To say that two sides use a word alike, its whole interval has to be close to 0, and that is what the interpretation looks at under What they share."),
        guide_sets = .("The interpretation joins words that the same people tend to say (correlation between people of 0.2 or more). It is a help to find subjects, not a test: the subject appears when the passages are read."),
        guide_conclude_groups = .("What can be concluded: that these words go with one group or the other. What cannot: that belonging to the group makes people say them. The groups may also differ in age, in schooling or in what the interviewer asked, and only a random assignment rules that out."),
        guide_conclude_moments = .("What can be concluded: that the same people say these words more or less than before. What cannot: why. The time that has passed, what happened meanwhile or having been interviewed already also change what is said, and to tell them apart another group without the change is needed."),
        guide_rest = .("With more than two groups, each one is compared with all the others together. A word that two groups share against the rest may differ in both, and one that differs in a group does not say from which of the others. To see one pair, filter the data and leave only those two groups."),
        guide_ratio_plot = .("In the plot of the differences, each point is a word: the farther from the centre, the larger the difference, and the bar is its interval. In a filled point the word differs after the correction."),
        guide_effect_plot = .("In difference and frequency, the words most used are on the right. Rare words are scattered to the top and the bottom by chance alone, so being far from the centre means less on the left than on the right."),
        guide_keyness = .("G² and chi-square are the usual keyness. They are shown to compare with other studies, without p: in our simulations without any difference, their p called 21 to 34 of every 100 words different."),
        guide_mistake = .("A common mistake: a word that differs is not an explanation. Look at how each group uses it, in Words in Context."),
        guide_words_matter = .("Why it matters: the words of one person resemble each other. A test that counts words takes a talkative person for many people, and finds differences that another sample would not repeat."),
        guide_words_report = .("In your report, give the people of each group, how many words were compared, the log-ratio with its interval, the corrected p and which correction was used, and also how many did not differ. The conclusion and the Method paragraph, at the end, already bring it written with your numbers."),
        guide_similarity_title = .("How to read the similarity"),
        guide_cosine = .("The similarity compares all the words at once: 1 is the same words in the same proportions, 0 is no word in common."),
        guide_shuffled = .("It is lower in short texts, also without any difference. That is why it is read next to the value with the people shuffled: only a clearly lower one means that the groups talk in another way."),
        guide_distance = .("The words compared one by one and the whole answer different questions. Many small differences can move the whole without any word standing out, and one subject can make a few words differ while the way of talking stays the same."),
        guide_similarity_mistake = .("A common mistake: reading 0.80 as '80% alike'. The value has no such meaning, because the most frequent words weigh much more than the others. Compare it only with the one of the people shuffled and with the other pairs of the same table."),
        guide_map = .("In the map, the more intense the colour, the more alike the two groups talk. Look for a whole row paler than the others: that group talks in its own way."),
        guide_similarity_report = .("In your report, give the similarity together with the value of the people shuffled: alone, it cannot be compared with the one of another study."),
        h_groups = .("Groups: %s."),
        groups = .("Each person counts once, with all their interviews together. If people chose their group or were not assigned at random, a difference in words may come from anything else that separates the groups."),
        h_moments = .("Moments: compared within each person."),
        moments = .("Each person is compared with themselves, so what makes a person talk in their own way does not count as a difference. Without a control group, a change may also come from the time that has passed or from being interviewed again."),
        h_tested = .("Words compared: used at least %1$d times and by %2$d people."),
        why_tested = .("They are chosen on all the texts together, without looking at the groups. Lower limits compare more words, and then each one needs a clearer difference to survive the correction."),
        h_bh = .("Correction: share of false findings (Benjamini-Hochberg)."),
        why_bh = .("Of the words marked as different, about 5 in 100 may be false. It is the usual choice to explore a vocabulary."),
        h_max = .("Correction: any false finding (Westfall-Young)."),
        why_max = .("The probability that even one of the marked words is false is 5 in 100. It is stricter, for when each word supports a conclusion."),
        h_none = .("Correction: none."),
        why_none = .("About 5 of every 100 words will look different by chance. Use it only for a few words chosen before seeing the data."),
        h_shuffles = .("Shuffles: %1$d, with seed %2$d."),
        shuffles = .("The same seed gives the same p. With another seed, p changes a little; more shuffles make that change smaller."),
        h_exact = .("Test: exact."),
        exact = .("The people are few enough to go through every possible arrangement, so the seed does not matter.")
    ),

    worlds = list(
        intro = .("Finds the ways of speaking in a few long texts. It cuts them into segments and separates, again and again, the ones that do not use the same words. Each class that remains is a group of segments with a vocabulary in common: what Reinert called a lexical world."),
        intro_when = .("Use it with long interviews or narratives, to discover what is spoken about without deciding it before. It is not for short answers: with few words in each text, almost everything may fall into one class."),
        guide_classes_title = .("How to read the classes"),
        guide_segments = .("A segment is a piece of a text of about as many words as you asked for, cut at a full stop when there is one. The segments are classified, and not the people: one person can speak in several classes."),
        guide_tree = .("The tree is read from the left. The first division separates the two ways of speaking that are most apart, and the last one, the two that are closest. The number of each class is only its place in the tree."),
        guide_height = .("Where to stop: a division is worth keeping when you can tell its two classes apart by reading them. If you cannot, ask for one class fewer. There is no number that decides it for you."),
        guide_words = .("The words of a class are in more of its segments than elsewhere. The larger χ², the more typical. There is no p, because the classes were built with these same words: it would always be small."),
        guide_share = .("Largest part of one person warns you when a class is one person's. A subject of the group appears in the segments of several people."),
        guide_classes_example = .("An example of reading: if 'night' is in 40% of the segments of a class and in 2% of the others, whoever speaks in that class speaks of the night. If only one of 12 people speaks in it, it is that person's story and not a shared world."),
        guide_double = .("In the double classification the segments are joined in two ways and classified twice. A segment has a class only if both agree, so the classes are firmer and some segments are left without one."),
        guide_fragments = .("The typical fragments hold most of the words of their class, one per person when possible. They are what the participants said: before sharing the report, check that nobody can be recognised."),
        guide_mistake = .("A common mistake: naming a class from its first three words. The name comes after reading its fragments, and it is yours, not the program's. Say who gave it and how."),
        guide_matter = .("Why it matters: the classes come from the words that appear together, and not from categories decided before. They may show something you did not expect, but another number of classes or another length of the segments gives another picture."),
        guide_classes_report = .("In your report, give the number and length of the segments, the kind of classification, the number of classes and how you chose it, the percentage of each one, its first words with χ², and the segments without a class."),
        guide_people_title = .("How to read who speaks in each class"),
        guide_parts = .("Each row adds up to 100: it is how the segments of that text are shared among the classes. Main class is the largest one, and it is empty if two are tied."),
        guide_people_plot = .("In the plot, each bar is a text and each colour, a class. A bar of almost one colour is someone who speaks of one thing; if a colour is in all the bars, it is common ground."),
        guide_people_conclude = .("What can be concluded: that one group gives more room to a class. What cannot: that it cares more about it, or that the group is the reason. The questions of the interview also decide what is spoken about."),
        guide_test = .("To compare groups each person counts once, with the part of their segments in each class. p comes from shuffling the people and not the segments, because the segments of one person resemble each other."),
        guide_save = .("You can save the main class, for a contingency table, or the part of each class, for a correlation or an ANOVA. As the parts add up to 100, leave one out if you put them together in a regression."),
        guide_people_report = .("In your report, give the mean percentage of each class in each group, the number of people, the corrected p and that the test shuffles people."),
        h_simple = .("Classification: simple, with %d classes at most."),
        why_simple = .("At each step the class with most segments is divided. The number of classes is your decision: go up while you can tell the new ones apart by reading them, and stop when two say the same."),
        h_double = .("Classification: double, with %d classes at most."),
        why_double = .("Of the possible sets of classes, the one with the strongest agreement between the two classifications is kept."),
        h_segments = .("Segments: about %1$d words, joined up to %2$s kept words."),
        why_segments = .("A segment has to be short enough to speak of one thing and long enough to have several words that count. The ones with few are joined to the next one of the same text. Between 30 and 50 words is usual."),
        and_then = .("%1$d and %2$d"),
        h_least = .("Words used in at least %1$d segments; classes divided from %2$d segments."),
        why_least = .("A word of one or two segments cannot join anything. The second limit avoids classes with a handful of segments."),
        h_fragments = .("Fragments: shown."),
        why_fragments = .("The results, and the file that is saved, hold what the participants said. Untick the option before sharing them."),
        h_group = .("Compared by: %s."),
        why_group = .("The classes are made without looking at the group, so the comparison is not decided beforehand. If people chose their group, a difference may come from anything else that separates them."),
        h_moments = .("Compared by: the interviews of the same people."),
        why_moments = .("Each person is compared with themselves. Without a control group, a change may also come from the time that has passed or from being interviewed again.")
    ),
    topics = list(
        guide_topics_title = .("How to read the topics"),
        intro = .("Finds what many texts speak of. A topic is a group of words that tend to appear in the same texts, and each text has a part of every topic. Then it says which topics go with the variables of the people, or change between their interviews."),
        intro_when = .("Use it with many texts, about ten or more for each topic: the open answers of a survey, or interviews cut into segments. With a few long interviews, Lexical Worlds suits them better; if you already know what you are looking for, use Guided Constructs."),
        guide_topic = .("A topic is not an idea of the participant: it is a group of words that appear together. The program finds the group, and its meaning and its name are given by you after reading the texts."),
        guide_part = .("The topics are not boxes: a text can be 70% of one and 30% of another. The percentage of each topic is how much of everything that was said belongs to it."),
        guide_own = .("Look at two columns of the words: how much of the topic each one takes, and how much of its use is of the topic. The first says what is spoken about; the second, what sets it apart from the others."),
        guide_example = .("An example of reading: if 'night' takes 5% of a topic and 95% of its use is there, that topic is about the night. If only 30% is, the night is spoken about in several topics and does not tell which one this is."),
        guide_steady = .("Words that return says whether the topic would be there with other participants. From 7 of 10 it is firm; below 5, another sample could give another topic. These limits are a guide and not a rule."),
        guide_quality = .("Coherence and exclusivity compare models of the same texts. A topic of very common words is coherent but not exclusive; one of rare words, the opposite. Look for a balance, and do not compare them with those of another study."),
        guide_choice = .("How many topics: there is no right number. Choose first the ones that hold when some people are missing, and among them the number whose topics you can tell apart by reading. With more topics you see more detail; with fewer, the whole."),
        guide_choice_plot = .("In the plot, each circle is a number of topics. The best place is up and to the right, and a darker circle holds better."),
        guide_links = .("The topics that go together: above 0, whoever speaks of one tends to speak of the other. As the parts add up to 100, some below 0 is expected."),
        guide_texts = .("The typical texts are the ones where the topic takes most room. They are what the participants said: before sharing the report, check that nobody can be recognised."),
        guide_mistake = .("A common mistake: taking the topics for the answer. They are a way of ordering the texts, and another number of topics orders them in another way. The finding is what you can defend after reading."),
        guide_matter = .("Why it matters: the topics come from all the texts at once and in the same way, so you can compare people without having coded each answer by hand, and without the last ones being coded differently from the first."),
        guide_topics_report = .("In your report, give the number of topics and how you chose it, the first words and the percentage of each one, the name that you gave it and how, and how steady they are."),
        guide_people_title = .("How to read the topics and the variables"),
        guide_row = .("The parts of each text add up to 100. In the plot each bar is a text or, with more than 30, the mean of a group; each colour is a topic."),
        guide_points = .("The differences are in percentage points. An example: if a topic takes 20% of what is said by those with children and 12% by the others, the difference is 8 points. For a number such as age, it is how much the topic moves when age goes up by one standard deviation."),
        guide_test = .("Each person counts once, however many texts they have. p says how often a difference like this one, or larger, would appear if the variable had nothing to do with the topic. The usual test of topic models counts texts and not people, and in our simulations it found differences that did not exist up to 25% of the time instead of 5%."),
        guide_several = .("With several variables, each difference is the one that remains when the others do not change. If two variables go very close together, such as age and years of work, neither may come out clear although one of them matters."),
        guide_cross = .("A crossing (×) asks whether the difference between groups is the same for everyone. If it is clear, do not speak of the difference between groups without saying for whom."),
        guide_moments = .("The change between interviews compares each person with themselves. Only people with both interviews count."),
        guide_effects_plot = .("In the plot of the differences, each point is a topic and its bar, the interval: the sizes that are compatible with the data. If it crosses the zero line, there may be no difference. A long bar means that the size is not well known."),
        guide_conclude = .("What can be concluded: that some people speak more of a topic. What cannot: that the topic matters more to them, or that the variable is the reason."),
        guide_save = .("You can save the part of each topic for a correlation, a regression or an ANOVA in jamovi. As the parts add up to 100, leave one out if you put them together in a regression."),
        guide_people_report = .("In your report, give the difference in points with its interval, the corrected p, the number of people, and that the test shuffles people and not texts."),
        h_topics = .("Topics: %d."),
        why_topics = .("The number is your decision. Tick the comparison of several numbers of topics to see which ones hold when some people are missing."),
        h_least = .("Words used in at least %d texts or segments."),
        why_least = .("A word of one text cannot join two texts. With many texts you can raise the limit: the topics hardly change, and the calculation is faster."),
        h_cut = .("Texts: cut into segments of about %d words."),
        why_cut = .("The model counts words that appear together, and in a long text everything appears together. The score of each text is the mean of its segments."),
        h_variables = .("Variables: %s."),
        why_variables = .("They are not used to form the topics. The program can do it, but then the scores of each person are drawn towards those of their group, and the comparison would find in part what the model had put there."),
        h_texts = .("Typical texts: shown."),
        why_texts = .("The results, and the file that is saved, hold what the participants said. Untick the option before sharing them.")
    ),
    constructs = list(
        guide_constructs_title = .("How to read the constructs"),
        intro = .("Measures how much each text speaks of what you are looking for. You write a few words of each construct, its seed words, and the program finds the others that are said with them and gives each text a score in every construct. Then it says which constructs go with the variables of the people, change between their interviews or change from the start to the end of the text."),
        intro_when = .("Use it when the theory tells you what to look for: autonomy, support, stigma. If you want the texts to say what is in them, use Topics and Variables or Lexical Worlds."),
        guide_seeds = .("The seed words are the most important decision. Choose words that the participants would use and not the ones of the theory: nobody says 'self-efficacy', but many say 'I managed'. Four or more for each construct, and none in two."),
        guide_star = .("An asterisk stands for any ending: 'decid*' finds decido, decidí and decidir. Look in the table of the seed words at what each one finds, because it can also find what you did not want."),
        guide_score = .("The score is the percentage of the text that is of the construct. An example: 40 in 'Support' means that about 40 of every 100 words that count are of that construct. It says how much it is spoken about, and not whether the person has it: someone may speak a lot of support because they lack it."),
        guide_rest = .("The rest gathers what is of no construct. Without it, everything would be shared among the constructs, also what has nothing to do with them. If the rest is very mixed, ask for more free topics."),
        guide_agreement = .("Agreement with its seeds tells whether the construct is still the one you wrote. From 0.50 it follows them; near 0, the model has used that place for another subject."),
        guide_stability = .("Stability tells how much of the score is chance. The model draws random numbers, and two runs do not give the same. From 0.80 the scores hardly change; below 0.60, do not compare people with them. These limits are a guide and not a rule."),
        guide_added = .("The added words are what the participants contribute. If they fit the construct, they widen it; if they do not, they warn you that it is mixed with something else."),
        guide_mistake = .("A common mistake: taking the score as a test of the construct. It is a measure that has yet to be shown valid: read the texts with the highest and the lowest scores, or compare it with a questionnaire if you have one."),
        guide_matter = .("Why it matters: it lets you look for what your theory says in all the texts at once and in the same way, and take the score to an ANOVA, a correlation or a regression."),
        guide_constructs_report = .("In your report, give all the seed words and how you chose them, how many were found, the stability, the agreement with the seeds, and what you did to check that the score measures the construct."),
        guide_people_title = .("How to read the constructs and the variables"),
        guide_row = .("The parts of each text add up to 100, with the rest. In the plot each bar is a text or, with more than 30, the mean of a group; each colour is a construct."),
        guide_points = .("The differences are in percentage points. An example: if a construct takes 30% of what one group says and 20% of the other, the difference is 10 points. For a number such as age, it is how much the score moves when age goes up by one standard deviation."),
        guide_test = .("Each person counts once, however many texts they have. p says how often a difference like this one, or larger, would appear if the variable had nothing to do with the construct."),
        guide_within = .("The start, the middle and the end are the three thirds of each text. A line that goes up means that the construct takes more room as the story goes on. With interviews, look first at whether the questions came in the same order for everyone."),
        guide_conclude = .("What can be concluded: that some people speak more of a construct. What cannot: that they have more of it, or that the variable is the reason."),
        guide_save = .("You can save the score of each construct for a correlation, a regression or an ANOVA in jamovi. If you ran it with other seed words, save it again under another name to compare both."),
        h_constructs = .("Constructs: %s."),
        why_constructs = .("They come from you and not from the data: whoever reads your report needs to see all the seed words to judge them. They are kept although few texts have them, also if they are stop words."),
        h_rest = .("Free topics: %d."),
        why_rest = .("They leave room for what you did not look for. With 0, the constructs also take what is not theirs."),
        h_weight = .("Weight of the seed words: %s."),
        why_weight = .("How much the model holds on to them: 0.01 is the usual value of the program. If a construct goes away from its seeds, try 0.05 before changing anything else."),
        h_sequential = .("Each segment takes the previous one into account: %s."),
        why_sequential = .("In a conversation, what follows usually goes on with the same subject. It helps with short segments, which have few words by themselves; if the subject changes at every turn, untick it."),
        h_repeats = .("Repetitions: %d."),
        why_repeats = .("The model is made that many times more, and the run shown is the one that most resembles the others. In our tests with the example stories, single runs sometimes lost a construct and the one chosen this way did not.")
    ),
    emotions = list(
        guide_categories_title = .("How to read the categories"),
        intro = .("Counts how much each text uses the words of a dictionary that you bring: emotions, or any other set of categories. It tells apart what is denied, says how much of the text the dictionary recognises, and then how each category goes along the text and which ones go with the variables of the people or change between their interviews."),
        intro_when = .("Use it when you know which words count for each category, or have a published dictionary with permission to use it. If you only know some of them, Guided Constructs looks for the others."),
        guide_percent = .("The score is the uses in each 100 words. An example: 2 in 'Sadness' means that two of every 100 words said are of that category. It is divided by all the words because whoever speaks more would otherwise always have more. They are small numbers: in everyday speech, most words belong to no emotion."),
        guide_star = .("An asterisk stands for any ending: 'sad*' finds sad, sadness and sadly. Look in the table of the words at what each one finds, because it can also find what you did not want: 'mal*' finds maleta."),
        guide_denied = .("A word is taken as denied when 'no', 'never', 'without' or a similar one goes a few words before it, with no comma or full stop in between. It is a simple rule, and it fails with some sentences: 'I do not think that she was sad' is right by chance, and 'not that I was afraid, but' is not. Look at the passages."),
        guide_coverage = .("How much it recognises says whether the dictionary suits these texts. There is no value that is good for all: a dictionary of emotions recognises a small part, and one of everyday subjects, much more. What matters is that it is similar in the groups you compare; if one of them speaks in another way, it will seem to feel less."),
        guide_missing = .("The table of frequent words is for completing the dictionary: it has what these people say often and no category holds. Decide which ones to add before looking at the differences between groups, not after."),
        guide_own = .("The program brings no dictionary, because the best known ones ask not to be redistributed. The example is short, was written for the example texts and has not been validated: use it to learn, and not to conclude."),
        guide_mistake = .("A common mistake: saying that somebody is sad because their score in sadness is high. They may be speaking of the sadness of another person, of one that has passed, or quoting."),
        guide_matter = .("Why it matters: the same rule is applied to all the texts, anybody can repeat it with your dictionary, and it is known exactly which words are behind each number."),
        guide_report = .("In your report, say where the dictionary comes from and whether it is validated in this language and with people like yours, how many entries were found, how much it recognised, what was done with what is denied, and give the words of each category in an appendix."),
        guide_people_title = .("How to read the categories and the variables"),
        guide_row = .("In the plot each category has its panel. The small points are the texts and the diamond is the mean of the people of the row. Look at how much the clouds of points mix, and not only at the diamonds."),
        guide_balance = .("The balance needs to know which categories are pleasant and which are not: write (+) or (-) after their name. It adds the first ones and takes away the others. Two texts with a balance of 0 can be very different: one without emotions, and another with many of both kinds."),
        guide_points = .("The differences are in uses in each 100 words. An example: if a group uses 3 and the other 2, the difference is 1 point, which is half as much again. For a number such as age, it is how much the score moves when age goes up by one standard deviation."),
        guide_test = .("Each person counts once, however many texts they have. p says how often a difference like this one, or larger, would appear if the variable had nothing to do with the category."),
        guide_within = .("The way of the texts is the mean of all of them, part by part: it does not say that each story goes like that. When some improve and others get worse, the mean is flat; put the group to see a line for each one."),
        guide_short = .("In a short text a single word weighs a lot. A category that is always 4% of the speech can give from 1 to 8 in a text of 100 words, and from 2.8 to 5.3 in one of 1000."),
        guide_save = .("You can save the score of each category, the balance and how much was recognised, for a correlation, a regression or an ANOVA in jamovi. With one score per session, Single Case says whether one person changes from one phase to another."),
        h_dictionary = .("Dictionary: %1$d entries in %2$d categories."),
        why_dictionary = .("It comes from you and decides everything else: whoever reads your report needs to see its words to judge the results."),
        h_denied_apart = .("Denied words: left out, with a negation up to %d words before."),
        h_denied_turn = .("Denied words: on the other side of the balance, with a negation up to %d words before."),
        why_denied = .("A wider reach finds more negations and makes more mistakes. Three words cover 'I am not very sad' without reaching the next idea."),
        h_denied_count = .("Denied words: counted."),
        why_denied_count = .("It measures of what subject people speak, also to deny it. To measure what they say they feel, leave them out."),
        h_accents = .("Accents: they count."),
        why_accents = .("In Spanish an accent can change the word. If your texts were written without care for them, ignore them."),
        h_no_accents = .("Accents: ignored."),
        why_no_accents = .("It finds the words of people who write without accents. As a price, it can join two words that only the accent tells apart."),
        why_variables = .("They are tested together, with one mean per person: each difference is the one that remains with the others held still.")
    ),
    singlecase = list(
        guide_phases_title = .("How to read the phases"),
        intro = .("Follows one person, or a few, session after session: how what they say, or a score, changes from a baseline to the phases that come after it, such as a treatment, a course or a new situation."),
        intro_when = .("Use it when you have many sessions of few people. With two or three interviews of many people, use Emotions and Categories, which compares the moments by people."),
        guide_baseline = .("The baseline is the phase of the first session: what the person did before anything changed. Each other phase is compared with the baseline before it. If the baseline comes back (A, B, A, B), each B is compared with its own A."),
        guide_trend = .("Look first at where the baseline was going. An example: if the discomfort was already going down before the treatment, going on down after it proves nothing. That is why a good baseline is long and flat."),
        guide_how_many = .("Five sessions in each phase are usually asked for, and three is the least. With fewer than three, only the means are given."),
        guide_mistake = .("A common mistake: saying that the treatment worked because the measure changed after it began. With one person who changes once, anything else that happened then explains it just as well."),
        guide_matter = .("Why it matters: the change is seen in the person, and not in the mean of many. When it is repeated three times (by going back to the baseline, or in three people who begin at different moments), it can be attributed to the phase."),
        guide_report = .("In your report, give the plot with all the sessions, how many there are in each phase, how the start of the phase was decided, the measure with its words, the effect sizes with their intervals, and also the people who did not change."),
        guide_effects_title = .("How to read the size of the change"),
        guide_nap = .("NAP takes each session of the baseline with each one of the phase. An example: 0.90 means that in 90 of each 100 pairs the second is on the good side. 0.50 is no difference. As a guide: up to 0.65 small, up to 0.92 medium, and from 0.93 large (Parker and Vannest, 2009)."),
        guide_tau = .("Tau-BC first takes away the trend that the baseline had. If NAP is high and Tau-BC is low, the change was already on its way."),
        guide_percent = .("The % of change compares the means: -50% is half of what it was. It is the easiest one to tell, and the one that can be compared between people and studies that measure in the same way."),
        guide_smd = .("SMD divides the change by how much the baseline varies. With a very steady baseline it can be enormous, so do not compare it with the 0.2, 0.5 and 0.8 of the studies of groups."),
        guide_none = .("None of these values says what caused the change, nor whether it matters to the person: that is for the design and for the person to say."),
        guide_regression_title = .("How to read the regression by phases"),
        guide_terms = .("It draws a line in each phase. The change of level is the jump between the two lines when the phase begins; the change of the trend, how much more the second one goes up or down in each session. An example: a level of -3 and a trend of 0 is a drop that is kept."),
        guide_alike = .("Sessions close in time usually resemble each other, and then the p are smaller than they should be. The option for resembling sessions tries to correct it, but it needs long series: with 12 sessions it makes more mistakes and not fewer, and with 30 it only helps when they resemble each other a lot."),
        guide_p = .("So do not decide with this p alone. Look at the plot, the overlap and the people in whom it is repeated."),
        guide_random_title = .("How to read the randomisation test"),
        guide_draw = .("If the first session of the phase was drawn, the test repeats the draw: what difference would have come out if the phase had begun at another session. p is the share of the draws with a difference like yours or larger."),
        guide_least = .("It only counts if there was a real draw, before beginning, among the sessions that this panel describes. If the start was decided by looking at how the person was, its p means nothing."),
        guide_smallest = .("With one person and five sessions at least in each phase, 29 sessions are needed for p to be able to reach .05. With three people who begin at different moments, 12 sessions of each one are enough."),
        h_baseline = .("Comparison: each phase with the baseline before it."),
        why_baseline = .("Neighbouring phases share almost everything but the change. Comparing the first with the last one mixes the change with all the time in between."),
        h_category = .("Measure: words of a category."),
        why_category = .("Decide the words before looking at the sessions. If they are chosen by looking at what changed, any person seems to change."),
        h_window = .("Measure: MATTR with a window of %d words."),
        why_window = .("The proportion of distinct words falls as a text gets longer; in windows of the same size, long and short sessions can be compared."),
        h_none = .("Direction: none was said."),
        h_up = .("Direction: it was expected to go up."),
        h_down = .("Direction: it was expected to go down."),
        why_direction = .("It turns NAP and Tau-BC around so that high is good, and it makes the randomisation test look at one side. Say it before looking at the data; without a direction, high means that the phase is higher."),
        h_independent = .("Regression: sessions taken as independent."),
        why_independent = .("With few sessions it makes fewer mistakes than the correction. If the sessions resemble each other (autocorrelation of 0.3 or more), it finds a false change in one or two of each ten cases, more often in the slope and in long series."),
        h_alike = .("Regression: resembling sessions, AR(1)."),
        why_alike = .("It is for long series. With 20 sessions per person or fewer it finds more false changes than the ordinary one; with 60, and sessions that resemble each other, fewer, though still more than 5 in 100."),
        h_draw = .("Draw: at least %d sessions in each phase."),
        why_draw = .("It has to be the rule that was used to draw, and not the shortest phase that came out.")
    )
)

.nl_help <- function(lang, section, key) {
    if (is.null(lang$helps))
        lang$helps <- .nl_help_table(lang$tr)
    value <- lang$helps[[section]][[key]]
    if (is.null(value)) paste0("[missing help: ", section, ".", key, "]") else value
}

# -----------------------------------------------------------------------------
# .nl_show_guides() / .nl_show_choices()
#
# The guides of an analysis, written before any calculation, and the explanation of the
# choices, which also depends only on the options. `guides` names, for each Text result, its
# title and its points; the first result, `intro`, says what the analysis is for.
# ES: Las guías de un análisis, escritas antes de calcular, y la explicación de las elecciones,
# que también depende solo de las opciones.
# -----------------------------------------------------------------------------
.nl_show_guides <- function(results, lang, section, guides) {
    txt <- function(key) .nl_help(lang, section, key)
    .nl_write(results$intro, .nl_guide_md(paragraphs = c(txt("intro"), txt("intro_when"), .nl_help(lang, "corpus", "two_kinds"))))
    for (name in names(guides))
        # A guide without texts is about something that was not asked for.
        # ES: Una guía sin textos trata de algo que no se pidió.
        if (is.null(guides[[name]])) results[[name]]$setVisible(FALSE)
        else .nl_set_guide(results[[name]], txt(guides[[name]][1]), label = .nl_help(lang, "corpus", "guide"),
                      items = vapply(guides[[name]][-1], txt, "", USE.NAMES = FALSE))
}

.nl_show_choices <- function(results, lang, pairs)
    .nl_set_guide(results$choicesGuide, .nl_help(lang, "corpus", "choices_title"), pairs = pairs,
                  label = .nl_help(lang, "corpus", "guide"))

# -----------------------------------------------------------------------------
# .nl_corpus_choices()
# One paragraph per decision about the texts, for the guide of the choices.
# ES: Un párrafo por cada decisión sobre los textos.
# -----------------------------------------------------------------------------
.nl_corpus_choices <- function(o, corpus, lang) {
    txt <- function(key) .nl_help(lang, "corpus", key)
    Filter(Negate(is.null), list(
        if (corpus$docs$unit == "session") c(txt("h_session"), txt("session"))
        else if (corpus$docs$unit == "interview") c(txt("h_interview"), txt("interview"))
        else if (o$source == "box") c(txt("h_box_person"), txt("box_person"))
        else if (is.null(o$docId)) c(txt("h_unit_row"), txt("unit_row"))
        else c(sprintf(txt("h_unit_id"), o$docId), txt("unit_id")),
        if (o$source == "box") {
            if (isTRUE(o$dropInterviewer)) c(txt("h_drop_asked"), txt("drop_asked"))
            else c(txt("h_keep_asked"), txt("keep_asked"))
        },
        if (o$source == "box" && isTRUE(o$dropNotes)) c(txt("h_drop_notes"), txt("drop_notes")),
        if (isTRUE(o$removeStop)) c(sprintf(txt("h_stop"), length(corpus$stop_words)), txt("stop"))
        else c(txt("h_nostop"), txt("nostop")),
        if (isTRUE(o$removeNumbers)) c(txt("h_numbers"), txt("numbers"))
        else c(txt("h_nonumbers"), txt("nonumbers"))))
}

# The choices of each analysis, after the ones about the texts.
# ES: Las elecciones de cada análisis, tras las de los textos.
.nl_textdesc_choices <- function(o, corpus, lang) {
    txt <- function(key) .nl_help(lang, "textdesc", key)
    c(.nl_corpus_choices(o, corpus, lang),
      if (o$ngram != "1") list(c(txt("h_groups"), txt("groups"))),
      if (!is.null(corpus$group$group)) list(c(sprintf(txt("h_group"), o$group), txt("group"))),
      if (isTRUE(o$showVocab)) list(c(sprintf(txt("h_window"), o$window), txt("window"))))
}

.nl_context_choices <- function(o, corpus, lang) {
    txt <- function(key) .nl_help(lang, "context", key)
    c(.nl_corpus_choices(o, corpus, lang), list(c(sprintf(txt("h_window"), o$window), txt("window"))),
      if (isTRUE(o$showPassages) && length(.nl_search_terms(o$search)) > 0) list(c(txt("h_passages"), txt("passages"))))
}

# `corpus_options` are the ones of the comparison, which sets the document by itself.
# ES: `corpus_options` son las de la comparación, que fija por sí misma el documento.
.nl_compare_choices <- function(o, corpus_options, corpus, exact, lang) {
    txt <- function(key) .nl_help(lang, "compare", key)
    c(list(if (o$compare == "moments") c(txt("h_moments"), txt("moments")) else c(sprintf(txt("h_groups"), o$group), txt("groups"))),
      .nl_corpus_choices(corpus_options, corpus, lang),
      list(c(sprintf(txt("h_tested"), o$minCount, o$minPeople), txt("why_tested")),
           c(txt(paste0("h_", o$adjust)), txt(paste0("why_", o$adjust))),
           if (exact) c(txt("h_exact"), txt("exact"))
           else c(sprintf(txt("h_shuffles"), o$shuffles, o$seed), txt("shuffles"))))
}

.nl_worlds_choices <- function(o, corpus, lang) {
    txt <- function(key) .nl_help(lang, "worlds", key)
    double <- o$method == "double"
    c(.nl_corpus_choices(o, corpus, lang),
      list(c(sprintf(txt(paste0("h_", o$method)), o$classes), txt(paste0("why_", o$method))),
           c(sprintf(txt("h_segments"), o$segmentSize, if (double) sprintf(txt("and_then"), o$minWords, o$minWords2) else o$minWords),
             txt("why_segments")),
           c(sprintf(txt("h_least"), o$minSegments, o$minMembers), txt("why_least"))),
      if (isTRUE(o$showGroups))
          if (!is.null(o$group)) list(c(sprintf(txt("h_group"), o$group), txt("why_group")))
          else if (o$unit == "interview") list(c(txt("h_moments"), txt("why_moments"))),
      if (isTRUE(o$showFragments)) list(c(txt("h_fragments"), txt("why_fragments"))))
}

.nl_topics_choices <- function(o, corpus, lang, names) {
    txt <- function(key) .nl_help(lang, "topics", key)
    c(.nl_corpus_choices(o, corpus, lang),
      list(c(sprintf(txt("h_topics"), o$topics), txt("why_topics"))),
      if (isTRUE(o$cut)) list(c(sprintf(txt("h_cut"), o$segmentSize), txt("why_cut"))),
      list(c(sprintf(txt("h_least"), o$minSegments), txt("why_least"))),
      if (isTRUE(o$showEffects) && length(names) > 0) list(c(sprintf(txt("h_variables"), .nl_enumerate(names, lang)), txt("why_variables"))),
      if (isTRUE(o$showTexts)) list(c(txt("h_texts"), txt("why_texts"))))
}

.nl_constructs_choices <- function(o, corpus, lang, seeds, names) {
    txt <- function(key) .nl_help(lang, "constructs", key)
    c(.nl_corpus_choices(o, corpus, lang),
      list(c(sprintf(txt("h_constructs"), .nl_enumerate(names(seeds), lang)), txt("why_constructs")),
           c(sprintf(txt("h_rest"), o$residual), txt("why_rest")),
           c(sprintf(txt("h_weight"), format(o$seedWeight)), txt("why_weight"))),
      if (isTRUE(o$cut)) list(c(sprintf(.nl_help(lang, "topics", "h_cut"), o$segmentSize), .nl_help(lang, "topics", "why_cut"))),
      if (isTRUE(o$cut) && isTRUE(o$sequential)) list(c(sprintf(txt("h_sequential"), format(o$carry)), txt("why_sequential"))),
      if (o$repeats > 0) list(c(sprintf(txt("h_repeats"), o$repeats), txt("why_repeats"))),
      if (isTRUE(o$showEffects) && length(names) > 0)
          list(c(sprintf(.nl_help(lang, "topics", "h_variables"), .nl_enumerate(names, lang)), .nl_help(lang, "topics", "why_variables"))),
      if (isTRUE(o$showTexts)) list(c(.nl_help(lang, "topics", "h_texts"), .nl_help(lang, "topics", "why_texts"))))
}

.nl_emotions_choices <- function(o, corpus, lang, found, names) {
    txt <- function(key) .nl_help(lang, "emotions", key)
    c(.nl_corpus_choices(o, corpus, lang),
      list(c(sprintf(txt("h_dictionary"), nrow(found$entries), found$k), txt("why_dictionary")),
           if (o$negation == "count") c(txt("h_denied_count"), txt("why_denied_count"))
           else c(sprintf(txt(paste0("h_denied_", o$negation)), o$negationWindow), txt("why_denied")),
           if (isTRUE(o$ignoreAccents)) c(txt("h_no_accents"), txt("why_no_accents")) else c(txt("h_accents"), txt("why_accents"))),
      if (isTRUE(o$showEffects) && length(names) > 0)
          list(c(sprintf(.nl_help(lang, "topics", "h_variables"), .nl_enumerate(names, lang)), txt("why_variables"))),
      if (isTRUE(o$showPassages)) list(c(.nl_help(lang, "context", "h_passages"), .nl_help(lang, "topics", "why_texts"))))
}

.nl_singlecase_choices <- function(o, corpus, lang) {
    txt <- function(key) .nl_help(lang, "singlecase", key)
    c(if (!is.null(corpus)) .nl_corpus_choices(.nl_case_corpus(o), corpus, lang),
      list(c(txt("h_baseline"), txt("why_baseline"))),
      if (o$measure == "category") list(c(txt("h_category"), txt("why_category"))),
      if (o$measure == "mattr") list(c(sprintf(txt("h_window"), o$window), txt("why_window"))),
      list(c(txt(paste0("h_", o$direction)), txt("why_direction"))),
      if (isTRUE(o$showRegression)) list(if (isTRUE(o$autocorrelation)) c(txt("h_alike"), txt("why_alike")) else c(txt("h_independent"), txt("why_independent"))),
      if (isTRUE(o$randomStart)) list(c(sprintf(txt("h_draw"), o$minPhase), txt("why_draw"))))
}
