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
# Report text: names, notices and what speaks of the data. The fixed text that explains the
# method is in R/help-texts.R.
# ES: Texto del informe: nombres, avisos y lo que habla de los datos. El texto fijo que explica
# el método está en R/help-texts.R.
#
# Every string is an English `.()` literal so that jamovi's compiler extracts it into
# jamovi/i18n/es.po (CODE_STYLE.md section 20). The argument of `.()` is never built
# with paste() or sprintf(): the template is translated and then filled.
#
# ES: Cada texto es un literal `.()` en inglés para que el compilador de jamovi lo
# extraiga a jamovi/i18n/es.po. El argumento de `.()` nunca se arma con paste() ni
# sprintf(): se traduce la plantilla y luego se llena.
# -----------------------------------------------------------------------------
.nl_text_table <- function(.) list(

    corpus = list(
        no_text = .("The column %s has no text to analyse. Choose a column that holds the answers or the transcripts, one text per cell."),
        wrong_language = .("Check the language in 'Text Preparation': the stop words of the other language are %1$.0f%% of what was said, and the ones of the chosen language %2$.0f%%."),
        no_words = .("No words are left after splitting the texts of the column %s: they hold only numbers, symbols or punctuation. Choose another column, or untick 'Leave out numbers'."),
        no_id = .("%d row(s) with text have no participant ID. Each one is kept as a separate document; fill in the ID if they belong to a participant."),
        none_kept = .("Every word of the corpus is on the list of stop words, so no word is kept. Write the words you need in 'Never leave out', or untick 'Leave out stop words'."),
        read_as_interviewer = .("Interviewer"),
        read_as_participant = .("Participant"),
        unnamed = .("Interview %d"),
        box_no_text = .("The box has no words of a participant. Write ### and a code before each person and a label at the start of each turn (E: asks, P: answers), and check the labels in 'Who Speaks in the Interviews'."),
        box_no_words = .("No words are left after splitting the interviews: they hold only numbers, symbols or punctuation. Check the box, or untick 'Leave out numbers'."),
        no_head = .("No line starts with ###, so the whole box is read as one interview. Write ### and a code before each person."),
        nameless = .("%d interview(s) have no code after ### and are named by their position. Write the code to link them with the data."),
        repeated = .("Written more than once: %s. The texts were joined; if one was pasted twice, delete the copy. If they are different interviews of one person, name each one: ### P01 | 1 and ### P01 | 2."),
        label_both = .("These labels are in both lists and are read as the interviewer: %s."),
        silent = .("No words of the participant were found in: %s. Check the labels in 'Who Speaks in the Interviews'."),
        before_head = .("Text before the first ### belongs to no one and is left out: line(s) %s."),
        unlabelled = .("Text between ### and the first label is left out, because it does not say who speaks: line(s) %s."),
        unknown_label = .("These lines start with what looks like a label that is in neither list, so they were read as part of the turn above: line(s) %s. Add it in 'Who Speaks in the Interviews'."),
        one_hash = .("These lines start with a single # and were read as text: line(s) %s. A person opens with ###."),
        swapped = .("The turns read as the interviewer have more words than those of the participants. Check in 'Labels found' that the two sides are not exchanged."),
        no_row = .("These codes of the interviews are in no row of Participant ID, so their values cannot be saved: %s."),
        no_interview = .("These participants of the data have no interview in the box: %s."),
        save_id = .("To save values from the interviews, move the column with the codes of the people (P01, P02...) to Participant ID."),
        need_moment = .("A document is an interview only if the data say which one each row is: move that column to Interview or Moment, with the participant in Participant ID. Until then the rows are joined as if the unit were the person."),
        dependent = .("%1$d interviews come from %2$d people. Interviews of one person are not independent: do not compare them as if they were different people."),
        and_more = .("%1$s and %2$d more"),
        row = .("Row %s"),
        choose = .("Choose a column with the texts to begin."),
        choose_box = .("Paste your interviews in the box to begin, or press 'Insert example interviews' to see how they are written. If your texts are answers in a column, change 'Where the texts are'."),
        repro = .("NarrativeLab %1$s, quanteda %2$s, %3$s; run on %4$s."),
        repro_box = .("The code below makes the same calculations. It holds none of the interviews: save the content of the box as interviews.txt to run it."),
        repro_code = .("The code below makes the same calculations. It names your columns but holds none of the texts.")
    ),

    textdesc = list(
        rate_in = .("Per 1000 words in"),
        few_terms = .("Only %1$d are used at least %2$d times."),
        axis_rate = .("Times per 1000 words"),
        axis_rank = .("Rank of the word (logarithmic)"),
        axis_count = .("Times used (logarithmic)"),
        axis_moment = .("Interview or moment"),
        zipf_law = .("Dashed line: Zipf's law"),
        thick_line = .("Thick line: median. Thin lines: one per person."),
        m_words = .("Number of words"),
        m_types = .("Distinct words"),
        m_ttr = .("Distinct words / words (TTR)"),
        m_mattr = .("Vocabulary (MATTR)"),
        m_mtld = .("Vocabulary (MTLD)"),
        m_entropy = .("Entropy (bits)"),
        m_sentence_length = .("Words per sentence"),
        m_readability = .("Readability"),
        short_mattr = .("%1$d document(s) have fewer than %2$d words and have no MATTR."),
        short_mtld = .("%d document(s) have fewer than 100 words and have no MTLD, which was not tested on shorter texts."),
        formula_es = .("Readability: Szigriszt-Pazos' formula, read with the INFLESZ scale."),
        formula_en = .("Readability: Flesch's reading ease. The syllables are estimated from the spelling."),
        group_needs_id = .("To separate the interviews by group, move the column with the codes of the people (P01, P02...) to Participant ID."),
        group_mixed = .("%d document(s) join rows of more than one group and are counted in the first one."),
        group_none = .("%d document(s) have no group: they count in the whole corpus and in no group."),
        no_docs_plot = .("There is no plot of the documents: none has a value of %s. The texts may be too short for this measure."),
        no_change_plot = .("There is no plot of the change: it needs values of at least two interviews. Choose 'An interview' in 'A document is', and say in the box or in Interview or Moment which one each text is."),
        words_unmarked = .("no mark"),
        save_words = .("Words"),
        save_mattr = .("MATTR"),
        save_mtld = .("MTLD"),
        save_entropy = .("Entropy"),
        save_readability = .("Readability"),
        save_of = .("%1$s: %2$s"),
        key_size = .("The corpus has %1$d document(s) and %2$d words, %3$d of them distinct."),
        key_empty = .("%d document(s) have no text and are left out."),
        key_short = .("%d document(s) have fewer than 10 words: any rate computed from them is unstable."),
        key_terms = .("Most used: %s."),
        key_reading = .("The readability of the middle document is %1$.0f: %2$s."),
        level_es_1 = .("very hard, on the INFLESZ scale"),
        level_es_2 = .("somewhat hard, on the INFLESZ scale"),
        level_es_3 = .("normal, on the INFLESZ scale"),
        level_es_4 = .("fairly easy, on the INFLESZ scale"),
        level_es_5 = .("very easy, on the INFLESZ scale"),
        level_en_1 = .("very difficult, on Flesch's scale"),
        level_en_2 = .("difficult, on Flesch's scale"),
        level_en_3 = .("fairly difficult, on Flesch's scale"),
        level_en_4 = .("standard, on Flesch's scale"),
        level_en_5 = .("fairly easy, on Flesch's scale"),
        level_en_6 = .("easy, on Flesch's scale"),
        level_en_7 = .("very easy, on Flesch's scale")
    ),

    context = list(
        choose_word = .("Write the words you want to follow in 'Words to look for', separated by commas. With an asterisk, work* also finds works and working."),
        not_found = .("not found"),
        key_not_found = .("None of the words you looked for is in the texts. Check the accents, or use an asterisk: work*."),
        key_found = .("The words you looked for appear %1$d times, in %2$d of the %3$d documents."),
        key_near = .("Near them: %s."),
        key_together = .("Words that go together most clearly: %s."),
        key_network = .("The network joins %1$d words in %2$d communities."),
        key_bridge = .("The word that most often links the others is '%s'."),
        some_passages = .("%1$d of the %2$d, taken at equal steps along the corpus."),
        no_near = .("No word appears within %1$d words of them at least %2$d times."),
        near_note = .("Within %d words. Expected: the times that would fall there if the word were spread evenly along the corpus. Strength: how many times that value is doubled."),
        no_colloc = .("No group of words is said at least %d times."),
        z_note = .("The value of z orders the table and is not a test: the words of one person are not independent."),
        no_network = .("There is no network: no pair of the most used words is within %1$d words at least %2$d times."),
        alone = .("%1$d of the most used words are left out because they are not within %2$d words of another at least %3$d times."),
        axis_position = .("Position in the document (from its start to its end)")
    ),

    # -------------------------------------------------------------------------
    # Compare Groups
    # ES: Comparar grupos
    # -------------------------------------------------------------------------
    compare = list(
        choose_group = .("Move the column that separates the people (for example, treatment and control) to Group. To compare the interviews of the same people, choose it in Compare."),
        choose_id = .("Move the column with the codes of the people (P01, P02...) to Participant ID, so that each interview finds its group in the data."),
        choose_moment = .("To compare the interviews of the same people, move their codes to Participant ID and the column that says which interview each row is to Interview or Moment."),
        empty = .("%d document(s) have no text and are left out."),
        need_two_groups = .("There is nothing to compare: at least two groups with two people each, with text, are needed. Check the column in Group and the codes in Participant ID."),
        need_two_moments = .("There is nothing to compare: at least two people with the same two interviews are needed. Write which one each interview is, as in ### P01 | before and ### P01 | after."),
        no_group = .("%d person(s) have no group and are left out."),
        no_moment = .("%d interview(s) do not say which moment they are and are left out."),
        one_moment = .("%d person(s) have one moment only and are left out: they say nothing about change."),
        mixed = .("%d person(s) have rows of more than one group and are counted in the first one."),
        small_group = .("Left out, because only one person has them: %s."),
        few_people = .("With so few people the lowest possible p is %.3f, whatever the difference: no word can be significant. Read the table as a description."),
        in_it = .("In the group"),
        in_rest = .("In the rest"),
        interval = .("%s%% interval"),
        sign_two = .("Log-ratio: positive, more in %1$s; negative, more in %2$s. 1 is twice as much, 2 is four times."),
        sign_rest = .("Log-ratio: positive, more in the group than in the rest; negative, less. 1 is twice as much, 2 is four times."),
        test_groups = .("p: whole people shuffled between the groups %d times."),
        test_groups_exact = .("p: exact, with the %d ways of sharing the people between the groups."),
        test_moments = .("p: the interviews of each person shuffled %d times."),
        test_moments_exact = .("p: exact, with the %d ways of ordering the interviews of each person."),
        tested = .("%d words were compared, and the correction counts all of them."),
        no_interval = .("Without an interval: one side never says the word, and half a use stands for the zero."),
        no_words = .("No word is used at least %1$d times by at least %2$d people."),
        key_size = .("%1$d people are compared, in %2$d groups or moments: %3$s."),
        key_none = .("None of the %d words compared differs after the correction. It does not show that the groups talk alike: with few people only large differences are seen."),
        key_differ = .("%1$d of the %2$d words compared differ after the correction."),
        key_more = .("More in %1$s: %2$s."),
        key_similar = .("The similarity between the two is %1$.2f. With the same people shuffled it would be about %2$.2f."),
        differs = .("Differs after the correction"),
        not_differs = .("Does not"),
        axis_two = .("Log-ratio (more in %2$s \u2190 0 \u2192 more in %1$s)"),
        axis_rest = .("Log-ratio (less than the rest \u2190 0 \u2192 more)"),
        axis_rate = .("Uses per 1000 words, both sides together (logarithmic)"),
        similarity = .("Similarity"),
        similarity_note = .("With the people shuffled: the median of what the same people would give if the groups did not matter. p: how often it is as low as the one observed.")
    ),

    # -------------------------------------------------------------------------
    # Lexical Worlds
    # ES: Mundos léxicos
    # -------------------------------------------------------------------------
    worlds = list(
        none = .("The texts cannot be divided: there are %1$d segments and %2$d words used in enough of them. Reinert's method needs long texts. Paste more interviews or, in 'How the Classes Are Formed', shorten the segments or lower the segments asked for."),
        none_double = .("The two classifications have no classes in common, in %1$d segments with %2$d words used in enough of them. Choose the simple classification, or lower the segments asked for to divide a class."),
        fewer = .("The texts give %1$d classes and not %2$d: no other class has enough segments to be divided."),
        unbalanced = .("Almost everything is in one class: class %1$d has %2$.0f%% of the segments, so the texts were not separated into ways of speaking."),
        cause_short = .("The likely cause is that the texts are short: the middle one gives %1$.0f segment(s), and the middle segment has %2$.0f words that count. Reinert's method needs words that come up again in long texts; for short answers, the frequencies and Compare Groups say more."),
        cause_person = .("The likely cause is one person who speaks in their own way: at least half of the small classes (%s) is of one person. Look at that text before going on."),
        cause_other = .("Few segments have a vocabulary of their own. Look at the words of the small classes (%s): they may come from a repeated phrase or from a part that is not an interview."),
        left_out = .("%1$d of the %2$d segments have no class: they have no words that count, or the two classifications do not agree."),
        class = .("Class %d"),
        class_percent = .("Class %1$d (%2$.0f%%)"),
        main_class = .("Main class"),
        main_long = .("Class with most segments of the text; empty if two are tied"),
        share_long = .("Percentage of the segments of the text that are of the class"),
        percent_of_text = .("% of the segments of the text"),
        mean_percent = .("Mean % of each one"),
        mean_note = .("Each person counts the same, whatever they speak. Corrected p: Holm, for all the classes."),
        chi2_note = .("χ² orders the words and is not a test: the classes were made with these same words."),
        some_people = .("The first %1$d of %2$d texts. The values of all of them can be saved in the data set."),
        all_texts = .("All"),
        no_comparison = .("The classes are not compared: at least two groups with two people each are needed or, for the interviews, two people with the same two."),
        key_size = .("%1$d texts, cut into %2$d segments, fall into %3$d classes."),
        key_class = .("Class %1$d (%2$.0f%%): %3$s.")
    ),

    # -------------------------------------------------------------------------
    # Interpretation of the data (R/interpret.R). Every sentence carries a value of the data, or
    # is only written when the data call for it.
    # ES: Interpretación de los datos (R/interpret.R). Cada frase lleva un valor de los datos, o solo
    # se escribe cuando los datos la piden.
    # -------------------------------------------------------------------------
    read = list(
        report = .("For your report:"),
        and = .("%1$s and %2$s"),
        quoted = .("'%s'"),
        word_of = .("'%1$s' in %2$s"),
        and_more = .("%1$s and %2$d more"),
        with_percent = .("%1$s (%2$.0f%%)"),
        lowest_p = .("< .001"),

        # The corpus
        one_document = .("There is one document, of %d words: what follows describes that text and nothing more."),
        one_person = .("The %1$d documents come from one person: the results describe how that person talks, not a group."),
        leaning = .("%1$s says %2$s%% of all the words; if everyone spoke the same it would be %3$s%%. What is frequent in the whole corpus leans towards that person, so read it next to People and Largest part."),
        balanced = .("Nobody dominates the corpus: %1$s, who speaks most, says %2$s%% of the words, and if everyone spoke the same it would be %3$s%%."),
        uneven = .("The documents are of very different length: from %1$d words (%2$s) to %3$d (%4$s). One use of a word is %5$.1f per 1000 in the shortest and %6$.1f in the longest, so compare rates and not times, and do not trust an extreme rate in the short ones."),
        even = .("The documents are of similar length, from %1$d to %2$d words: here the times and the rates tell almost the same story."),
        remains = .("Without the stop words, %1$d words remain (%2$.0f%% of what was said), %3$d of them distinct. %4$d are said only once: any pattern has to come from the other %5$d."),
        asked_more = .("The interviewer says more words than the participant in %1$d of the %2$d interviews (%3$s): there is little text of these people to describe."),

        # The frequent words
        first_term = .("'%1$s' is the most used: %2$d times, %3$.1f per 1000 words, by %4$d of the %5$d people."),
        shared = .("Of the first %1$d of the table, %2$d are used by at least half of the people: %3$s. This is what they have in common."),
        not_shared = .("None of the first %1$d of the table is used by half of the people: the list gathers what each one tells, and is not a common vocabulary."),
        one_voice = .("They are high in the table because of one person, who says at least half of their uses: %s. Read them as theirs and not as the group's."),
        group_gap = .("The one that differs most between the groups is '%1$s': %2$.1f per 1000 words in %3$s and %4$.1f in %5$s. Compare Groups tells whether a difference like this one can be chance."),
        look_at = .("Next step: look at '%s' in Words in Context before giving it a meaning. It is the most used of those that do not depend on one person."),

        # Vocabulary and readability
        distinct = .("In the middle document, of every %1$d words in a row about %2$.0f are distinct (MATTR %3$.2f)."),
        value_range = .("%1$s goes from %2$s in %3$s to %4$s in %5$s."),
        no_window = .("%1$d of the %2$d documents are shorter than the window of %3$d words and have no MATTR."),
        smaller_window = .("With a window of %1$d words, %2$d of the %3$d documents would have a value."),
        ttr_length = .("Do not use TTR to compare these documents: it falls as they get longer (rank correlation of %.2f), so it speaks of their length. MATTR does not have that problem."),
        middle_reading = .("The middle document has a readability of %1$.0f: %2$s."),
        long_sentences = .("The sentences have %.0f words in the middle document, too many for speech. The transcripts may have few full stops, and then the readability is lower than it should be."),
        by_group = .("%1$s, median of each group: %2$s."),
        group_value = .("%1$s %2$s (%3$d documents)"),
        test_two = .("This difference is described, not tested, and the smaller group has %d documents. To test it, save the measure as a column and compare the two groups with a t test."),
        test_more = .("These differences are described, not tested, and the smallest group has %1$d documents. To test them, save the measure as a column and compare the %2$d groups with an ANOVA."),
        test_moments = .("To test the change in these %d people, save the measure as columns and use a repeated measures ANOVA: the interviews of one person are not independent."),
        change = .("%1$s, from '%2$s' to '%3$s': it goes up in %4$d of the %5$d people with both and down in %6$d."),
        report_corpus = .("The corpus has %1$d documents of %2$d people and %3$d words (median of %4$.0f per document, from %5$d to %6$d)."),
        report_mattr = .("The lexical diversity (MATTR, window of %1$d words) has a median of %2$.2f in the %3$d documents long enough."),
        report_reading_es = .("The readability (Szigriszt-Pazos) has a median of %1$.0f, %2$s."),
        report_reading_en = .("The readability (Flesch) has a median of %1$.0f, %2$s."),

        # The words looked for
        use = .("'%1$s' appears %2$d times and is used by %3$d of the %4$d people."),
        use_one = .("%1$s says %2$d of them (%3$.0f%%): read it as a word of that person."),
        at_start = .("%1$d of the %2$d uses are in the first third of the documents: it may answer the first questions rather than come up on its own."),
        at_middle = .("%1$d of the %2$d uses are in the middle third of the documents: look at which question comes before."),
        at_end = .("%1$d of the %2$d uses are in the last third of the documents: people reach it late, or it answers the last questions."),
        spread_out = .("Its uses are spread along the documents: %1$d in the first third, %2$d in the second and %3$d in the last."),
        some_missing = .("Not in the texts: %s. Check the accents, or use an asterisk."),
        tied = .("The word most tied to them is '%1$s': it is near %2$d times, when %3$s would be expected, and %4$d people say it there."),
        few_uses = .("With only %d uses, one more or one less would change that a lot: take it as a clue."),
        near_one = .("Only one person says these near them: %s. The association is of that person."),
        near_shared = .("Said near them by two people or more: %s. These are the ones that can speak of the group."),
        none_shared = .("No word is said near them by two people or more: nothing here speaks of the group yet."),

        # The words that go together
        first_pair = .("The clearest is '%1$s', said %2$d times by %3$d of the %4$d people."),
        pairs_one = .("Only one person says: %s. They are a way of speaking of that person."),
        one_community = .("The %1$d words form a single community: with a distance of %2$d words, everything is said near everything. A shorter distance may separate the subjects."),
        communities = .("The %1$d words of the network fall into %2$d communities. By their most used words:"),
        community = .("Community %1$d (%2$d words): %3$s."),
        bridge = .("'%1$s' joins words of %2$d communities: the texts pass through it from one subject to another. Read its passages to see how."),
        inside = .("'%1$s' links more words than any other, but all of community %2$d: it is the centre of a subject and not a passage between subjects."),
        pieces = .("The network has %1$d separate pieces: between them no two words are said close together %2$d times."),

        # The words that differ
        more_in = .("'%1$s' is said %2$.1f times more in %3$s than in %4$s: %5$.1f against %6$.1f per 1000 words, by %7$d of %8$d people against %9$d of %10$d."),
        between = .("The data are compatible with a difference from %1$.1f to %2$.1f times."),
        includes_none = .("The interval goes from %1$.1f times less to %2$.1f times more, so not even the direction is sure."),
        only_in = .("'%1$s' is only said in %2$s, not in %3$s: %4$.1f per 1000 words, by %5$d of %6$d people."),
        zeros = .("How many times more cannot be said of these words, because one side never uses them: %s."),
        the_rest = .("the rest"),
        by_person = .("Person by person, it goes up in %1$d, goes down in %2$d and stays the same in %3$d."),
        closest = .("The one that comes closest to a difference, with a corrected p of %s:"),
        closest_none = .("The one that comes closest to a difference, with a p of %s:"),
        uncorrected = .("Before the correction, %1$d of the %2$d comparisons have p \u2264 .05, and about %3$.0f would have it by chance alone."),
        precision = .("With these people, half of the words have an interval that reaches at least %.1f times above or below the estimate. A difference smaller than that can easily go unseen here."),
        minority = .("They differ, but fewer than half of the people of the side that says them more use them: %s. It is a difference of some people and not of the whole group."),
        minority_all = .("None of the words that differ is used by half of the people of its side. The one that reaches most is '%1$s', with %2$d of %3$d: each word marks a part of the group and not the whole."),
        one_side = .("All the words that differ are said more in %1$s: %2$s has none of its own among the ones compared."),
        only_g2 = .("G², with the same strictness, would also mark %1$d words that the test by people does not support. For example, '%2$s': %3$d uses by %4$d people."),
        look_differ = .("Next step: look at '%1$s' in Words in Context, in %2$s and in %3$s, to see what is said with it."),

        # The groups as a whole
        less_alike = .("%1$s and %2$s talk less alike than chance gives: their similarity is %3$.2f and, with the people shuffled, it would be about %4$.2f (p %5$s)."),
        as_alike = .("%1$s and %2$s are about as alike as chance gives: their similarity is %3$.2f and, with the people shuffled, it would be about %4$.2f (p %5$s)."),
        spread_difference = .("No single word differs after the correction, but the whole does: the difference is spread over many words, each with too little to stand out."),
        few_words = .("The groups talk alike as a whole, and the difference is in a few words: %s."),
        both_levels = .("The words that differ are part of a wider difference in how they talk, not an exception."),
        no_level = .("Neither the words one by one nor the whole show a difference with these people."),
        pairs_differ = .("%1$d of the %2$d pairs are less alike than chance gives: %3$s."),
        pairs_none = .("None of the %d pairs is less alike than chance gives."),
        pair_extremes = .("The least alike are %1$s and %2$s (%3$.2f), and the most alike, %4$s and %5$s (%6$.2f)."),
        a_pair = .("%1$s with %2$s"),

        # For the report
        size_of = .("%1$s (n = %2$d)"),
        report_groups = .("The rates of %1$d words were compared between %2$s, with a permutation test that shuffles people."),
        report_moments = .("The rates of %1$d words were compared between %2$s in %3$d people, with a permutation test that shuffles the interviews of each person."),
        report_bh = .("The p values were corrected with Benjamini-Hochberg."),
        report_max = .("The p values were corrected with Westfall-Young."),
        report_none = .("The p values were not corrected."),
        report_differ = .("%1$d differed: %2$s."),
        report_differ_groups = .("%1$d words differed in at least one group: %2$s."),
        report_no_differ = .("None differed (lowest p: %s)."),
        report_word = .("%1$s (log-ratio = %2$.2f, %3$s%% CI [%4$.2f, %5$.2f], p %6$s)"),
        report_word_zero = .("%1$s (log-ratio = %2$.2f, p %3$s)"),

        # The classes of Reinert's method
        side_one = .("class %1$d (%2$s)"),
        side_many = .("classes %1$s (%2$s)"),
        first_division = .("The first division, which is the deepest one, separates %1$s from %2$s."),
        class_is = .("Class %1$d (%2$.0f%% of the segments) is told by these words: %3$s."),
        class_word = .("'%1$s' is in %2$.0f%% of its segments and in %3$.0f%% of the others."),
        class_people = .("%1$d of the %2$d people speak in it."),
        class_one_person = .("%1$s says %2$.0f%% of it: it may be this person's way of speaking and not a subject they share."),
        class_no_words = .("Class %1$d (%2$.0f%% of the segments) has no words of its own: it gathers what does not resemble the rest, so do not give it a meaning."),
        last_division = .("Classes %1$d and %2$d come from the last division and still share %3$d of their first 15 words (%4$s). With one class fewer they would be together: try it, and keep the number that you can tell apart by reading."),
        few_left = .("%1$d of the %2$d segments (%3$.0f%%) have no class: the two classifications agree on almost everything."),
        some_left = .("%1$d of the %2$d segments (%3$.0f%%) have no class. The classes describe the rest of what was said, not all of it."),
        many_left = .("%1$d of the %2$d segments (%3$.0f%%) have no class, more than half: these classes speak of the smaller part of what was said."),
        steady = .("The classes are steady: joining the segments up to %2$d words instead of %1$d, %3$.0f%% of them stay in the same class."),
        half_steady = .("The classes depend partly on the length of the segments: joining them up to %2$d words instead of %1$d, %3$.0f%% stay in the same class. The double classification keeps only what does not depend on it."),
        fragile = .("The classes depend a lot on the length of the segments: joining them up to %2$d words instead of %1$d, only %3$.0f%% stay in the same class. Do not build on them yet: try fewer classes or the double classification."),
        look_class = .("Next step: before naming class %1$d, the largest one, look at '%2$s' in Words in Context. Of its words, it is the one that most people say in it (%3$d)."),

        # Who speaks in each class
        most_in_one = .("%1$s is the most concentrated: %3$.0f%% of what is said there is of class %2$d (%4$s)."),
        most_mixed = .("%1$s is the most mixed: its largest class, %3$d, has only %2$.0f%%."),
        class_in_all = .("In each of the %2$d texts with 5 segments or more there is something of these classes: %1$s. They are common ground, and what differs is how much room they take."),
        short_texts = .("%1$d of the %2$d texts have fewer than 5 segments: one segment changes their percentages by 20 points or more. Read the groups and not each text."),
        class_differs = .("Class %1$d (%2$s) takes more room in %3$s than in %5$s: on average, %4$.0f%% of what each one says against %6$.0f%% (corrected p %7$s)."),
        class_closest = .("No class takes clearly more room in one side. The one that comes closest is class %1$d (%2$s): %4$.0f%% in %3$s against %6$.0f%% in %5$s (corrected p %7$s)."),
        few_to_tell = .("There are only %d in the smallest side: just a very large difference would be seen."),

        # For the report
        report_worlds = .("%1$d texts of %2$d people were cut into %3$d segments of about %4$d words."),
        report_simple = .("They were classified with Reinert's method (rainette %1$s, simple classification, segments joined up to %2$d kept words)."),
        report_double = .("They were classified with Reinert's method (rainette %1$s, double classification, segments joined up to %2$d and %3$d kept words)."),
        worlds_class = .("class %1$d (%2$.0f%%: %3$s)"),
        report_classes = .("%1$d classes were obtained: %2$s."),
        report_left = .("%1$d segments (%2$.0f%%) had no class."),
        report_class_groups = .("The part of each class was compared between %s with a permutation test that shuffles people, corrected with Holm."),
        report_class_moments = .("The part of each class was compared between %s with a permutation test that shuffles the interviews of each person, corrected with Holm."),
        report_class_differ = .("These differed: %s."),
        report_class_p = .("class %1$d (p %2$s)")
    ),

    libcheck = list(
        intro = .("Checks that the libraries of the module work on this computer. Each one makes a small calculation with a known answer, on invented texts; your data are not used."),
        use_quanteda = .("Splitting texts into words"),
        use_quanteda_textstats = .("Lexical diversity and words that tell groups apart"),
        use_rainette = .("Reinert's lexical worlds"),
        use_stm = .("Topics and variables"),
        use_seededlda = .("Constructs guided by seed words"),
        use_igraph = .("Networks of words"),
        use_ggplot2 = .("Plots"),
        works = .("Works"),
        fails = .("Does not work"),
        unexpected = .("The library runs, but its result is not the expected one."),
        reason = .("The library stopped with this message: %s"),
        all_work = .("The %d libraries load and give the expected result."),
        some_fail = .("%1$d of the %2$d libraries do not work on this computer: %3$s."),
        report_it = .("Send this report, with the notes of the table, to the authors of the module."),
        versions = .("NarrativeLab %1$s, jmvcore %2$s, %3$s, %4$s.")
    )
)

# -----------------------------------------------------------------------------
# .nl_text()
# The text (section, key) of the current run; the table is built on first use. An
# unknown key shows a visible mark, so that it is caught in review.
# ES: El texto (sección, clave) de la ejecución actual; la tabla se arma en el primer
# uso. Una clave desconocida muestra una marca visible, para detectarla en revisión.
# -----------------------------------------------------------------------------
.nl_text <- function(lang, section, key) {
    if (is.null(lang$texts))
        lang$texts <- .nl_text_table(lang$tr)
    value <- lang$texts[[section]][[key]]
    if (is.null(value)) paste0("[missing text: ", section, ".", key, "]") else value
}
