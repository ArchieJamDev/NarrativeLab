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
# Report text.
# ES: Texto del informe.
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
        repro_code = .("The code below makes the same calculations. It names your columns but holds none of the texts."),
        h_box_person = .("Document: one per person."),
        box_person = .("All the interviews of a person are joined into one document. It is the unit to compare people or to relate the texts with their other variables."),
        h_interview = .("Document: one per interview."),
        interview = .("Each interview is a document, also when a person has several. It is the unit to see change between moments. Interviews of one person resemble each other, so tests that take the documents as independent do not apply."),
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
        stop = .("They are the Snowball list of the language, with your changes. The list holds pronouns and negations (I, me, not), which may be what a study of narratives looks at: write them in 'Never leave out' to keep them. The number of words, the distinct words and the length of the documents always count every word."),
        h_nostop = .("Stop words: all kept."),
        nostop = .("Articles, prepositions and pronouns stay in the corpus. They are usually the most frequent words, and they say more about the style than about the topic."),
        h_numbers = .("Numbers: left out."),
        numbers = .("Tokens made only of digits (ages, dates, amounts) do not count as words."),
        h_nonumbers = .("Numbers: kept."),
        nonumbers = .("Tokens made only of digits (ages, dates, amounts) count as words.")
    ),

    textdesc = list(
        intro = .("Describes the texts: their size, the words they use most, how varied their vocabulary is and how easy they are to read. It describes and does not test: a difference seen here may be chance."),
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
        guide = .("Guide: %s"),
        guide_title = .("How to read the corpus tables"),
        guide_box = .("Interviews recognised shows what was read in the box. Check that no one is missing and that the turns match your transcript; Labels found shows who was taken as interviewer and as participant."),
        guide_docs = .("Documents is the number of texts analysed; Without text counts the empty ones, which are left out of every calculation."),
        guide_words = .("Words counts every word, repeated or not; Distinct words counts each one once. Distinct words grows with the length of the texts, so it does not compare the vocabulary of texts of different length."),
        guide_kept = .("Words kept is what remains without the stop words. No value is right or wrong: it depends on the language and on the kind of text."),
        guide_length = .("Words per document shows whether the documents are of similar length. When they are not, raw frequencies favour the long ones: compare rates instead."),
        guide_terms_title = .("How to read the frequencies"),
        guide_rate = .("Per 1000 words divides the times by all the words said, stop words included. It is the value to compare texts or groups that did not speak the same amount."),
        guide_people = .("People is how many use the word, and Largest part, how much of its use comes from the person who says it most. A word with one person, or with a large part, describes that person and not the group."),
        guide_mistake = .("A common mistake: a frequent word is not an important one. Look at how it is used, in Words in Context, before giving it a meaning."),
        guide_zipf = .("Rank and frequency: in almost any text the points fall near a straight line, few words used often and many used once. It is a property of language, not a finding about your participants."),
        guide_measures_title = .("How to read vocabulary and readability"),
        guide_ttr = .("Distinct words / words (TTR) falls as a text grows, because words come back. Do not compare it between texts of different length."),
        guide_mattr = .("MATTR is the mean of that ratio in windows of the same number of words, so it does compare texts of different length. From 0 to 1: higher, fewer repetitions."),
        guide_mtld = .("MTLD is how many words in a row, on average, a person says before repeating enough for the ratio to fall below 0.72. Higher, more varied."),
        guide_entropy = .("Entropy is higher when the use is spread over many words, and lower when a few take most of it. It also grows with the length of the text."),
        guide_reading_es = .("Readability goes up when the text is easier. INFLESZ scale: below 40, very hard; 40 to 55, somewhat hard; 55 to 65, normal; 65 to 80, fairly easy; above 80, very easy."),
        guide_reading_en = .("Readability goes up when the text is easier: 60 to 70 is standard English, below 30 very hard and above 90 very easy."),
        guide_transcript = .("In a transcript, the full stops were written by whoever transcribed. Readability and Words per sentence depend on them, so compare only texts transcribed in the same way. A varied vocabulary or an easy text is not better: it is a description."),
        key_size = .("The corpus has %1$d document(s) and %2$d words, %3$d of them distinct."),
        key_empty = .("%d document(s) have no text and are left out."),
        key_short = .("%d document(s) have fewer than 10 words: any rate computed from them is unstable."),
        key_terms = .("Most used: %s."),
        key_one_voice = .("%1$d of the %2$d in the table are used by one person only: %3$s."),
        key_reading = .("The readability of the middle document is %1$.0f: %2$s."),
        key_pauses = .("The sentences have %.0f words in the middle document. The transcripts may have few full stops, and then the readability is not reliable."),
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
        level_en_7 = .("very easy, on Flesch's scale"),
        h_groups = .("Groups of words: formed on everything that was said."),
        groups = .("The ones that start or end with a stop word are left out, so 'bank of England' stays and 'of the' does not. No group joins two sentences or two turns."),
        h_group = .("Group: %s."),
        group = .("The rates of each group are divided by the words of that group. Differences are described, not tested: a few talkative people can create them."),
        h_window = .("Windows of %d words for MATTR."),
        window = .("Texts with fewer words have no value, instead of shortening the window for all of them. Use the same number to compare with another study.")
    ),

    context = list(
        intro = .("Shows how a word is used and which words go with it, and which words go together in the whole corpus."),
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
        axis_position = .("Position in the document (from its start to its end)"),
        guide = .("Guide: %s"),
        guide_search_title = .("How to read the words you looked for"),
        guide_targets = .("Found as shows the forms that each entry found. With an asterisk, check that none is another word: cas* finds casa, but also castigo."),
        guide_place = .("Where they appear: each line is a document from its start to its end, and each mark, one use. Marks close together show a moment in which the person speaks about it."),
        guide_strength = .("Strength compares the times a word is near with the times expected by chance: 1 is double, 2 is four times, 0 is what chance gives. With two or three uses it is very unstable."),
        guide_near_people = .("People is how many say the word there. With one person, the association belongs to that person."),
        guide_passages = .("The passages show what the participants said. Before sharing the report, check that nobody can be recognised."),
        guide_together_title = .("How to read the words that go together"),
        guide_colloc = .("Words that go together are said one after the other more often than their separate frequencies explain: names, set phrases, ideas that people express in the same way."),
        guide_z = .("Lambda is the strength of the association, and z divides it by its error: a large z needs both strength and enough uses."),
        guide_network = .("In the network, two words are joined when they are said close to each other. Size: how much the word is used. Width: times that the two are close. Colour: community. The distance on the paper measures nothing."),
        guide_central = .("Words joined to it is with how many a word appears. Bridge is how often it lies on the shortest path between others: a word can be little used and still link two subjects."),
        guide_mistake = .("A common mistake: a community of words is not a topic that the participants chose. It is a group of words that are said close together, and you give it a meaning after reading the passages."),
        h_window = .("Near: up to %d words at each side."),
        window = .("The distance is the one of the text: stop words and punctuation count as places. A small number shows set phrases; a large one, subjects."),
        h_passages = .("Passages: shown."),
        passages = .("The results, and the file that is saved, hold sentences of the participants. Untick the option before sharing them.")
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
