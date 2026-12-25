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
        intro = .("Prepares the texts and describes the size of the corpus. Development version: the analyses of the texts are not available yet."),
        choose = .("Choose a column with the texts to begin."),
        guide = .("Guide: %s"),
        guide_title = .("How to read the corpus tables"),
        guide_docs = .("Documents is the number of texts analysed; Without text counts the empty ones, which are left out of every calculation."),
        guide_words = .("Words counts every word, repeated or not; Distinct words counts each one once. Distinct words grows with the length of the texts, so it does not compare the vocabulary of texts of different length."),
        guide_kept = .("Words kept is what remains without the stop words. No value is right or wrong: it depends on the language and on the kind of text."),
        guide_length = .("Words per document shows whether the documents are of similar length. When they are not, raw frequencies favour the long ones: compare rates instead."),
        key_size = .("The corpus has %1$d document(s) and %2$d words, %3$d of them distinct."),
        key_empty = .("%d document(s) have no text and are left out."),
        key_short = .("%d document(s) have fewer than 10 words: any rate computed from them is unstable."),
        repro = .("NarrativeLab %1$s, quanteda %2$s, %3$s; run on %4$s."),
        repro_code = .("The code below makes the same calculations. It names your columns but holds none of the texts.")
    ),

    libcheck = list(
        intro = .("Checks that the libraries of the module work on this computer. Each one makes a small calculation with a known answer, on invented texts; your data are not used."),
        use_quanteda = .("Splitting texts into words"),
        use_stopwords = .("Lists of stop words"),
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
