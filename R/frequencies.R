# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# How often words and groups of words are used, and by whom.
# ES: Con qué frecuencia se usan las palabras y los grupos de palabras, y quién las usa.
#
# A frequency alone hides who speaks: one talkative person can put a word at the top of the
# list. So every count comes with the number of people who use the word and with the share
# of the one who uses it most. This file does not depend on jmvcore.
#
# ES: Una frecuencia sola esconde quién habla: una persona muy habladora puede poner una
# palabra al principio de la lista. Por eso cada recuento va con el número de personas que
# usan la palabra y con la parte de quien más la usa. Este archivo no depende de jmvcore.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# .nl_people()
# Whose each document is. A document without a person is one of its own.
# ES: De quién es cada documento. Un documento sin persona cuenta como una propia.
# -----------------------------------------------------------------------------
.nl_people <- function(docs) {
    person <- tolower(docs$person)
    alone <- is.na(person)
    person[alone] <- paste0("\u0001", which(alone))
    match(person, unique(person))
}

# -----------------------------------------------------------------------------
# .nl_ngrams()
#
# Input: toks - .nl_tokens(padding = TRUE); size - 1, 2 or 3 words; stop_words.
# Output: tokens of that many words in a row. They are formed on everything that was said,
#   and then the ones that start or end with a stop word are left out: "madre de familia"
#   stays, "de la" and "la casa" do not. Removing the stop words first would lose the former
#   or, worse, join words that nobody said together.
# ES: Grupos de tantas palabras seguidas. Se forman con todo lo dicho y luego se quitan los que
# empiezan o acaban en palabra vacía: «madre de familia» queda; «de la» y «la casa», no.
# Quitar antes las palabras vacías perdería la primera o, peor, juntaría palabras que nadie
# dijo juntas.
# -----------------------------------------------------------------------------
.nl_ngrams <- function(toks, size, stop_words = character()) {
    size <- as.integer(size)
    if (size > 1)
        toks <- quanteda::tokens_ngrams(toks, n = size, concatenator = " ")
    types <- quanteda::types(toks)
    out <- sub(" .*$", "", types) %in% stop_words | sub("^.* ", "", types) %in% stop_words
    quanteda::tokens_remove(toks, c("", types[out]), valuetype = "fixed")
}

# -----------------------------------------------------------------------------
# .nl_frequencies()
#
# Input: toks - .nl_ngrams(); words - the words of each document, all of them; people -
#   .nl_people(); group - NULL or a factor with the group of each document; min_count; top.
# Output: one row per word, from the most to the least used (ties in alphabetical order):
#   term, count, rate (per 1000 words said), people, share (the part of the person who uses
#   it most, in %), and one column rate_1, rate_2... per group.
# ES: Una fila por palabra, de la más a la menos usada: veces, tasa por 1000 palabras dichas,
# personas que la usan, parte de quien más la usa y tasa en cada grupo.
# -----------------------------------------------------------------------------
.nl_frequencies <- function(toks, words, people, group = NULL, min_count = 1, top = Inf) {
    counts <- quanteda::dfm(toks, tolower = FALSE)
    total <- quanteda::colSums(counts)
    keep <- which(total >= min_count)
    keep <- utils::head(keep[order(-total[keep], names(total)[keep])], top)
    counts <- counts[, keep]
    total <- unname(total[keep])
    by <- function(index, n) {
        out <- matrix(0, n, length(keep))
        known <- which(!is.na(index))
        sums <- rowsum(as.matrix(counts[known, ]), index[known])
        out[as.integer(rownames(sums)), ] <- sums
        out
    }
    person <- by(people, max(people))
    out <- data.frame(
        term = quanteda::featnames(counts), count = total, rate = 1000 * total / sum(words),
        people = colSums(person > 0), share = 100 * apply(person, 2, function(x) max(x, 0)) / total,
        stringsAsFactors = FALSE)
    if (!is.null(group)) {
        size <- as.numeric(tapply(words, group, sum))
        size[is.na(size)] <- 0
        rates <- by(as.integer(group), nlevels(group)) * 1000 / size
        rates[!is.finite(rates)] <- NA
        for (g in seq_len(nlevels(group)))
            out[[paste0("rate_", g)]] <- rates[g, ]
    }
    out
}

# -----------------------------------------------------------------------------
# .nl_rank_frequency()
# The curve of Zipf: the frequency of the first word, the second... Only the numbers, so the
# plot that is saved holds no word. Ranks with the same frequency are one point, the last.
# ES: La curva de Zipf: la frecuencia de la primera palabra, la segunda... Solo los números: el
# gráfico que se guarda no contiene palabras. Los empates son un solo punto, el último.
# -----------------------------------------------------------------------------
.nl_rank_frequency <- function(toks) {
    n <- sort(unname(quanteda::colSums(quanteda::dfm(toks, tolower = FALSE))), decreasing = TRUE)
    last <- !duplicated(n, fromLast = TRUE)
    data.frame(rank = which(last), count = n[last])
}

# -----------------------------------------------------------------------------
# .nl_doc_groups()
#
# Input: values - the grouping column of the data; rows - for each saved column, the
#   document of each row (R/corpus-input.R); n - the number of documents.
# Output: list(group, mixed): the group of each document (NA without one) and how many
#   documents have rows of more than one group, which take the first.
# ES: El grupo de cada documento y cuántos documentos tienen filas de más de un grupo, que
# toman el primero.
# -----------------------------------------------------------------------------
.nl_doc_groups <- function(values, rows, n) {
    values <- droplevels(as.factor(values))
    doc <- unlist(rows)
    value <- rep(as.integer(values), length(rows))
    known <- !is.na(doc) & !is.na(value)
    pairs <- unique(data.frame(doc = doc[known], value = value[known]))
    group <- factor(pairs$value[match(seq_len(n), pairs$doc)], seq_len(nlevels(values)), levels(values))
    list(group = group, mixed = sum(table(pairs$doc) > 1))
}
