# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# What the Method Guide knows about the analyses and about the texts in front of it. The limits of words and segments come from
# validation/sample_size.R: texts made with four clearly different topics, so they are a floor and not a promise.
# ES: Lo que la Guía de métodos sabe de los análisis y de los textos que tiene delante. Los límites de palabras y segmentos salen de
# validation/sample_size.R: textos fabricados con cuatro temas muy distintos, así que son un mínimo y no una promesa.
# -----------------------------------------------------------------------------
.nl_guide_analyses <- c("describe", "context", "compare", "worlds", "topics", "constructs", "categories", "followup")

# Input: docs - .nl_documents() or the box; content - words of each document without stop words.
# Output: the counts that the verdicts need.
# ES: Las cuentas que necesitan los veredictos.
.nl_guide_facts <- function(docs, words, content) {
    people <- .nl_people(docs)
    list(documents = length(docs$text), people = length(unique(people)), moments = as.integer(max(table(people))), words = as.integer(sum(words)),
         content = as.integer(sum(content)), middle = as.integer(round(stats::median(words))),
         segments = as.integer(sum(pmax(1, floor(words / 40)))))
}

# For each analysis, the key of its verdict in texts.R. follow - "groups" or "person".
# ES: Para cada análisis, la clave de su veredicto en texts.R.
.nl_guide_verdicts <- function(facts, follow = "groups") {
    limit <- function(x, none, some, key) if (x < none) paste0(key, "_no") else if (x < some) paste0(key, "_some") else "fits"
    out <- c(describe = "fits",
             context = if (facts$words < 500) "few_words" else "fits",
             compare = if (facts$people < 6) "few_people" else if (facts$people < 20) "small_groups" else "fits",
             worlds = if (facts$segments < 100) "few_segments" else "fits",
             # About 500 words that count for each topic or construct, as their own warnings ask (validation/sample_size.R).
             # ES: Unas 500 palabras con contenido por tema o constructo, como piden sus avisos.
             topics = limit(facts$content, 1000, 2000, "topics"),
             constructs = limit(facts$content, 1000, 2000, "constructs"),
             categories = if (facts$middle < 50) "short_texts" else "fits",
             followup = if (facts$moments < 6) "no_sessions" else if (facts$moments < 10) "few_sessions" else "fits")
    if (follow == "person")
        out[c("compare", "worlds", "topics")] <- "fits_person"
    out
}
