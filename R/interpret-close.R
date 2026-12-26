# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------


# -----------------------------------------------------------------------------
# How each analysis closes: the conclusion and the Method paragraph.
# ES: Cómo cierra cada análisis: la conclusión y el párrafo de método.
#
# The conclusion joins what the blocks above say one by one: what was found as a whole, how far it goes with these
# people, and the sentences for the report. The Method paragraph, as in ItemSemanticLab, is written from what the
# run did: texts and people, what was left out, preparation, measures, tests and versions. Nothing is
# said that the run did not do.
# ES: La conclusión junta lo que los bloques anteriores dicen uno a uno: qué se encontró en conjunto, hasta dónde
# llega con estas personas y las frases para el informe. El párrafo de método, como en ItemSemanticLab, se escribe
# con lo que hizo la ejecución: textos y personas, lo que se dejó fuera, la preparación, las medidas, las pruebas y
# las versiones. No se dice nada que la ejecución no hiciera.
# -----------------------------------------------------------------------------

# Writes the two blocks. report - the sentences of the results, which go inside the conclusion.
# ES: Escribe los dos bloques. Las frases de los resultados van dentro de la conclusión.
.nl_close <- function(results, say, conclusion, report, method) {
    if (length(conclusion) > 0 || length(report) > 0)
        .nl_write(results$conclusion, .nl_guide_md(paragraphs = conclusion, closing = if (length(report) > 0) list(c(say("report"), report))))
    else
        results$conclusion$setVisible(FALSE)
    .nl_set_text(results$method, method)
}

# How few people the smallest side has, as a caution of the conclusion.
# ES: Cuán pocas personas tiene el lado menor, como cautela de la conclusión.
.nl_say_few <- function(say, n, key = "close_few") if (n < 10) say(key, as.integer(n))

# -----------------------------------------------------------------------------
# Conclusions
# ES: Conclusiones
# -----------------------------------------------------------------------------

# Input: values - .nl_measures(); people; terms - .nl_frequencies(); level - the words for a value of
#   readability; vocab, reading - what was asked for.
# ES: Descripción de los textos: de quién es el corpus, qué comparten sus palabras y cómo hablan.
.nl_conclude_corpus <- function(say, lang, values, people, terms, level, vocab, reading) {
    by_person <- rowsum(values$words, people)[, 1]
    k <- length(by_person)
    share <- 100 * max(by_person) / sum(by_person)
    common <- terms$term[terms$people >= k / 2 & terms$share < 50]
    mattr <- stats::median(values$mattr, na.rm = TRUE)
    middle <- stats::median(values$readability, na.rm = TRUE)
    c(.nl_join(
          say("close_corpus", sum(values$words), k),
          if (nrow(terms) > 0 && k > 1)
              if (length(common) > 0) say("close_common", .nl_enumerate(common, lang, 8L)) else say("close_no_common")),
      .nl_join(
          if (vocab && !is.na(mattr)) say("close_mattr", 100 * mattr),
          if (reading && !is.na(middle)) say("close_reading", level(middle), middle)),
      .nl_join(
          if (k > 1 && share * k >= 200) say("close_leaning", share),
          .nl_say_few(say, k),
          if (stats::median(values$words) < 50) say("close_short", stats::median(values$words))))
}

# Input: terms, hits, near, people - as in .nl_read_search(), or NULL when nothing was looked for; found -
#   .nl_collocations(); net - .nl_word_network(), or NULL.
# ES: Palabras en contexto: cuántos usan lo buscado y con qué lo acompañan, y qué asuntos dibuja la red.
.nl_conclude_context <- function(say, lang, terms, hits, near, people, found, net) {
    total <- length(unique(people))
    looked <- NULL
    if (NROW(hits) > 0) {
        users <- length(unique(people[hits$doc]))
        shared <- near$term[near$people > 1]
        each <- vapply(seq_along(terms), function(i) length(unique(people[hits$doc[hits$term == i]])), 0L)
        looked <- .nl_join(
            say(if (length(terms) == 1) "close_use" else "close_use_any", .nl_enumerate(say("quoted", terms), lang, 4L), users, total),
            if (max(each) > min(each)) say("close_use_range", terms[which.max(each)], max(each), terms[which.min(each)], min(each)),
            if (total > 1 && length(terms) == 1) say(if (users >= 0.75 * total) "close_use_most" else if (users >= 0.4 * total) "close_use_part" else "close_use_few"),
            if (length(shared) > 0) say("close_near", .nl_enumerate(shared, lang, 5L)) else say("close_near_none"))
    }
    nodes <- net$nodes
    first <- function(k) {
        mine <- nodes[nodes$community == k, ]
        paste(utils::head(mine$term[order(-mine$count, mine$term)], 3), collapse = ", ")
    }
    subjects <- if (NROW(nodes) > 0 && max(nodes$community) > 1)
        say("close_subjects", max(nodes$community), paste(vapply(seq_len(min(5, max(nodes$community))), first, ""), collapse = "; "))
    pairs <- if (NROW(found) > 0) {
        several <- found[found$people > 1, ]
        if (nrow(several) > 0) say("close_pairs", .nl_enumerate(several$term, lang, 4L)) else if (total > 1) say("close_pairs_none")
    }
    c(looked, .nl_join(pairs, subjects),
      .nl_join(if (NROW(hits) > 0 && nrow(hits) < 10) say("close_few_uses", nrow(hits)), .nl_say_few(say, total)))
}

# The sentences of a report about the words that were looked for.
# ES: Las frases de un informe sobre las palabras buscadas.
.nl_report_context <- function(say, terms, hits, near, people, words) {
    if (NROW(hits) == 0)
        return(NULL)
    used <- sort(unique(hits$term))
    n <- vapply(used, function(i) sum(hits$term == i), 0L)
    users <- vapply(used, function(i) length(unique(people[hits$doc[hits$term == i]])), 0L)
    each <- say("report_use", terms[used], n, 1000 * n / sum(words), users)
    .nl_join(say("report_uses", length(unique(people)), paste(each, collapse = "; ")),
             if (nrow(near) > 0) say("report_near", .nl_and(say, say("report_near_word", utils::head(near$term, 5), as.integer(utils::head(near$together, 5))))))
}

# Input: words - of .nl_compare(); portraits - .nl_portraits(); two; similarity - .nl_similarity() or NULL; within; adjust.
# ES: Comparar grupos: si hablan distinto, en qué, y qué permite afirmar este diseño.
.nl_conclude_compare <- function(say, lang, words, portraits, two, similarity, within, adjust) {
    differ <- unique(words$term[words$adjusted <= 0.05])
    total <- length(unique(words$term))
    apart <- !is.null(similarity) && any(similarity$p <= 0.05)
    own <- Filter(function(x) nrow(x$more) > 0, portraits)
    names <- .nl_and(say, say("quoted", vapply(portraits, `[[`, "", "name")))
    verdict <- if (length(differ) > 0) {
        if (is.null(similarity)) "close_differ_words" else if (apart) "close_differ_both" else "close_differ_few"
    } else if (apart) "close_differ_whole" else "close_differ_none"
    smallest <- min(vapply(portraits, `[[`, 0, "people"))
    c(.nl_join(
          if (length(differ) > 0) say(verdict, names, length(differ), total) else say(verdict, names, total),
          if (length(own) > 0) say("close_marks", paste(vapply(utils::head(own, 6), function(x)
              say("bars_group", say("quoted", x$name), .nl_enumerate(x$more$term, lang, 5L)), ""), collapse = "; "))),
      .nl_join(
          if (length(differ) > 0) say(if (within) "close_moments" else "close_groups", length(differ)),
          if (length(differ) == 0) say("close_not_equal", as.integer(smallest)),
          if (adjust == "none" && length(differ) > 0) say("close_not_corrected", 0.05 * nrow(words)),
          .nl_say_few(say, smallest, "close_few_side")))
}

# Input: found - the classes; texts, people - how many; compared - as in .nl_read_class_people().
# ES: Mundos léxicos: cuántas formas de hablar, de quién son, cuánto se sostienen y dónde ocupan más sitio.
.nl_conclude_worlds <- function(say, lang, found, first, people, compared = NULL) {
    sizes <- found$sizes
    own <- which(nzchar(first))
    shared <- which(sizes$share < 50 & sizes$people > 1)
    alone <- setdiff(own, shared)
    left <- 100 * mean(is.na(found$group))
    test <- compared$test
    differ <- if (!is.null(test)) which(test$adjusted <= 0.05)
    c(.nl_join(
          say("close_worlds", found$k, paste(say("worlds_class", own, sizes$percent[own], first[own]), collapse = "; ")),
          if (people > 1) if (length(alone) == 0) say("close_worlds_shared") else say("close_worlds_alone", .nl_and(say, alone))),
      if (!is.null(test)) .nl_join(
          if (length(differ) > 0) say("close_worlds_differ", .nl_and(say, differ), .nl_and(say, say("quoted", names(compared$levels))))
          else say("close_worlds_same", .nl_and(say, say("quoted", names(compared$levels))))),
      .nl_join(
          if (!is.null(found$agreement)) say(if (found$agreement >= 80) "close_steady" else "close_unsteady", found$agreement),
          if (left >= 20) say("close_left", left),
          .nl_say_few(say, people)))
}

# -----------------------------------------------------------------------------
# .nl_method()
#
# Input: o - the options of the corpus; corpus - .nl_prepare_corpus(), before any document is left out; what -
#   the sentences of the analysis; out - how many documents the comparison left out.
# Output: one paragraph.
# ES: Un párrafo: los textos y las personas, lo que se dejó fuera, la preparación, lo propio del análisis y las
# versiones.
# -----------------------------------------------------------------------------
.nl_method <- function(say, lang, o, corpus, what, out = 0) {
    docs <- corpus$docs
    version <- function(pkg) as.character(utils::packageVersion(pkg))
    people <- length(unique(corpus$people))
    n <- length(docs$text)
    interviews <- o$source == "box"
    paste(c(
        if (docs$unit == "session") say("method_sessions", n, people)
        else if (docs$unit == "interview") say("method_interviews", n, people)
        else if (interviews) say("method_box", nrow(corpus$input$box$interviews), people)
        else if (is.null(o$docId)) say("method_rows", n) else say("method_people", people),
        if (docs$empty > 0) say("method_empty", docs$empty),
        if (out > 0) say("method_left_out", as.integer(out)),
        if (interviews) say(if (isTRUE(o$dropInterviewer)) "method_no_asked" else "method_asked"),
        say(if (isTRUE(o$removeNumbers)) "method_split" else "method_split_numbers", version("quanteda")),
        if (isTRUE(o$removeStop)) {
            size <- function(x) length(.nl_search_terms(x))
            c(say(paste0("method_stop_", o$language), length(corpus$stop_words)),
              if (size(o$extraStop) > 0) say("method_stop_added", size(o$extraStop)),
              if (size(o$keepWords) > 0) say("method_stop_kept", size(o$keepWords)))
        } else say("method_no_stop"),
        what,
        say("method_versions", version("NarrativeLab"), R.version.string)),
        collapse = " ")
}

.nl_method_corpus <- function(say, o, groups = NULL) c(
    if (o$ngram == "1") say("method_terms") else say("method_ngrams", as.integer(o$ngram)),
    if (isTRUE(o$showVocab)) say("method_vocab", o$window),
    if (isTRUE(o$showReading)) say(paste0("method_reading_", o$language)),
    if (length(groups) > 1) say("method_described", .nl_and(say, say("quoted", groups))))

.nl_method_context <- function(say, lang, o, terms, net) c(
    if (length(terms) > 0) c(say("method_search", .nl_enumerate(say("quoted", terms), lang, 6L)), say("method_near", o$window, o$minNear)),
    if (isTRUE(o$showColloc)) say("method_colloc", o$minColloc),
    if (net) say("method_network", o$netSize, o$window, o$minLink))

.nl_method_compare <- function(say, o, words, sizes, within, people, exact, similarity) {
    levels <- if (within) say("quoted", names(sizes)) else say("size_of", say("quoted", names(sizes)), as.integer(sizes))
    c(if (within) say("report_moments", length(unique(words$term)), .nl_and(say, levels), people)
      else say("report_groups", length(unique(words$term)), .nl_and(say, levels)),
      if (o$ngram != "1") say("method_ngram_unit", as.integer(o$ngram)),
      if (length(sizes) > 2) say("method_rest"),
      say("method_chosen", o$minCount, o$minPeople),
      if (exact) say("method_exact") else say("method_shuffles", o$shuffles, o$seed),
      say(paste0("report_", o$adjust)),
      say("method_log_ratio", format(o$ciWidth)),
      if (similarity) say("method_similarity"))
}

.nl_method_worlds <- function(say, o, compared, version = as.character(utils::packageVersion("rainette"))) c(
    say("method_segments", o$segmentSize, o$minSegments),
    if (o$method == "double") say("method_double", o$minWords, o$minWords2, version) else say("method_simple", o$minWords, version),
    say("method_classes", o$classes, o$minMembers),
    if (!is.null(compared$test)) c(
        say(if (compared$within) "report_class_moments" else "report_class_groups", .nl_and(say, say("quoted", names(compared$levels)))),
        if (compared$test$exact) say("method_exact") else say("method_shuffles", o$shuffles, o$seed)))
