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
# Interpretation of the data.
# ES: Interpretación de los datos.
#
# One function per block called "Interpretation": it receives the results already calculated
# and returns the paragraphs. Each paragraph answers one of these questions: what was found and
# in whom, what it means with these data, how far it can be trusted, and what to do next. A
# sentence is only written if it carries a value or if the data call for it; what is always
# true belongs to the helps (R/help-texts.R).
#
# None of these functions depends on jmvcore. `say(key, ...)` is .nl_say(): the translated
# sentence with its values.
#
# ES: Una función por cada bloque «Interpretación»: recibe los resultados ya calculados y devuelve
# los párrafos. Cada párrafo responde a una de estas preguntas: qué se encontró y en quién, qué
# significa con estos datos, cuánto se puede confiar en ello y qué hacer después. Una frase solo se
# escribe si lleva un valor o si los datos la piden; lo que siempre es cierto va en las ayudas
# (R/help-texts.R). Ninguna de estas funciones depende de jmvcore.
# -----------------------------------------------------------------------------
.nl_say <- function(lang) function(key, ...) {
    text <- .nl_text(lang, "read", key)
    if (...length() > 0) sprintf(text, ...) else text
}

# Sentences of one paragraph, without the ones that do not apply.
# ES: Las frases de un párrafo, sin las que no vienen al caso.
.nl_join <- function(...) {
    parts <- c(...)
    if (length(parts) > 0) paste(parts, collapse = " ")
}

# A percentage that is compared with another one: with a decimal, or 12.5 and 12.5 could be read as 13 and 12.
# ES: Un porcentaje que se compara con otro: con un decimal, o 12,5 y 12,5 podrían leerse como 13 y 12.
.nl_percent <- function(x) sprintf("%.1f", x)

# A small number that is not zero is never written as 0.0.
# ES: Un número pequeño que no es cero nunca se escribe como 0.0.
.nl_small <- function(x) sprintf(if (x >= 0.095 || x == 0) "%.1f" else if (x >= 0.0095) "%.2f" else "%.3f", x)

# A p value as it is written in a report.
# ES: Un valor p tal como se escribe en un informe.
.nl_p <- function(p, say, sign = TRUE) {
    if (p < 0.001) return(say("lowest_p"))
    paste0(if (sign) "= ", sub("^0", "", sprintf("%.3f", p)))
}

# -----------------------------------------------------------------------------
# .nl_read_size()
#
# Input: words - per document; people - .nl_people(); names - of the documents; persons - the
#   name of the person of each one; kept - NULL, or the times of each word that is not a stop
#   word; asked, said - NULL, or the words of each side of each interview; codes - its person.
# ES: El tamaño del corpus: quién habla más, si los documentos se pueden comparar, qué queda sin las
# palabras vacías y en qué entrevistas habla más el entrevistador.
# -----------------------------------------------------------------------------
.nl_read_size <- function(say, lang, words, people, names, persons, kept = NULL, asked = NULL, said = NULL, codes = NULL) {
    n <- length(words)
    by_person <- rowsum(words, people)[, 1]
    k <- length(by_person)
    share <- 100 * max(by_person) / sum(words)
    who <- persons[match(as.integer(names(by_person)[which.max(by_person)]), people)]
    short <- which.min(words)
    long <- which.max(words)
    more <- which(asked > said)
    c(if (n == 1) say("one_document", words)
      else if (k == 1) say("one_person", n)
      else say(if (share * k >= 200) "leaning" else "balanced", who, .nl_percent(share), .nl_percent(100 / k)),
      if (n > 1)
          if (words[long] >= 3 * words[short])
              say("uneven", words[short], names[short], words[long], names[long], 1000 / words[short], 1000 / words[long])
          else say("even", words[short], words[long]),
      if (length(kept) > 0)
          say("remains", as.integer(sum(kept)), 100 * sum(kept) / sum(words), length(kept), sum(kept == 1), sum(kept > 1)),
      if (length(more) > 0) say("asked_more", length(more), length(asked), .nl_enumerate(unique(codes[more]), lang, 5L)))
}

# -----------------------------------------------------------------------------
# .nl_read_terms()
# Input: terms - .nl_frequencies(); people - how many there are; groups - names, or NULL.
# ES: Las palabras frecuentes: cuáles comparten, cuáles son de una sola persona y cuál separa más a los
# grupos.
# -----------------------------------------------------------------------------
.nl_read_terms <- function(say, lang, terms, people, groups = NULL) {
    if (nrow(terms) == 0)
        return(NULL)
    first <- utils::head(terms, 10)
    common <- first$term[first$people >= people / 2]
    leaning <- terms[terms$share >= 50 & terms$count > 1, ]
    gap <- NULL
    if (length(groups) > 1) {
        rates <- as.matrix(terms[paste0("rate_", seq_along(groups))])
        rates <- rates[, colSums(!is.na(rates)) > 0, drop = FALSE]
        if (ncol(rates) > 1) {
            places <- as.integer(sub("rate_", "", colnames(rates)))
            i <- which.max(apply(rates, 1, function(x) max(x) - min(x)))
            top <- which.max(rates[i, ])
            low <- which.min(rates[i, ])
            if (rates[i, top] > rates[i, low])
                gap <- say("group_gap", terms$term[i], rates[i, top], say("quoted", groups[places[top]]),
                           rates[i, low], say("quoted", groups[places[low]]))
        }
    }
    follow <- terms$term[terms$share < 50 & terms$people > 1]
    c(say("first_term", terms$term[1], as.integer(terms$count[1]), terms$rate[1], as.integer(terms$people[1]), people),
      if (people > 1) c(
          if (length(common) > 0) say("shared", nrow(first), length(common), paste(common, collapse = ", "))
          else say("not_shared", nrow(first)),
          if (nrow(leaning) > 0)
              say("one_voice", .nl_enumerate(say("with_percent", leaning$term, leaning$share), lang, 6L)),
          gap,
          if (length(follow) > 0) say("look_at", follow[1])))
}

# -----------------------------------------------------------------------------
# .nl_read_measures()
#
# Input: values - .nl_measures(); names; people; moments - of each document; group - factor or NULL;
#   window; level - the words for a value of readability; titles - of mattr and readability; vocab,
#   reading - which part the user asked for.
# ES: El vocabulario y la legibilidad: el documento central, los extremos, lo que no se pudo medir y
# por qué, los grupos y el cambio entre entrevistas.
# -----------------------------------------------------------------------------
.nl_read_measures <- function(say, values, names, people, moments, group, window, level, titles, vocab, reading) {
    n <- nrow(values)
    digits <- c(mattr = "%.2f", readability = "%.0f")
    extremes <- function(measure) {
        x <- values[[measure]]
        if (sum(!is.na(x)) < 2 || diff(range(x, na.rm = TRUE)) == 0)
            return(NULL)
        say("value_range", titles[[measure]], sprintf(digits[[measure]], min(x, na.rm = TRUE)), names[which.min(x)],
            sprintf(digits[[measure]], max(x, na.rm = TRUE)), names[which.max(x)])
    }
    out <- NULL
    if (vocab) {
        mattr <- stats::median(values$mattr, na.rm = TRUE)
        short <- sum(values$words < window)
        # The window that leaves out as few documents as possible, in steps of five words.
        # ES: La ventana que deja fuera los menos documentos posibles, de cinco en cinco palabras.
        smaller <- max(10, 5 * floor(min(values$words) / 5))
        length_effect <- if (n >= 5 && stats::sd(values$words) > 0 && stats::sd(values$ttr, na.rm = TRUE) > 0)
            stats::cor(values$words, values$ttr, method = "spearman", use = "complete.obs") else 0
        out <- c(
            .nl_join(if (!is.na(mattr)) say("distinct", window, mattr * window, mattr), extremes("mattr")),
            if (short > 0) .nl_join(say("no_window", short, n, window), if (smaller < window && any(values$words >= smaller))
                say("smaller_window", as.integer(smaller), sum(values$words >= smaller), n)),
            if (length_effect <= -0.5) say("ttr_length", length_effect))
    }
    if (reading) {
        middle <- stats::median(values$readability, na.rm = TRUE)
        sentence <- stats::median(values$sentence_length, na.rm = TRUE)
        out <- c(out,
            if (!is.na(middle)) .nl_join(say("middle_reading", middle, level(middle)), extremes("readability")),
            if (!is.na(sentence) && sentence > 40) say("long_sentences", sentence))
    }
    shown <- c(if (vocab) "mattr", if (reading) "readability")
    c(out, .nl_read_groups(say, values, group, shown, digits, titles, anyDuplicated(people) > 0),
      .nl_read_change(say, values, people, moments, shown, titles))
}

.nl_read_groups <- function(say, values, group, shown, digits, titles, repeated) {
    if (is.null(group))
        return(NULL)
    lines <- unlist(lapply(shown, function(measure) {
        x <- split(values[[measure]], group)
        x <- Filter(length, lapply(x, function(v) v[!is.na(v)]))
        if (length(x) > 1)
            say("by_group", titles[[measure]], paste(say("group_value", say("quoted", names(x)),
                sprintf(digits[[measure]], vapply(x, stats::median, 0)), lengths(x)), collapse = ", "))
    }))
    # With several interviews per person, the documents of a group are not independent.
    # ES: Con varias entrevistas por persona, los documentos de un grupo no son independientes.
    if (length(lines) == 0)
        return(NULL)
    size <- table(droplevels(group))
    if (repeated) lines
    else if (length(size) == 2) c(lines, say("test_two", as.integer(min(size))))
    else c(lines, say("test_more", as.integer(min(size)), length(size)))
}

.nl_read_change <- function(say, values, people, moments, shown, titles) {
    known <- .nl_moment_order(moments[nzchar(moments)])
    if (length(known) < 2 || anyDuplicated(people) == 0)
        return(NULL)
    first <- known[1]
    last <- known[length(known)]
    at <- function(measure, moment) {
        rows <- which(moments == moment)
        values[[measure]][rows][match(unique(people), people[rows])]
    }
    lines <- unlist(lapply(shown, function(measure) {
        change <- at(measure, last) - at(measure, first)
        change <- change[!is.na(change)]
        if (length(change) > 0)
            say("change", titles[[measure]], first, last, sum(change > 0), length(change), sum(change < 0))
    }))
    if (length(lines) > 0) c(lines, say("test_moments", sum(!is.na(match(people[moments == last], people[moments == first])))))
}

# The sentences of a report about the corpus.
# ES: Las frases para un informe sobre el corpus.
.nl_report_corpus <- function(say, values, people, window, language, level, vocab, reading) {
    w <- values$words
    mattr <- values$mattr[!is.na(values$mattr)]
    middle <- stats::median(values$readability, na.rm = TRUE)
    .nl_join(
        say("report_corpus", length(w), length(unique(people)), sum(w), stats::median(w), min(w), max(w)),
        if (vocab && length(mattr) > 0) say("report_mattr", window, stats::median(mattr), length(mattr)),
        if (reading && !is.na(middle)) say(paste0("report_reading_", language), middle, level(middle)))
}

# -----------------------------------------------------------------------------
# .nl_read_search()
#
# Input: terms; hits - .nl_find(); people; persons; length_of - words and gaps of each document;
#   near - .nl_neighbours().
# ES: Las palabras buscadas: quién las dice, en qué parte del texto, y qué palabras las acompañan en más
# de una persona.
# -----------------------------------------------------------------------------
.nl_read_search <- function(say, lang, terms, hits, people, persons, length_of, near) {
    total <- length(unique(people))
    of_term <- function(i) {
        mine <- hits[hits$term == i, ]
        n <- nrow(mine)
        by_person <- table(people[mine$doc])
        top <- max(by_person)
        third <- pmin(3, 1 + floor(3 * (mine$from - 0.5) / length_of[mine$doc]))
        thirds <- tabulate(third, 3)
        .nl_join(
            say("use", terms[i], n, length(by_person), total),
            if (total > 1 && n > 2 && top >= n / 2)
                say("use_one", persons[match(as.integer(names(by_person)[which.max(by_person)]), people)],
                    as.integer(top), 100 * top / n),
            # With fewer uses, any place would hold half of them.
            # ES: Con menos usos, cualquier lugar tendría la mitad.
            if (n >= 6) {
                if (max(thirds) > n / 2) say(c("at_start", "at_middle", "at_end")[which.max(thirds)], max(thirds), n)
                else say("spread_out", thirds[1], thirds[2], thirds[3])
            })
    }
    found <- sort(unique(hits$term))
    missing <- terms[setdiff(seq_along(terms), found)]
    c(vapply(utils::head(found, 6), of_term, ""),
      if (length(missing) > 0 && length(found) > 0) say("some_missing", .nl_enumerate(missing, lang, 6L)),
      if (nrow(near) > 0) {
          shared <- near[near$people > 1, ]
          alone <- near[near$people == 1, ]
          tied <- if (nrow(shared) > 0) shared else near
          tied <- tied[which.max(tied$strength), ]
          c(if (tied$strength > 0) .nl_join(
                say("tied", tied$term, as.integer(tied$together), .nl_small(tied$expected), as.integer(tied$people)),
                if (tied$together < 5) say("few_uses", as.integer(tied$together))),
            if (total > 1) c(
                if (nrow(shared) > 0) say("near_shared", .nl_enumerate(shared$term, lang, 8L)) else say("none_shared"),
                if (nrow(shared) > 0 && nrow(alone) > 0) say("near_one", .nl_enumerate(alone$term, lang, 8L))))
      })
}

# -----------------------------------------------------------------------------
# .nl_read_together()
# Input: found - .nl_collocations(); people - how many there are. The network is in R/interpret-plots.R.
# ES: Las palabras que van juntas: cuáles son la forma de hablar de una sola persona. La red está en
# R/interpret-plots.R.
# -----------------------------------------------------------------------------
.nl_read_together <- function(say, lang, found, people) {
    if (NROW(found) == 0)
        return(NULL)
    alone <- found$term[found$people == 1]
    several <- found[found$people >= people / 2, ]
    c(say("first_pair", found$term[1], as.integer(found$count[1]), as.integer(found$people[1]), people),
      if (people > 1) c(
          if (nrow(several) > 0) say("pairs_shared", nrow(found), nrow(several), .nl_enumerate(several$term, lang, 6L)),
          if (length(alone) > 0) say("pairs_one", .nl_enumerate(alone, lang, 6L)),
          if (length(alone) < nrow(found)) say("look_pair", found$term[found$people > 1][1])))
}

# -----------------------------------------------------------------------------
# .nl_read_classes()
#
# Input: found - list(group, merge or NULL, agreement or NULL, k, sizes, words) of Lexical Worlds; persons -
#   the name of each person; min_words - the words from which a segment is not joined.
# ES: Las clases: qué separa la primera división, qué reúne cada una y de quién es, si las dos últimas se
# distinguen y cuánto dependen de la longitud de los segmentos.
# -----------------------------------------------------------------------------
.nl_read_classes <- function(say, lang, found, persons, min_words, tree = NULL) {
    sizes <- found$sizes
    words <- found$words
    one <- function(class) {
        own <- words[words$class == class, ]
        size <- sizes[class, ]
        if (nrow(own) == 0)
            return(say("class_no_words", size$percent))
        # Of its first words, the one that most people say, and the one that most sets it apart.
        # ES: De sus primeras palabras, la que más personas dicen y la que más la distingue.
        first <- utils::head(own, 10)
        wide <- first[which.max(first$people), ]
        only <- first$term[first$outside < 1]
        c(say("class_is", size$percent, .nl_enumerate(own$term, lang, 8L)),
          say("class_word", own$term[1], own$inside[1], own$outside[1]),
          if (length(only) > 0) say("class_only", .nl_enumerate(only, lang, 5L)),
          if (length(persons) > 1) c(
              say("class_people", size$people, length(persons)),
              if (size$share >= 50) say("class_one_person", persons[size$who], size$share)
              else say("class_top_person", persons[size$who], size$share),
              if (wide$people > 1) say("class_wide", wide$term, wide$people)))
    }
    left <- 100 * mean(is.na(found$group))
    typical <- utils::head(words[words$class == which.max(sizes$segments), ], 10)
    typical <- typical[which.max(typical$people), ]
    big <- which.max(sizes$percent)
    small <- which.min(sizes$percent)
    do.call(.nl_paragraphs, c(
        list(function(key) if (is.numeric(key)) say("lead_class", key) else say(key)),
        list(list("lead_found", c(say("classes_sizes", found$k, big, sizes$percent[big], small, sizes$percent[small]), tree))),
        lapply(seq_len(found$k), function(class) list(class, one(class))),
        list(list("lead_trust", c(
                 if (!is.null(found$agreement))
                     say(if (found$agreement >= 80) "steady" else if (found$agreement >= 60) "half_steady" else "fragile",
                         min_words, ceiling(1.5 * min_words), found$agreement),
                 if (is.null(found$merge) || left >= 20)
                     say(if (left < 20) "few_left" else if (left < 50) "some_left" else "many_left", sum(is.na(found$group)), length(found$group), left),
                 if (min(sizes$segments) < 10) say("class_small", which.min(sizes$segments), min(sizes$segments)))),
             list("lead_next", if (nrow(typical) > 0) say("look_class", typical$class, typical$term, typical$people)))))
}

# Numbers or names in a sentence: "1, 2 and 4".
# ES: Números o nombres en una frase: «1, 2 y 4».
.nl_and <- function(say, x) {
    if (length(x) < 2)
        return(as.character(x))
    last <- utils::tail(x, 1)
    text <- say("and", paste(utils::head(x, -1), collapse = ", "), last)
    # In Spanish "y" becomes "e" before the sound i: "médico e informe", but "agua y hielo".
    # ES: "y" pasa a "e" ante el sonido i: "médico e informe", pero "agua y hielo".
    if (endsWith(text, paste(" y", last)) && grepl("^\u00ab?h?[i\u00ed](?![aeo\u00e1\u00e9\u00f3])", last, ignore.case = TRUE, perl = TRUE))
        text <- paste0(substr(text, 1, nchar(text) - nchar(last) - 2), "e ", last)
    text
}

# -----------------------------------------------------------------------------
# .nl_read_class_people()
#
# Input: first - the first words of each class; compared - NULL, or list(test, levels, within, people) of the
#   analysis; shares - the sentences of .nl_read_shares_plot() when the plot is not shown.
# ES: Si alguna clase ocupa más sitio en un grupo o momento: cuánto, en qué lado, y qué permite decir.
# -----------------------------------------------------------------------------
.nl_read_class_people <- function(say, first, compared = NULL, shares = NULL) {
    test <- compared$test
    if (is.null(test))
        return(shares)
    told <- function(key, class) {
        mean <- test$mean[class, ]
        say(key, class, first[class], say("quoted", names(mean)[which.max(mean)]), 100 * max(mean),
            say("quoted", names(mean)[which.min(mean)]), 100 * min(mean), .nl_p(test$adjusted[class], say))
    }
    differ <- which(test$adjusted <= 0.05)
    same <- setdiff(seq_along(test$adjusted), differ)
    main <- say("level_main", say("quoted", colnames(test$mean)), apply(test$mean, 2, which.max), 100 * apply(test$mean, 2, max))
    .nl_paragraphs(say,
        list("lead_found", if (length(differ) > 0) c(
                 vapply(differ[order(test$adjusted[differ])], function(class) told("class_differs", class), ""),
                 if (length(same) > 0) say("class_same", .nl_and(say, same)))
             else told("class_closest", which.min(test$p))),
        list("lead_each", say("levels_main", paste(main, collapse = "; "))),
        list("lead_people", shares),
        list("lead_trust", c(if (min(compared$levels) < 10) say("few_to_tell", min(compared$levels)),
                             if (length(differ) > 0) say("parts_tied"))))
}

# -----------------------------------------------------------------------------
# .nl_report_worlds()
# The sentences for the report of the user.
# ES: Las frases para el informe del usuario.
# -----------------------------------------------------------------------------
.nl_report_worlds <- function(say, found, first, compared = NULL) {
    named <- say("worlds_class", found$sizes$class, found$sizes$percent, first)
    left <- sum(is.na(found$group))
    test <- compared$test
    differ <- if (!is.null(test)) which(test$adjusted <= 0.05)
    .nl_join(
        say("report_classes", found$k, paste(named, collapse = "; ")),
        if (left > 0) say("report_left", left, 100 * left / length(found$group)),
        if (!is.null(test))
            if (length(differ) > 0) say("report_class_differ", paste(say("report_class_p", differ, vapply(test$adjusted[differ], .nl_p, "", say)), collapse = "; "))
            else say("report_no_class_differs", .nl_p(min(test$adjusted), say, FALSE)))
}
