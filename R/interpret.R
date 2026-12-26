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
# Input: found - .nl_collocations(), or NULL; net - .nl_word_network(), or NULL; people - how many.
# ES: Las palabras que van juntas y las comunidades de la red, con sus palabras y con la que las une.
# -----------------------------------------------------------------------------
.nl_read_together <- function(say, lang, found, net, people, window, min_link) {
    alone <- found$term[found$people == 1]
    out <- c(
        if (NROW(found) > 0) say("first_pair", found$term[1], as.integer(found$count[1]), as.integer(found$people[1]), people),
        if (people > 1 && length(alone) > 0) say("pairs_one", .nl_enumerate(alone, lang, 6L)))
    nodes <- net$nodes
    if (NROW(nodes) == 0)
        return(out)
    size <- table(nodes$community)
    if (length(size) == 1)
        return(c(out, say("one_community", nrow(nodes), window)))
    of_community <- function(k) {
        mine <- nodes[nodes$community == k, ]
        say("community", k, nrow(mine), paste(utils::head(mine$term[order(-mine$count, mine$term)], 6), collapse = ", "))
    }
    centre <- order(-nodes$between, nodes$term)[1]
    reached <- unique(nodes$community[c(net$links$to[net$links$from == centre], net$links$from[net$links$to == centre])])
    reached <- union(nodes$community[centre], reached)
    pieces <- igraph::components(igraph::graph_from_data_frame(net$links[c("from", "to")], directed = FALSE))$no
    c(out, say("communities", nrow(nodes), length(size)), vapply(seq_len(min(8, length(size))), of_community, ""),
      if (nodes$between[centre] > 0)
          if (length(reached) > 1) say("bridge", nodes$term[centre], length(reached))
          else say("inside", nodes$term[centre], as.integer(reached)),
      if (pieces > 1) say("pieces", pieces, min_link))
}

# -----------------------------------------------------------------------------
# .nl_read_words()
#
# Input: words - $words of .nl_compare(), from the clearest difference; sides - the names of the two
#   sides (NULL with more than two groups: each one against the rest); size - data frame with the
#   people of the two sides of each contrast (contrast, a, b); adjust; change - function(term)
#   with the people in whom the word goes up, down and stays, or NULL.
# ES: Las palabras que difieren: cuánto, en cuántas personas y con qué precisión; las que son de unos
# pocos; las que solo marcaría G2; y, si no difiere ninguna, qué diferencia habría podido pasar
# inadvertida.
# -----------------------------------------------------------------------------
.nl_read_words <- function(say, lang, words, sides, size, adjust, change = NULL) {
    if (nrow(words) == 0)
        return(NULL)
    side <- function(row, first) if (is.null(sides) && !first) say("the_rest")
        else say("quoted", if (is.null(sides)) row$contrast else sides[2 - first])
    describe <- function(row) {
        people <- size[match(row$contrast, size$contrast), ]
        up <- row$ratio >= 0
        # From the side that says it more.
        # ES: Desde el lado que más la dice.
        rate <- c(row$rate_a, row$rate_b)
        users <- as.integer(c(row$people_a, row$people_b))
        all <- as.integer(c(people$a, people$b))
        ends <- c(row$lower, row$upper)
        if (!up) {
            rate <- rev(rate); users <- rev(users); all <- rev(all); ends <- -rev(ends)
        }
        .nl_join(
            if (rate[2] == 0) say("only_in", row$term, side(row, up), side(row, !up), rate[1], users[1], all[1])
            else say("more_in", row$term, 2^abs(row$ratio), side(row, up), side(row, !up), rate[1], rate[2],
                     users[1], all[1], users[2], all[2]),
            if (rate[2] > 0 && !anyNA(ends))
                if (ends[1] > 0) say("between", 2^ends[1], 2^ends[2]) else say("includes_none", 2^-ends[1], 2^ends[2]),
            if (!is.null(change)) {
                n <- change(row$term)
                say("by_person", n[1], n[2], n[3])
            })
    }
    each <- function(rows) vapply(seq_len(nrow(rows)), function(i) describe(rows[i, ]), "")
    differ <- words[words$adjusted <= 0.05, ]
    differ <- differ[order(differ$adjusted, differ$p, -abs(differ$ratio)), ]
    raw <- say("uncorrected", sum(words$p <= 0.05), nrow(words), 0.05 * nrow(words))
    half <- stats::median((words$upper - words$lower) / 2, na.rm = TRUE)
    precision <- if (!is.na(half)) say("precision", 2^half)
    g2_only <- .nl_only_g2(say, words, adjust)
    if (nrow(differ) == 0) {
        nearest <- words[order(words$adjusted, words$p, -abs(words$ratio)), ][1, ]
        return(c(
            .nl_join(say(if (adjust == "none") "closest_none" else "closest", .nl_p(nearest$adjusted, say, FALSE)), describe(nearest)),
            if (adjust != "none") raw, precision, g2_only))
    }
    # The clearest of each side, so that no side is left without its words.
    # ES: Las más claras de cada lado, para que ninguno quede sin sus palabras.
    from <- if (is.null(sides)) differ$contrast else differ$ratio >= 0
    place <- stats::ave(seq_len(nrow(differ)), from, FUN = seq_along)
    # In how many people of the side that says it more.
    # ES: En cuántas personas del lado que más la dice.
    people <- size[match(differ$contrast, size$contrast), ]
    part <- ifelse(differ$ratio >= 0, differ$people_a / people$a, differ$people_b / people$b)
    few <- unique(differ$term[part < 0.5])
    reach <- which.max(part)
    shown <- utils::head(differ[place <= if (is.null(sides)) 1 else 2, ], 5)
    zeros <- unique(shown$term[is.na(shown$lower)])
    one_side <- !is.null(sides) && nrow(differ) > 2 && length(unique(differ$ratio > 0)) == 1
    up <- differ$ratio[1] > 0
    c(each(shown),
      if (length(zeros) > 0) say("zeros", .nl_enumerate(zeros, lang)),
      if (all(part < 0.5))
          say("minority_all", differ$term[reach], as.integer(ifelse(differ$ratio >= 0, differ$people_a, differ$people_b)[reach]),
              as.integer(ifelse(differ$ratio >= 0, people$a, people$b)[reach]))
      else if (length(few) > 0) say("minority", .nl_enumerate(few, lang, 6L)),
      if (one_side) say("one_side", say("quoted", sides[2 - up]), say("quoted", sides[1 + up])),
      if (adjust == "none") raw,
      g2_only,
      say("look_differ", differ$term[1], side(differ[1, ], TRUE), side(differ[1, ], FALSE)))
}

# The words that G2 marks with the correction that corresponds, and the test by people does not.
# ES: Las palabras que marca G2 con la corrección que corresponde, y no la prueba por personas.
.nl_only_g2 <- function(say, words, adjust) {
    marked <- stats::p.adjust(stats::pchisq(words$g2, 1, lower.tail = FALSE), switch(adjust, bh = "BH", max = "holm", "none"))
    only <- words[marked <= 0.05 & !words$term %in% words$term[words$adjusted <= 0.05], ]
    if (nrow(only) == 0)
        return(NULL)
    # The example is the one that most depends on few people.
    # ES: El ejemplo es la que más depende de pocas personas.
    users <- only$people_a + only$people_b
    uses <- only$a + only$b
    i <- which.max(uses / users)
    say("only_g2", length(unique(only$term)), only$term[i], as.integer(uses[i]), as.integer(users[i]))
}

# -----------------------------------------------------------------------------
# .nl_read_similarity()
# Input: found - .nl_similarity(); differ - the words that differ after the correction.
# ES: Los grupos enteros, y si coincide con lo que dicen las palabras una a una.
# -----------------------------------------------------------------------------
.nl_read_similarity <- function(say, lang, found, differ) {
    found$one <- say("quoted", found$one)
    found$two <- say("quoted", found$two)
    if (nrow(found) == 1) {
        apart <- found$p <= 0.05
        some <- length(differ) > 0
        return(c(
            say(if (apart) "less_alike" else "as_alike", found$one, found$two, found$cosine, found$shuffled, .nl_p(found$p, say)),
            if (apart && some) say("both_levels") else if (apart) say("spread_difference")
            else if (some) say("few_words", .nl_enumerate(differ, lang, 6L)) else say("no_level")))
    }
    apart <- found[found$p <= 0.05, ]
    low <- found[which.min(found$cosine), ]
    high <- found[which.max(found$cosine), ]
    c(if (nrow(apart) > 0)
          say("pairs_differ", nrow(apart), nrow(found), .nl_enumerate(say("a_pair", apart$one, apart$two), lang, 6L))
      else say("pairs_none", nrow(found)),
      say("pair_extremes", low$one, low$two, low$cosine, high$one, high$two, high$cosine))
}

# The sentences of a report about the comparison.
# ES: Las frases para un informe sobre la comparación.
.nl_report_compare <- function(say, words, two, sizes, within, people, adjust, ci) {
    levels <- if (within) say("quoted", names(sizes)) else say("size_of", say("quoted", names(sizes)), as.integer(sizes))
    last <- length(levels)
    levels <- say("and", paste(levels[-last], collapse = ", "), levels[last])
    total <- length(unique(words$term))
    differ <- words[words$adjusted <= 0.05, ]
    # With several groups, each word is told once, in the group where it is clearest.
    # ES: Con varios grupos, cada palabra se cuenta una vez, en el grupo donde es más clara.
    differ <- differ[order(differ$adjusted, differ$p, -abs(differ$ratio)), ]
    differ <- differ[!duplicated(differ$term), ]
    many <- nrow(differ)
    differ <- utils::head(differ, 5)
    each <- vapply(seq_len(nrow(differ)), function(i) {
        row <- differ[i, ]
        p <- .nl_p(row$adjusted, say)
        name <- if (two) say("quoted", row$term) else say("word_of", row$term, say("quoted", row$contrast))
        if (is.na(row$lower)) say("report_word_zero", name, row$ratio, p)
        else say("report_word", name, row$ratio, format(ci), row$lower, row$upper, p)
    }, "")
    each <- paste(each, collapse = "; ")
    if (many > 5)
        each <- say("and_more", each, many - 5L)
    .nl_join(
        if (within) say("report_moments", total, levels, people) else say("report_groups", total, levels),
        say(paste0("report_", adjust)),
        if (nrow(differ) == 0) say("report_no_differ", .nl_p(min(words$adjusted), say, FALSE))
        else say(if (two) "report_differ" else "report_differ_groups", many, each))
}

# -----------------------------------------------------------------------------
# .nl_read_classes()
#
# Input: found - list(group, merge or NULL, agreement or NULL, k, sizes, words) of Lexical Worlds; persons -
#   the name of each person; min_words - the words from which a segment is not joined.
# ES: Las clases: qué separa la primera división, qué reúne cada una y de quién es, si las dos últimas se
# distinguen y cuánto dependen de la longitud de los segmentos.
# -----------------------------------------------------------------------------
.nl_read_classes <- function(say, lang, found, persons, min_words) {
    sizes <- found$sizes
    words <- found$words
    of <- function(class, most = 3) paste(utils::head(words$term[words$class %in% class], most), collapse = ", ")
    side <- function(classes) if (length(classes) == 1) say("side_one", classes, of(classes, 4))
        else say("side_many", .nl_and(say, classes), paste(unlist(lapply(classes, of, 2)), collapse = ", "))
    leaves <- function(node) if (node < 0) -node else unlist(lapply(found$merge[node, ], leaves))
    root <- if (!is.null(found$merge)) lapply(found$merge[nrow(found$merge), ], leaves)
    one <- function(class) {
        own <- words[words$class == class, ]
        size <- sizes[class, ]
        if (nrow(own) == 0)
            return(say("class_no_words", class, size$percent))
        .nl_join(
            say("class_is", class, size$percent, .nl_enumerate(own$term, lang, 5L)),
            say("class_word", own$term[1], own$inside[1], own$outside[1]),
            if (length(persons) > 1) say("class_people", size$people, length(persons)),
            if (length(persons) > 1 && size$share >= 50) say("class_one_person", persons[size$who], size$share))
    }
    # The two classes of the last division: many words in common ask for one class fewer.
    # ES: Las dos clases de la última división: muchas palabras en común piden una clase menos.
    last <- if (!is.null(found$merge) && found$k > 2) -found$merge[1, ]
    common <- if (!is.null(last)) intersect(utils::head(words$term[words$class == last[1]], 15), utils::head(words$term[words$class == last[2]], 15))
    left <- 100 * mean(is.na(found$group))
    typical <- utils::head(words[words$class == which.max(sizes$segments), ], 10)
    typical <- typical[which.max(typical$people), ]
    c(if (!is.null(root)) say("first_division", side(sort(root[[1]])), side(sort(root[[2]]))),
      vapply(seq_len(found$k), one, ""),
      if (length(common) >= 2) say("last_division", last[1], last[2], length(common), .nl_enumerate(common, lang, 5L)),
      if (is.null(found$merge) || left >= 20)
          say(if (left < 20) "few_left" else if (left < 50) "some_left" else "many_left", sum(is.na(found$group)), length(found$group), left),
      if (!is.null(found$agreement))
          say(if (found$agreement >= 80) "steady" else if (found$agreement >= 60) "half_steady" else "fragile",
              min_words, ceiling(1.5 * min_words), found$agreement),
      if (nrow(typical) > 0) say("look_class", typical$class, typical$term, typical$people))
}

# Numbers or names in a sentence: "1, 2 and 4".
# ES: Números o nombres en una frase: «1, 2 y 4».
.nl_and <- function(say, x) if (length(x) < 2) as.character(x) else say("and", paste(utils::head(x, -1), collapse = ", "), utils::tail(x, 1))

# -----------------------------------------------------------------------------
# .nl_read_class_people()
#
# Input: shares - .nl_class_shares() by text; segments - of each text; names - of the texts; first - the first
#   words of each class; compared - NULL, or list(test, levels, within, people) of the analysis.
# ES: Quién habla en cada clase: los textos más concentrados y más repartidos, las clases de casi todos y si
# alguna ocupa más sitio en un grupo o momento.
# -----------------------------------------------------------------------------
.nl_read_class_people <- function(say, lang, shares, segments, names, first, compared = NULL) {
    # With fewer than 5 segments, a share jumps 20 points or more with a single one.
    # ES: Con menos de 5 segmentos, una parte salta 20 puntos o más con uno solo.
    able <- which(!is.na(shares[, 1]) & segments >= 5)
    top <- apply(shares, 1, max)
    out <- NULL
    if (length(able) > 1) {
        most <- able[which.max(top[able])]
        least <- able[which.min(top[able])]
        in_all <- which(colSums(shares[able, , drop = FALSE] > 0) == length(able))
        out <- c(
            say("most_in_one", names[most], which.max(shares[most, ]), 100 * top[most], first[which.max(shares[most, ])]),
            if (top[least] < top[most] - 0.1) say("most_mixed", names[least], 100 * top[least], which.max(shares[least, ])),
            if (length(in_all) > 0) say("class_in_all", .nl_and(say, in_all), length(able)))
    }
    short <- sum(!is.na(shares[, 1]) & segments < 5)
    if (nrow(shares) > 1 && short > nrow(shares) / 2)
        out <- c(out, say("short_texts", short, nrow(shares)))
    test <- compared$test
    if (is.null(test))
        return(out)
    extremes <- function(class) {
        mean <- test$mean[class, ]
        list(high = say("quoted", names(mean)[which.max(mean)]), low = say("quoted", names(mean)[which.min(mean)]),
             top = 100 * max(mean), bottom = 100 * min(mean))
    }
    told <- function(key, class) {
        x <- extremes(class)
        say(key, class, first[class], x$high, x$top, x$low, x$bottom, .nl_p(test$adjusted[class], say))
    }
    differ <- which(test$adjusted <= 0.05)
    c(out, if (length(differ) > 0) vapply(differ[order(test$adjusted[differ])], function(class) told("class_differs", class), "")
      else c(told("class_closest", which.min(test$p)),
             if (min(compared$levels) < 10) say("few_to_tell", min(compared$levels))))
}

# -----------------------------------------------------------------------------
# .nl_report_worlds()
# The sentences for the report of the user.
# ES: Las frases para el informe del usuario.
# -----------------------------------------------------------------------------
.nl_report_worlds <- function(say, found, texts, people, o, first, compared = NULL) {
    version <- as.character(utils::packageVersion("rainette"))
    named <- say("worlds_class", found$sizes$class, found$sizes$percent, first)
    left <- sum(is.na(found$group))
    test <- compared$test
    differ <- if (!is.null(test)) which(test$adjusted <= 0.05)
    .nl_join(
        say("report_worlds", texts, people, length(found$group), o$segmentSize),
        if (o$method == "double") say("report_double", version, o$minWords, o$minWords2) else say("report_simple", version, o$minWords),
        say("report_classes", found$k, paste(named, collapse = "; ")),
        if (left > 0) say("report_left", left, 100 * left / length(found$group)),
        if (!is.null(test)) c(
            say(if (compared$within) "report_class_moments" else "report_class_groups", paste(say("quoted", names(compared$levels)), collapse = ", ")),
            if (length(differ) > 0) say("report_class_differ", paste(say("report_class_p", differ, vapply(test$adjusted[differ], .nl_p, "", say)), collapse = "; "))
            else say("report_no_differ", .nl_p(min(test$adjusted), say, FALSE))))
}
