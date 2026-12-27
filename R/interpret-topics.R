# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# The topics put into words, and what goes with them. The parts about the variables, the bars and the words of each one are also
# used by the guided constructs: `named` holds how each topic or construct is called inside a sentence.
# ES: Los temas puestos en palabras, y lo que va con ellos. Las partes sobre las variables, las barras y las palabras
# también sirven a los constructos guiados: `named` dice cómo se llama cada tema o constructo dentro de una frase.
# -----------------------------------------------------------------------------

# Upper case for the name that opens a sentence.
# ES: Mayúscula para el nombre que abre una frase.
.nl_capital <- function(x) paste0(toupper(substr(x, 1, 1)), substring(x, 2))

# Names in a sentence, the first `most` of them.
# ES: Nombres en una frase, los primeros `most`.
.nl_some <- function(say, x, most = 6) if (length(x) <= most) .nl_and(say, x) else say("and_more", paste(x[seq_len(most)], collapse = ", "), length(x) - most)

# -----------------------------------------------------------------------------
# .nl_read_topics()
#
# Input: found - the topics: k, first, table, words, share, scores, size, steady, settled; persons - the name of each person.
# Output: paragraphs with a name: what was found, one per topic (the ten largest), how far to trust it and what to do next.
# ES: Qué se encontró, un párrafo por tema (los diez mayores), cuánto fiarse y qué hacer después.
# -----------------------------------------------------------------------------
.nl_read_topics <- function(say, lang, found, persons) {
    t <- found$table
    big <- which.max(t$percent)
    small <- which.min(t$percent)
    main <- apply(found$scores, 1, max)
    middle <- stats::median(main, na.rm = TRUE)
    spoken <- sum(!is.na(main))
    one <- function(topic) {
        words <- found$words[found$words$class == topic, ]
        own <- words$term[words$own >= 90]
        lent <- words[words$own < 50, ]
        wide <- words[which.max(words$people), ]
        c(say("topic_is", t$percent[topic], .nl_enumerate(words$term, lang, 8L)),
          if (length(own) > 0) say("topic_own", .nl_enumerate(own, lang, 5L)) else say("topic_none_own"),
          if (nrow(lent) > 0) say("topic_lent", lent$term[1], lent$own[1]),
          if (length(persons) > 1) c(
              say("topic_people", t$people[topic], length(persons), 100 / found$k),
              if (t$share[topic] >= 50) say("topic_one_person", persons[t$who[topic]], t$share[topic])
              else if (t$share[topic] >= 10) say("topic_top_person", persons[t$who[topic]], t$share[topic]),
              if (wide$people > 1) say("topic_wide", wide$term, wide$people)),
          if (!is.null(found$steady)) say(.nl_steady_key(found$steady[topic]), found$steady[topic]))
    }
    shown <- sort(utils::head(order(-t$percent), 10))
    weak <- if (!is.null(found$steady)) which(found$steady < 5)
    least <- if (!is.null(found$steady)) which.min(found$steady)
    do.call(.nl_paragraphs, c(
        list(function(key) if (is.numeric(key)) say("lead_topic", key) else say(key)),
        list(list("lead_found", c(
            say("topics_sizes", spoken, found$k, big, t$percent[big], small, t$percent[small]),
            say(if (middle >= 70) "topics_apart" else if (middle >= 50) "topics_part" else "topics_mixed", middle),
            if (found$k > length(shown)) say("topics_shown", length(shown))))),
        lapply(shown, function(topic) list(topic, one(topic))),
        list(list("lead_trust", c(
                 if (!is.null(found$steady)) c(
                     say("topics_steady", mean(found$steady)),
                     if (length(weak) > 0) say("topics_weak", .nl_and(say, weak)) else say("topics_firm", least, found$steady[least])),
                 if (sum(found$size > 0) < 10 * found$k) say("topics_few", sum(found$size > 0) / found$k))),
             list("lead_next", c(
                 if (length(weak) > found$k / 3) say("fewer_topics", found$k),
                 say("name_topic", big, found$words$term[found$words$class == big][1], sum(max.col(found$scores[!is.na(main), , drop = FALSE], "first") == big)))))))
}
.nl_steady_key <- function(steady) if (steady >= 7) "topic_steady" else if (steady >= 5) "topic_half" else "topic_fragile"

# -----------------------------------------------------------------------------
# .nl_read_choice()
# Input: choice - .nl_topic_choice(); k - the number in use.
# ES: Qué número de temas se sostiene mejor, cuál tiene las palabras más unidas y dónde queda el que se usa.
# -----------------------------------------------------------------------------
.nl_read_choice <- function(say, choice, k) {
    steady <- !anyNA(choice$steady)
    together <- choice[which.max(choice$coherence), ]
    apart <- choice[which.max(choice$exclusivity), ]
    firm <- if (steady) choice[which.max(choice$steady), ]
    used <- choice[choice$k == k, ]
    c(.nl_join(
          if (steady) say("choice_firm", firm$k, firm$steady),
          if (steady && nrow(choice) > 1) {
              worst <- choice[which.min(choice$steady), ]
              if (firm$steady - worst$steady < 1) say("choice_flat", worst$steady, firm$steady) else say("choice_worst", worst$k, worst$steady)
          }),
      if (nrow(choice) > 1) .nl_join(
          if (together$k == apart$k) say("choice_both", together$k)
          else say("choice_ends", together$k, together$coherence, apart$k, apart$exclusivity)),
      if (steady) .nl_join(
          if (nrow(used) == 0) say("choice_outside", k)
          else if (used$k == firm$k) say("choice_used_best", k)
          else if (firm$steady - used$steady < 1) say("choice_used_near", k, used$steady)
          else say("choice_used_worse", k, used$steady, firm$k)))
}

# -----------------------------------------------------------------------------
# .nl_read_topic_words()
# Input: words - class, term, percent; names - how each panel is called (topics by default).
# ES: Las barras de las palabras: qué tema tiene una palabra que manda, cuál las tiene parejas y qué palabras se repiten.
# -----------------------------------------------------------------------------
.nl_read_topic_words <- function(say, lang, words, names = NULL) {
    classes <- unique(words$class)
    if (is.null(names))
        names <- say("topic_short", seq_len(max(classes)))
    first <- vapply(classes, function(class) words$percent[words$class == class][1], 0)
    drop <- vapply(classes, function(class) { x <- words$percent[words$class == class]; if (length(x) > 1) x[1] / max(x[2], 1e-9) else 1 }, 0)
    long <- which.max(first)
    low <- which.min(first)
    lead <- classes[drop >= 1.5]
    twice <- unique(words$term[duplicated(words$term)])
    top <- function(class) words$term[words$class == class][1]
    c(.nl_join(
          say("bars_longest", top(classes[long]), names[classes[long]], first[long]),
          if (length(classes) > 1 && first[low] < 0.7 * first[long]) say("bars_lowest", names[classes[low]], first[low])),
      .nl_join(
          if (length(lead) > 0) say("bars_lead", paste(vapply(lead, function(class) say("bars_lead_one", top(class), names[class]), ""), collapse = ", "))
          else say("bars_level", max(drop)),
          if (length(classes) > 1) if (length(twice) > 0) say("bars_twice", .nl_enumerate(twice, lang, 6L)) else say("bars_no_twice", as.integer(max(table(words$class))))))
}

# -----------------------------------------------------------------------------
# .nl_read_links()
# Input: links - correlations; named.
# ES: Qué par de temas aparece más en los mismos textos y cuál se excluye más.
# -----------------------------------------------------------------------------
.nl_read_links <- function(say, links, named) {
    pairs <- which(upper.tri(links), arr.ind = TRUE)
    r <- links[pairs]
    pair <- function(key, i) say(key, .nl_capital(named[pairs[i, 1]]), named[pairs[i, 2]], r[i])
    # The parts add up to 100: with k topics that ignore each other the correlation is already about -1 / (k - 1).
    # ES: Las partes suman 100: con k temas que se ignoran, la correlación ya es de -1 / (k - 1).
    base <- -1 / (ncol(links) - 1)
    c(.nl_join(if (max(r) >= 0.1) pair("links_top", which.max(r)) else say("links_none", max(r)),
               if (sum(r >= 0.1) > 1) say("links_count", sum(r >= 0.1), length(r))),
      .nl_join(if (length(r) > 1) pair("links_low", which.min(r)), say("links_base", ncol(links), base)))
}

# -----------------------------------------------------------------------------
# .nl_read_parts()
# Input: state - .nl_shares_state(); named.
# ES: Las barras de cuánto ocupa cada tema: cuál manda en cada una, cuál cambia más de una a otra y cuál es de todos.
# -----------------------------------------------------------------------------
.nl_read_parts <- function(say, state, named) {
    x <- state$shares
    most <- max.col(x, "first")
    if (nrow(x) == 1) {
        order <- order(-x[1, ])
        half <- which(cumsum(x[1, order]) >= 50)[1]
        return(c(say("parts_one", .nl_capital(named[order[1]]), x[1, order[1]]),
                 if (ncol(x) > 2) if (half > 1) say("parts_half", half, ncol(x)) else say("parts_half_one")))
    }
    range <- apply(x, 2, function(y) max(y) - min(y))
    wide <- which.max(range)
    tight <- which.min(range)
    quoted <- say("quoted", state$names)
    one <- unique(most)
    c(if (length(one) == 1) say("parts_same_top", .nl_capital(named[one]), nrow(x))
      else if (nrow(x) <= 6) say("parts_tops", paste(say("parts_top", quoted, named[most], x[cbind(seq_along(most), most)]), collapse = "; "))
      else {
          main <- table(factor(most, seq_len(ncol(x))))
          say("parts_main", .nl_capital(named[which.max(main)]), as.integer(max(main)), nrow(x))
      },
      .nl_join(say("parts_range", .nl_capital(named[wide]), min(x[, wide]), quoted[which.min(x[, wide])], max(x[, wide]), quoted[which.max(x[, wide])]),
               if (ncol(x) > 2) say("parts_tight", .nl_capital(named[tight]), min(x[, tight]), max(x[, tight]))),
      if (state$many) say("parts_means"))
}

# -----------------------------------------------------------------------------
# The variables and the time
# ES: Las variables y el tiempo
# -----------------------------------------------------------------------------

# One difference in a sentence. row - of .nl_effect_names(); time - how the moments are called.
# ES: Una diferencia en una frase.
.nl_effect_told <- function(say, row, named) {
    side <- function(x) say("quoted", x)
    up <- row$estimate >= 0
    size <- abs(row$estimate)
    end <- say("effect_interval", if (up) row$lower else -row$upper, if (up) row$upper else -row$lower, .nl_p(row$adjusted, say))
    who <- .nl_capital(named[row$score])
    more <- if (up) row$level else row$base
    less <- if (up) row$base else row$level
    text <- if (nzchar(row$with)) {
        if (nzchar(row$level)) say("effect_cross", who, side(row$level), side(row$base), say(if (up) "cross_up" else "cross_down", size),
                                   if (nzchar(row$with_level)) say("cross_level", side(row$with), side(row$with_level), side(row$with_base)) else say("cross_number", side(row$with)))
        else say("effect_cross_number", who, side(row$variable), side(row$with), size)
    } else if (row$kind == "change") say(if (up) "effect_rises" else "effect_falls", who, size, side(row$from), side(row$to))
    else if (row$kind == "change_by") {
        if (nzchar(row$level)) say("effect_change_level", who, side(row$from), side(row$to), size, side(more), side(less))
        else say(if (up) "effect_change_up" else "effect_change_down", who, side(row$from), side(row$to), size, side(row$variable))
    } else if (nzchar(row$level)) say("effect_level", who, size, side(more), side(less))
    else say(if (up) "effect_number_up" else "effect_number_down", who, size, side(row$variable), format(signif(row$spread, 3)))
    paste0(text, " ", end)
}

# -----------------------------------------------------------------------------
# .nl_read_effects()
#
# Input: effects - list(rows, people, dropped) of the analysis; named; bars - the sentences of .nl_read_parts() when the plot is not
#   shown.
# Output: a paragraph for each question (a variable, a crossing or a change), and how far it can be trusted.
# whole - the scores of a text add up to 100: what one gains, the others lose.
# ES: Un párrafo por pregunta (una variable, un cruce o un cambio), y cuánto fiarse. whole: las puntuaciones de un texto suman 100.
# -----------------------------------------------------------------------------
.nl_read_effects <- function(say, effects, named, bars = NULL, whole = TRUE) {
    rows <- effects$rows
    questions <- lapply(split(rows, rows$question), function(mine) {
        firm <- mine[mine$adjusted <= 0.05, ]
        firm <- firm[order(firm$adjusted, -abs(firm$estimate)), ]
        told <- vapply(seq_len(min(nrow(firm), 4)), function(i) .nl_effect_told(say, firm[i, ], named), "")
        rest <- setdiff(unique(mine$score), firm$score)
        reach <- max(abs(c(mine$lower, mine$upper)))
        close <- mine[order(mine$p, -abs(mine$estimate)), ][1, ]
        list(say("quoted", mine$variable_shown[1]), if (nrow(firm) > 0) c(
                told,
                if (nrow(firm) > 4) say("effects_more", nrow(firm) - 4L),
                if (length(rest) > 0) say("effects_rest", .nl_some(say, named[rest], 4)))
            else c(if (nrow(mine) == 1) say("effects_none_one") else say("effects_none", nrow(mine)), .nl_effect_told(say, close, named), say("effects_reach", reach)))
    })
    differ <- rows[rows$adjusted <= 0.05, ]
    lost <- sum(rows$p <= 0.05) - nrow(differ)
    # What another topic gives when one grows: the parts add up to 100.
    # ES: Lo que cede un tema cuando otro crece: las partes suman 100.
    both <- if (whole) Filter(function(x) any(x$estimate > 0) && any(x$estimate < 0), unname(split(differ, paste(differ$question, differ$contrast))))
    do.call(.nl_paragraphs, c(
        list(function(key) if (startsWith(key, "lead_")) say(key) else key),
        unname(questions),
        list(list("lead_bars", bars),
             list("lead_trust", c(
                 .nl_say_few(say, effects$people - effects$dropped, "effects_few"),
                 if (lost > 0) say("effects_lost", lost),
                 if (length(unique(rows$variable[rows$kind == "people" & rows$with == ""])) > 1) say("effects_held", length(unique(rows$variable[rows$kind == "people" & rows$with == ""]))),
                 if (length(both) > 0) say("effects_tied", both[[1]]$variable_shown[1]),
                 if (whole) say("effects_composition"),
                 if (any(differ$kind == "people")) { if (nrow(differ) == 1) say("effects_not_cause_one") else say("effects_not_cause", nrow(differ)) }
                 else if (any(differ$kind == "change")) say("close_moments_topics", differ$from[1], differ$to[1]))))))
}

# ES: El gráfico de las diferencias: cuántos intervalos dejan fuera el cero, cuál está más lejos y cuál se conoce peor.
.nl_read_effects_plot <- function(say, rows, named) {
    out <- rows$lower > 0 | rows$upper < 0
    far <- rows[which.max(abs(rows$estimate)), ]
    width <- rows$upper - rows$lower
    wide <- rows[which.max(width), ]
    firm <- rows$adjusted <= 0.05
    of <- function(row) say("effects_point", named[row$score], say("quoted", row$variable_shown), row$contrast)
    c(.nl_join(say("effects_zero", sum(out), nrow(rows), sum(firm)),
               if (sum(out & !firm) > 0) say("effects_empty", sum(out & !firm))),
      .nl_join(say("effects_far", of(far), far$estimate),
               if (which.max(width) != which.max(abs(rows$estimate)) && max(width) > 1.3 * stats::median(width)) say("effects_wide", of(wide), max(width), stats::median(width))))
}

# The first findings about the variables, for the key findings.
# ES: Lo primero que se halló sobre las variables, para los hallazgos clave.
.nl_key_effects <- function(say, rows, named) {
    firm <- rows[rows$adjusted <= 0.05, ]
    if (nrow(firm) == 0)
        return(if (nrow(rows) == 1) say("key_no_effect_one") else say("key_no_effect", nrow(rows)))
    firm <- firm[order(firm$adjusted, -abs(firm$estimate)), ]
    vapply(seq_len(min(3, nrow(firm))), function(i) paste0(say("quoted", firm$variable_shown[i]), ": ", .nl_effect_told(say, firm[i, ], named)), "")
}

# The differences with their numbers, for the report of the user.
# ES: Las diferencias con sus números, para el informe del usuario.
.nl_report_effects <- function(say, rows, named) {
    firm <- rows[rows$adjusted <= 0.05, ]
    if (nrow(firm) == 0)
        return(if (nrow(rows) == 1) say("report_no_effect_one", .nl_p(rows$adjusted, say, FALSE))
               else say("report_no_effect", nrow(rows), .nl_p(min(rows$adjusted), say, FALSE)))
    firm <- firm[order(firm$question, firm$adjusted), ]
    told <- paste(vapply(seq_len(min(8, nrow(firm))), function(i) say(
        "report_effect", named[firm$score[i]], firm$variable_shown[i], firm$contrast[i], firm$estimate[i], firm$lower[i], firm$upper[i],
        .nl_p(firm$adjusted[i], say)), ""), collapse = "; ")
    if (nrow(rows) == 1) say("report_effects_one", told) else say("report_effects", nrow(firm), nrow(rows), told)
}

.nl_conclude_effects <- function(say, rows, named) {
    if (is.null(rows))
        return(NULL)
    firm <- rows[rows$adjusted <= 0.05, ]
    asked <- say("quoted", unique(rows$variable_shown))
    if (nrow(firm) == 0)
        return(say("close_no_effect", .nl_and(say, asked)))
    by <- lapply(split(firm, firm$question), function(x) say("close_effect_one", say("quoted", x$variable_shown[1]), .nl_some(say, named[unique(x$score)], 4)))
    silent <- setdiff(asked, say("quoted", unique(firm$variable_shown)))
    .nl_join(say("close_effects", paste(by, collapse = "; ")), if (length(silent) > 0) say("close_effects_silent", .nl_and(say, silent)))
}

# -----------------------------------------------------------------------------
# How the analysis of topics closes
# ES: Cómo cierra el análisis de temas
# -----------------------------------------------------------------------------
.nl_conclude_topics <- function(say, lang, found, people, effects, named) {
    order <- order(-found$table$percent)
    weak <- if (!is.null(found$steady)) which(found$steady < 5)
    alone <- which(found$table$share >= 50)
    c(.nl_join(say("close_topics", people, paste(say("topic_part", order, found$table$percent[order], found$first[order])[seq_len(min(8, found$k))], collapse = "; ")),
               if (people > 1 && length(alone) > 0) say("close_topics_alone", .nl_and(say, alone))),
      .nl_conclude_effects(say, effects$rows, named),
      .nl_join(
          if (!is.null(found$steady)) if (length(weak) == 0) say("close_topics_steady", mean(found$steady)) else say("close_topics_weak", .nl_and(say, weak)),
          .nl_say_few(say, people)))
}

.nl_report_topics <- function(say, found, effects, named) .nl_join(
    say("report_topics", found$k, paste(say("topic_part", seq_len(found$k), found$table$percent, found$first), collapse = "; ")),
    if (!is.null(found$steady)) say("report_steady", mean(found$steady), min(found$steady), max(found$steady)),
    if (!is.null(effects$rows)) .nl_report_effects(say, effects$rows, named))

# How the variables and the moments were tested.
# ES: Cómo se probaron las variables y los momentos.
.nl_method_effects <- function(say, o, effects, names) if (!is.null(effects$rows)) {
    kinds <- unique(effects$rows$kind)
    c(if ("people" %in% kinds) say("method_effects", .nl_and(say, say("quoted", names))),
      if (isTRUE(o$interaction) && any(nzchar(effects$rows$with))) say("method_cross", names[1]),
      if ("change" %in% kinds) say("method_change"),
      if ("change_by" %in% kinds) say("method_change_by"),
      say("method_effects_p", o$shuffles, o$seed, format(o$ciWidth)),
      if (effects$dropped > 0) say("method_dropped", effects$dropped))
}

.nl_method_topics <- function(say, o, found, effects, names, choice, numbers) c(
    if (isTRUE(o$cut)) say("method_cut", o$segmentSize),
    say("method_topics", found$k, as.character(utils::packageVersion("stm")), o$minSegments),
    if (choice) say("method_choice", min(numbers), max(numbers)),
    if (!is.null(found$steady)) say("method_steady", o$repeats),
    if (!is.null(effects$rows)) say("method_blind"),
    .nl_method_effects(say, o, effects, names))
