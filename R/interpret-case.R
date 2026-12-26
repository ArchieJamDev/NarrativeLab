# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# What the results of Single Case say, with the values of these sessions. The rules are the ones of R/interpret.R.
# ES: Lo que dicen los resultados de Caso único, con los valores de estas sesiones. Las reglas son las de R/interpret.R.
#
# Every function takes `case`: sessions, phases, effects, alike, design, direction, width, words, name (how the measure is called in a sentence), digits,
# measure; and, when they were asked for, regression, random and changed.
# ES: Todas reciben `case`: las sesiones, las fases, los efectos, el parecido entre sesiones, el diseño y cómo se llama la medida.
# -----------------------------------------------------------------------------

# Which way a comparison went, as a key: "up", "down" or "same" (it would be written as zero).
# ES: Hacia dónde fue una comparación: «same» si se escribiría como cero.
.nl_case_way <- function(difference, digits) ifelse(round(abs(difference), digits) == 0, "same", ifelse(difference > 0, "up", "down"))

# Is the change the one that was expected? NA when nothing was.
# ES: ¿Es el cambio el que se esperaba? NA si no se esperaba nada.
.nl_case_expected <- function(case) if (case$direction == "none") rep(NA, nrow(case$effects)) else .nl_case_way(case$effects$difference, case$digits) == case$direction

# -----------------------------------------------------------------------------
# .nl_read_evolution(): the plot of the evolution, person by person: level, range, how soon it changes and where the baseline was going.
# ES: El gráfico de la evolución, persona por persona: nivel, rango, si el cambio es inmediato y hacia dónde iba la línea base.
# -----------------------------------------------------------------------------
.nl_read_evolution <- function(say, case, most = 6) {
    show <- .nl_case_number(case)
    p <- case$phases
    e <- case$effects
    people <- unique(e$person)
    told <- vapply(utils::head(people, most), function(who) {
        mine <- p[p$person == who & p$n > 0, ]
        rows <- utils::head(e[e$person == who & e$na > 0 & e$nb > 0, ], 2)
        .nl_join(
            say("evo_phases", paste(say("evo_phase", mine$name, show(mine$mean), mine$n, show(mine$low), show(mine$high)), collapse = "; ")),
            unlist(lapply(seq_len(nrow(rows)), function(k) {
                row <- rows[k, ]
                a <- .nl_phase_values(case$sessions, p, row$i)$value
                b <- .nl_phase_values(case$sessions, p, row$j)$value
                up <- row$difference > 0
                outside <- if (up) sum(b > max(a)) else sum(b < min(a))
                way <- .nl_case_way(row$difference, case$digits)
                near <- mean(utils::head(b, 3)) - mean(utils::tail(a, 3))
                c(if (way == "same") say("evo_same", row$phase, row$base)
                  else say(if (up) "evo_above" else "evo_below", outside, length(b), row$phase, row$base),
                  if (way != "same" && length(a) >= 3 && length(b) >= 3)
                      say(if (near * row$difference > 0 && abs(near) >= 0.6 * abs(row$difference)) "evo_soon" else "evo_late", row$base, show(mean(utils::tail(a, 3))), row$phase, show(mean(utils::head(b, 3)))),
                  if (way != "same" && !is.na(row$steady) && abs(row$steady) >= 0.4)
                      say(if (row$steady * row$difference > 0) "evo_already" else "evo_against", row$base, say(if (row$steady > 0) "evo_up" else "evo_down")))
            })))
    }, "")
    names(told) <- utils::head(people, most)
    c(told, if (case$design$kind == "staggered") {
        way <- .nl_case_way(e$difference[!duplicated(e$person)], case$digits)
        main <- names(which.max(table(way[way != "same"])))
        if (length(main) > 0) say("evo_staggered", .nl_and(say, format(case$design$starts, trim = TRUE)), sum(way == main), length(way), say(paste0("evo_goes_", main)))
    }, if (length(people) > most) say("evo_more", length(people) - most))
}

# The plot of the sessions of each phase: where the clouds are apart, where they mix, and which phase varies most.
# ES: El gráfico de las sesiones de cada fase: dónde se separan las nubes, dónde se mezclan y qué fase varía más.
.nl_read_phases_plot <- function(say, case) {
    show <- .nl_case_number(case)
    e <- case$effects[!is.na(case$effects$nap), ]
    p <- case$phases
    p$label <- say("evo_of", p$name, p$person)
    wide <- p[!is.na(p$sd) & p$n >= 3, ]
    apart <- abs(2 * e$nap - 1)
    named <- function(k) say("case_pair", e$person[k], e$phase[k], e$base[k])
    c(if (nrow(e) > 0) .nl_join(
          if (nrow(e) == 1 || length(unique(round(apart, 3))) == 1) if (apart[1] > 0.999) say("strip_all_apart", .nl_and(say, vapply(seq_len(min(6, nrow(e))), named, ""))) else say("strip_one", .nl_and(say, vapply(seq_len(min(6, nrow(e))), named, "")), 100 * (1 + apart[1]) / 2)
          else say("strip_apart", named(which.max(apart)), 100 * (1 + max(apart)) / 2, named(which.min(apart)), 100 * (1 + min(apart)) / 2)),
      if (nrow(wide) > 1) {
          most <- which.max(wide$sd)
          least <- which.min(wide$sd)
          say("strip_wide", wide$label[most], show(wide$low[most]), show(wide$high[most]), wide$label[least], show(wide$low[least]), show(wide$high[least]))
      })
}

# -----------------------------------------------------------------------------
# .nl_read_case_change(): the size of the change, the overlap, how far to trust it, and what the design allows.
# ES: El tamaño del cambio, el solapamiento, cuánto fiarse y qué permite el diseño.
# -----------------------------------------------------------------------------
.nl_read_case_change <- function(say, lang, case) {
    show <- .nl_case_number(case)
    e <- case$effects
    p <- case$phases
    way <- .nl_case_way(e$difference, case$digits)
    known <- !is.na(e$difference)
    shown <- utils::head(which(known), 8)
    expected <- .nl_case_expected(case)
    said <- vapply(shown, function(k) paste0(
        if (way[k] == "same") say("change_same", e$person[k], e$phase[k], show(p$mean[e$j[k]]))
        else say(paste0("change_", way[k]), e$person[k], show(p$mean[e$i[k]]), e$base[k], show(p$mean[e$j[k]]), e$phase[k]),
        if (!is.na(e$percent[k]) && way[k] != "same") say("change_percent", abs(e$percent[k])), "."), "")
    nap <- which(!is.na(e$nap))
    side <- if (case$direction == "down") "down" else "up"
    # With no direction said, the side where most pairs go is the one told.
    # ES: Sin dirección dicha, se cuenta el lado al que va la mayoría de los pares.
    fell <- case$direction == "none" & !is.na(e$nap) & e$nap < 0.5
    overlap <- vapply(utils::head(nap, 8), function(k)
        say(if (fell[k]) "overlap_lower" else paste0("overlap_", side), e$person[k], 100 * (if (fell[k]) 1 - e$nap[k] else e$nap[k]), e$phase[k], e$base[k]), "")
    trend <- which(!is.na(e$tau) & !is.na(e$nap) & abs(2 * e$nap - 1) >= 0.5 & abs(e$tau) < 0.7 * abs(2 * e$nap - 1))
    alike <- case$alike[!is.na(case$alike)]
    fewest <- min(e$na, e$nb)
    already <- which(!is.na(e$steady) & abs(e$steady) >= 0.4 & e$steady * e$difference > 0)
    .nl_paragraphs(say,
        list("p_change", c(say("change_what", .nl_capital(case$name)), said, if (any(expected %in% FALSE)) say("change_not_expected", say(paste0("evo_", case$direction)), .nl_and(say, unique(e$person[expected %in% FALSE]))))),
        list("p_overlap", c(overlap, if (length(trend) > 0) say("overlap_trend", .nl_and(say, unique(e$person[trend])), e$tau[trend[1]]),
                            if (length(nap) > 0) { k <- nap[which.max(abs(e$nap[nap] - 0.5))]; say(if (abs(e$nap[k] - 0.5) >= 0.43) "overlap_large" else if (abs(e$nap[k] - 0.5) >= 0.16) "overlap_medium" else "overlap_small", e$nap[k]) }, if (any(fell)) say("overlap_zero_note"))),
        list("p_case_trust", c(
            if (fewest < 5) say("trust_few", as.integer(fewest)),
            if (length(alike) > 0) { k <- which.max(alike); say(if (alike[k] >= 0.2) "trust_alike" else "trust_not_alike", alike[k], names(alike)[k]) },
            if (length(already) > 0) say("trust_already", .nl_and(say, unique(e$person[already]))),
            if (case$measure == "category") { m <- stats::median(case$words[case$words > 0]); if (m < 250) say("trust_short", m, 100 / m) })),
        list("p_design", c(say(paste0("design_", case$design$kind), if (case$design$kind %in% c("several", "staggered")) case$design$people),
                           if (case$design$kind %in% c("one", "several")) say("design_what_else"))),
        list("lead_next", if (fewest < 5) say("next_more", as.integer(fewest)) else if (case$design$kind %in% c("one", "several")) say("next_replicate")
                          else if (is.null(case$corpus)) say("next_score") else say("next_words")))
}

# The regression: what happens at the start of the phase and in its slope, and which p to believe.
# ES: La regresión: qué pasa al empezar la fase y en su pendiente, y qué p creer.
.nl_read_regression <- function(say, case) {
    r <- case$regression
    show <- .nl_case_number(case)
    more <- function(x) formatC(x, digits = case$digits + 1L, format = "f")
    key <- unique(r[c("person", "base", "phase")])
    told <- vapply(seq_len(min(6, nrow(key))), function(k) {
        rows <- r[r$person == key$person[k] & r$base == key$base[k] & r$phase == key$phase[k], ]
        of <- function(term) rows[rows$term == term, ]
        level <- of("level")
        slope <- of("slope")
        trend <- of("trend")
        .nl_join(
            say(if (level$p <= 0.05) "reg_level" else "reg_no_level", key$phase[k], say(if (level$estimate >= 0) "reg_rises" else "reg_falls"), show(abs(level$estimate)),
                show(level$lower), show(level$upper), .nl_p(level$p, say)),
            if (slope$p <= 0.05) say("reg_slope", key$phase[k], more(trend$estimate + slope$estimate), more(trend$estimate), .nl_p(slope$p, say)) else say("reg_no_slope", .nl_p(slope$p, say)),
            if (trend$p <= 0.05) say("reg_trend", key$base[k], more(trend$estimate), .nl_p(trend$p, say)))
    }, "")
    names(told) <- if (anyDuplicated(key$person)) say("evo_of", key$phase, key$person)[seq_along(told)] else key$person[seq_along(told)]
    sessions <- min(vapply(split(case$sessions, case$sessions$person), function(x) sum(!is.na(x$value)), 0L)[unique(key$person)])
    c(told, .nl_join(say("reg_careful", as.integer(sessions)), if (nrow(key) > 1) say("reg_many", nrow(r))))
}

# The draws: how many give as much as what was seen, and whether the design could tell.
# ES: Los sorteos: cuántos dan tanto como lo que se vio, y si el diseño podía decirlo.
.nl_read_random <- function(say, case) {
    r <- case$random
    show <- .nl_case_number(case)
    many <- sum(r$times[r$values >= round(r$observed, 10)])
    middle <- stats::weighted.mean(r$values, r$times)
    c(say("rand_seen", show(r$observed), many, r$draws, .nl_p(r$p, say)),
      say(if (r$smallest > 0.05) "rand_blind" else if (r$p <= 0.05) "rand_clear" else "rand_unclear", .nl_p(r$smallest, say, FALSE)),
      say("rand_middle", show(middle)))
}

# The words that move: the ones that come in, the ones that leave, and in how many people.
# ES: Las palabras que se mueven: las que entran, las que salen y en cuántas personas.
.nl_read_case_words <- function(say, lang, case) {
    w <- case$changed
    up <- w[w$change > 0, ]
    down <- w[w$change < 0, ]
    down <- down[order(down$change), ]
    big <- w[which.max(abs(w$change)), ]
    gone <- w$term[w$after == 0]
    new <- w$term[w$before == 0]
    all <- w$term[w$people > 1 & w$same == w$people]
    quote <- function(x) .nl_enumerate(say("quoted", x), lang, 6L)
    c(.nl_join(if (nrow(up) > 0) say("moved_up", quote(up$term)), if (nrow(down) > 0) say("moved_down", quote(down$term))),
      .nl_join(say("moved_most", say("quoted", big$term), big$before, big$after),
               if (length(new) > 0) say("moved_new", quote(new)), if (length(gone) > 0) say("moved_gone", quote(gone))),
      .nl_join(if (max(w$people) > 1) if (length(all) > 0) say("moved_all", quote(all)) else say("moved_none"), say("moved_care")))
}

# -----------------------------------------------------------------------------
# How the analysis closes
# ES: Cómo cierra el análisis
# -----------------------------------------------------------------------------
.nl_conclude_case <- function(say, case) {
    show <- .nl_case_number(case)
    e <- case$effects[!is.na(case$effects$difference), ]
    p <- case$phases
    way <- .nl_case_way(e$difference, case$digits)
    # The first comparison of each person says where they went.
    # ES: La primera comparación de cada persona dice hacia dónde fue.
    first <- !duplicated(e$person)
    people <- sum(first)
    tally <- table(factor(way[first], c("up", "down", "same")))
    apart <- which(!is.na(e$nap) & abs(e$nap - 0.5) >= 0.43)
    level <- if (!is.null(case$regression)) case$regression[case$regression$term == "level", ]
    c(.nl_join(if (people == 1) say(paste0("close_one_", way[1]), .nl_capital(case$name), show(p$mean[e$i[1]]), e$base[1], show(p$mean[e$j[1]]), e$phase[1])
               else if (tally[["down"]] == people) say("close_all_down", .nl_capital(case$name), people)
               else if (tally[["up"]] == people) say("close_all_up", .nl_capital(case$name), people)
               else say("close_tally", .nl_capital(case$name), tally[["up"]], tally[["down"]], tally[["same"]], people),
               if (length(apart) > 0) if (nrow(e) == 1) say("close_apart_one") else say("close_apart", length(apart), nrow(e)) else if (any(!is.na(e$nap))) say("close_overlap")),
      .nl_join(if (!is.null(level)) if (nrow(level) == 1) say(if (level$p <= 0.05) "close_level_one" else "close_level_none_one", .nl_p(level$p, say)) else say("close_level", sum(level$p <= 0.05), nrow(level)),
               if (!is.null(case$random)) say(if (case$random$p <= 0.05) "close_random" else "close_random_none", .nl_p(case$random$p, say))),
      say(paste0("close_design_", case$design$kind)),
      .nl_join(if (min(e$na, e$nb) < 5) say("close_case_few", as.integer(min(e$na, e$nb))), if (case$measure != "score") say("close_language")))
}

.nl_report_case <- function(say, case) {
    show <- function(x) formatC(x, digits = max(2, case$digits), format = "f")
    e <- case$effects
    p <- case$phases
    rows <- utils::head(seq_len(nrow(e)), 6)
    .nl_join(
        say("report_case", .nl_capital(case$name), format(case$width)),
        vapply(rows, function(k) {
            i <- e$i[k]
            j <- e$j[k]
            phase <- function(at) say("report_case_phase", p$name[at], show(p$mean[at]), if (is.na(p$sd[at])) "\u2013" else show(p$sd[at]), p$n[at])
            ci <- function(name) if (is.na(e[[paste0(name, "_lower")]][k])) "" else paste0(" ", say("report_case_ci", e[[paste0(name, "_lower")]][k], e[[paste0(name, "_upper")]][k]))
            level <- if (!is.null(case$regression)) with(case$regression, case$regression[term == "level" & person == e$person[k] & base == e$base[k] & phase == e$phase[k], ])
            paste0(paste(c(say("report_case_row", e$person[k], phase(i), phase(j)),
                    if (!is.na(e$nap[k])) say("report_case_nap", e$nap[k], ci("nap")),
                    if (!is.na(e$tau[k])) say("report_case_tau", e$tau[k], ci("tau")),
                    if (!is.na(e$percent[k])) say("report_case_percent", e$percent[k], if (is.na(e$percent_lower[k])) "" else paste0(" ", say("report_case_ci1", e$percent_lower[k], e$percent_upper[k]))),
                    if (NROW(level) == 1) say("report_case_level", show(level$estimate), show(level$lower), show(level$upper), .nl_p(level$p, say))), collapse = "; "), ".")
        }, ""),
        if (!is.null(case$random)) say("report_case_random", show(case$random$observed), format(case$random$arrangements, big.mark = "", scientific = FALSE), .nl_p(case$random$p, say)))
}

.nl_method_case <- function(say, lang, o, case, found) {
    version <- function(pkg) as.character(utils::packageVersion(pkg))
    people <- length(unique(case$sessions$person))
    names <- unique(case$phases$phase)
    what <- c(
        if (people == 1) say("method_case_one", nrow(case$sessions), .nl_and(say, names)) else say("method_case_design", people, nrow(case$sessions), .nl_and(say, names)),
        say(paste0("method_kind_", case$design$kind)),
        switch(o$measure,
            category = c(say("method_case_category", case$name, .nl_enumerate(say("quoted", found$entries$entry), lang, 40L)), if (isTRUE(o$skipDenied)) say("method_denied_apart", 3L)),
            words = say("method_case_words"), mattr = say("method_case_mattr", o$window), say("method_case_score", case$name)),
        if (isTRUE(o$showEffects)) say("method_case_effects", version("SingleCaseES"), format(o$ciWidth)),
        if (o$direction != "none") say(paste0("method_case_", o$direction)),
        if (!is.null(case$regression)) say(if (isTRUE(o$autocorrelation)) "method_case_ar" else "method_case_ols", version("scan")),
        if (!is.null(case$random)) say(if (case$random$exact) "method_case_exact" else "method_case_drawn", as.integer(o$minPhase), case$random$draws),
        if (!is.null(case$changed)) say("method_case_moved"))
    if (is.null(case$corpus))
        paste(c(what, say("method_versions", version("NarrativeLab"), R.version.string)), collapse = " ")
    else .nl_method(say, lang, .nl_case_corpus(o), case$corpus, what)
}
