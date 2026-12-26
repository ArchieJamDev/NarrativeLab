# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# The categories of a dictionary put into words. What is said of the variables and the words is in R/interpret-topics.R.
# ES: Las categorías de un diccionario puestas en palabras. Lo que se dice de las variables y las palabras está en R/interpret-topics.R.
#
# found, in all of them - what the analysis counted: names, sign, titles (with the balance), entries, hits, used, scores, balance, table
#   (.nl_dictionary_table()), times, coverage (.nl_dictionary_coverage()), words.
# ES: found, en todas: lo que contó el análisis.
# -----------------------------------------------------------------------------

# From where a part is taken as large: one word that leads a category, one person who holds it, uses that are denied; and the uses from which a
#   category can be read.
# ES: Desde dónde una parte se da por grande: la palabra que manda en una categoría, la persona que la concentra y los usos negados; y los usos
#   desde los que se puede leer una categoría.
.nl_dic_limits <- c(leader = 50, person = 50, denied = 20, uses = 10)

.nl_read_categories <- function(say, lang, found, words, people, persons, named, negation) {
    t <- found$table
    total <- length(unique(people))
    order <- order(-t$percent)
    big <- order[1]
    said <- t$times > 0
    small <- utils::tail(order[said[order]], 1)
    denied <- sum(found$hits$negated)
    one <- function(k) {
        uses <- found$hits[found$used & found$hits$class == k, ]
        terms <- found$words$term[found$words$class == k]
        silent <- found$entries$entry[found$entries$class == k & found$times == 0]
        by <- tabulate(people[uses$doc], max(people))
        c(if (t$times[k] == 1) say("dic_uses_one", t$percent[k]) else say("dic_uses", t$percent[k], t$times[k]),
          if (total > 1) if (t$people[k] == total) say("dic_everyone", total) else say("dic_people", t$people[k], total),
          if (t$times[k] > 1) if (t$top_share[k] >= .nl_dic_limits[["leader"]] && length(terms) > 1) say("dic_leader", terms[1], t$top_share[k])
              else if (length(terms) == 1) say("dic_only", terms[1])
              else say("dic_shared", .nl_enumerate(say("quoted", terms), lang, 4L)),
          if (total > 2 && t$times[k] >= 4 && max(by) >= t$times[k] * .nl_dic_limits[["person"]] / 100)
              say("dic_one_person", persons[which.max(by)], 100 * max(by) / t$times[k]),
          if (length(silent) > 0 && t$found[k] > 0) { quoted <- .nl_enumerate(say("quoted", silent), lang, 4L)
              if (length(silent) == 1) say("dic_silent_one", t$wrote[k], quoted) else say("dic_silent", length(silent), t$wrote[k], quoted) })
    }
    share_denied <- 100 * t$negated / pmax(1, t$negated + if (negation == "count") t$times - t$negated else t$times)
    most_denied <- which.max(share_denied)
    middle <- stats::median(words)
    missing <- utils::head(found$coverage$missing$term[found$coverage$missing$people > 1 | total == 1], 8)
    weak <- which(said & t$times < .nl_dic_limits[["uses"]])
    b <- found$balance[!is.na(found$balance)]
    do.call(.nl_paragraphs, c(
        list(function(key) if (is.numeric(key)) found$names[key] else say(key)),
        list(list("lead_found", c(
            say("dic_total", sum(found$coverage$rows$known[1]), sum(words)),
            if (sum(said) > 1) say("dic_range", named[big], t$percent[big], named[small], t$percent[small])))),
        lapply(utils::head(order[said[order]], 10), function(k) list(k, one(k))),
        list(
            if (!is.null(found$balance)) list("lead_balance", c(
                if (length(b) == 1) say(if (b >= 0) "dic_balance_one_up" else "dic_balance_one_down", abs(b))
                else say("dic_balance", mean(b), sum(b > 0), sum(b < 0), sum(b == 0)))) else list("lead_balance", NULL),
            list("lead_denied", if (denied > 0) c(
                say("dic_denied", denied, nrow(found$hits), 100 * denied / nrow(found$hits)),
                say(paste0("dic_denied_", negation)),
                if (max(share_denied) >= .nl_dic_limits[["denied"]] && t$negated[most_denied] > 1)
                    say("dic_denied_most", named[most_denied], share_denied[most_denied])) else say("dic_denied_none")),
            list("lead_coverage", c(
                say("dic_coverage", found$coverage$rows$percent[1], found$coverage$rows$percent[2]),
                if (length(words) > 1) say("dic_coverage_range", min(found$coverage$each, na.rm = TRUE), max(found$coverage$each, na.rm = TRUE)),
                if (length(missing) > 0) say("dic_candidates", .nl_enumerate(say("quoted", missing), lang, 8L)))),
            list("lead_trust", c(
                if (middle < 200) say("dic_step", middle, 100 / middle),
                if (length(weak) > 0) say("dic_weak", .nl_and(say, named[weak]), as.integer(.nl_dic_limits[["uses"]])),
                if (middle >= 200 && length(weak) == 0) say("dic_firm", middle))),
            list("lead_next", say("dic_next", named[big])))))
}

# The points of each category: where the groups differ most, how much the texts differ inside a group, and who never uses it.
# ES: Los puntos de cada categoría: dónde se separan más los grupos, cuánto difieren los textos dentro de un grupo y quién no la usa nunca.
.nl_read_profile <- function(say, state, named) {
    k <- length(state$names)
    n <- length(state$rows)
    zero <- vapply(seq_len(k), function(i) mean(state$points$value[state$points$class == i] == 0), 0)
    own <- if (length(named) > 1 && !is.na(match(say("dic_balance_named"), named))) seq_len(k - 1) else seq_len(k)
    empty <- own[which.max(zero[own])]
    texts <- sum(state$points$class == 1)
    if (n == 1) {
        means <- state$means$value
        spread <- vapply(own, function(i) stats::sd(state$points$value[state$points$class == i]), 0)
        return(c(say("profile_one", named[own[which.max(means[own])]], max(means[own])),
                 .nl_join(if (texts > 2) say("profile_spread", named[own[which.max(spread)]], min(state$points$value[state$points$class == own[which.max(spread)]]),
                                             max(state$points$value[state$points$class == own[which.max(spread)]])),
                          if (texts > 2 && zero[empty] >= 0.2) say("profile_zero", named[empty], 100 * zero[empty]))))
    }
    m <- matrix(state$means$value, n)
    # The distance between the groups, against how much the texts differ inside them.
    # ES: La distancia entre los grupos, frente a lo que difieren los textos dentro de ellos.
    inside <- vapply(seq_len(k), function(i) {
        d <- state$points[state$points$class == i, ]
        sqrt(sum((d$value - stats::ave(d$value, d$row))^2) / max(1, nrow(d) - n))
    }, 0)
    gap <- apply(m, 2, function(x) max(x) - min(x))
    far <- which.max(gap / pmax(inside, 1e-9))
    near <- which.min(gap / pmax(inside, 1e-9))
    groups <- say("quoted", state$rows)
    top <- vapply(seq_len(n), function(i) own[which.max(m[i, own])], 0L)
    c(if (length(unique(top)) == 1) say("profile_same_top", named[top[1]], n) else say("profile_tops", paste(say("profile_top", groups, named[top], m[cbind(seq_len(n), top)]), collapse = "; ")),
      say("profile_far", .nl_capital(named[far]), m[which.max(m[, far]), far], groups[which.max(m[, far])], m[which.min(m[, far]), far], groups[which.min(m[, far])]),
      .nl_join(say(if (gap[far] >= inside[far]) "profile_apart" else "profile_mixed", gap[far], inside[far]),
               if (k > 1) say("profile_near", .nl_capital(named[near]), gap[near]),
               if (zero[empty] >= 0.2) say("profile_zero", named[empty], 100 * zero[empty])),
      say("profile_test"))
}

# The way of each line from the first part to the last one, and what was tested. within - .nl_within(), with means and parts.
# ES: El recorrido de cada línea de la primera parte a la última, y lo que se probó.
.nl_read_trajectory <- function(say, within, named) {
    rows <- within$rows
    told <- function(row, test = TRUE, start = FALSE) paste0(
        say(if (row$estimate >= 0) "path_up" else "path_down", if (start) .nl_capital(named[row$class]) else named[row$class], row$start, row$end, abs(row$estimate)),
        if (test) paste0(" ", say("effect_interval", if (row$estimate >= 0) row$lower else -row$upper, if (row$estimate >= 0) row$upper else -row$lower, .nl_p(row$adjusted, say))) else ".")
    big <- rows[which.max(abs(rows$estimate)), ]
    whole <- stats::aggregate(value ~ class + part, within$means, mean)
    # The highest part of the category that goes up and down most without being at an end.
    # ES: La parte más alta de la categoría cuyo máximo no está en un extremo.
    peak <- do.call(rbind, lapply(split(whole, whole$class), function(d) {
        at <- which.max(d$value)
        data.frame(class = d$class[1], at = at, over = d$value[at] - max(d$value[c(1, nrow(d))]), value = d$value[at])
    }))
    top <- peak[which.max(peak$over), ]
    middle <- if (top$over > 0.15 * top$value && top$over > 0) say("path_peak", named[top$class], top$at, within$parts, top$value)
    levels <- if (nlevels(within$means$level) > 1) {
        ends <- within$means[within$means$part %in% c(1, within$parts), ]
        way <- stats::xtabs(value * ifelse(part == 1, -1, 1) ~ class + level, ends)
        differ <- apply(way, 1, function(x) max(x) - min(x))
        i <- which.max(differ)
        j <- order(way[i, ])
        g <- say("quoted", colnames(way))
        say(if (way[i, j[1]] < 0 && way[i, utils::tail(j, 1)] > 0) "path_cross" else "path_groups", named[i], g[utils::tail(j, 1)], way[i, utils::tail(j, 1)], g[j[1]], way[i, j[1]])
    }
    # Whether the groups change differently.
    # ES: Si los grupos cambian de manera distinta.
    if (!is.null(within$groups)) {
        clear <- within$groups[within$groups$adjusted <= 0.05, ]
        levels <- .nl_join(levels, if (nrow(clear) == 0) say("path_groups_none") else {
            far <- clear[which.max(abs(clear$estimate)), ]
            say("path_groups_differ", .nl_and(say, named[unique(clear$score)]), named[far$score], far$estimate,
                say("quoted", far$level), say("quoted", far$base), far$lower, far$upper, .nl_p(far$adjusted, say))
        })
    }
    if (anyNA(rows$p))
        return(c(say("path_only", told(big, FALSE)), .nl_join(middle, levels), say("within_caution")))
    firm <- rows[rows$adjusted <= 0.05, ]
    firm <- firm[order(-abs(firm$estimate)), ]
    c(if (nrow(firm) == 0) .nl_join(say("within_none"), told(big))
      else .nl_join(vapply(seq_len(min(5, nrow(firm))), function(i) told(firm[i, ], start = TRUE), ""),
                    if (nrow(firm) < nrow(rows)) say("within_flat", .nl_and(say, named[setdiff(rows$class, firm$class)]))),
      .nl_join(middle, levels),
      .nl_join(if (nrow(firm) > 0) say("within_caution"), .nl_say_few(say, within$people, "effects_few")))
}

# -----------------------------------------------------------------------------
# How the analysis closes
# ES: Cómo cierra el análisis
# -----------------------------------------------------------------------------
.nl_conclude_categories <- function(say, lang, found, words, people, effects, within, named) {
    t <- found$table
    order <- order(-t$percent)
    order <- order[t$times[order] > 0]
    moved <- if (!is.null(within) && !anyNA(within$rows$p)) within$rows[within$rows$adjusted <= 0.05, ]
    b <- if (!is.null(found$balance)) mean(found$balance, na.rm = TRUE)
    c(.nl_join(say("close_categories", people, paste(say("close_cat_part", named[order], t$percent[order]), collapse = "; ")),
               if (!is.null(b)) say(if (b > 0) "close_balance_up" else if (b < 0) "close_balance_down" else "close_balance_even", abs(b))),
      .nl_conclude_effects(say, effects$rows, named),
      if (!is.null(moved)) if (nrow(moved) == 0) say("close_within_none") else {
          up <- moved$class[moved$estimate > 0]
          down <- moved$class[moved$estimate < 0]
          .nl_join(if (length(up) > 0) say("close_path_up", .nl_and(say, named[up])), if (length(down) > 0) say("close_path_down", .nl_and(say, named[down])))
      },
      if (!is.null(within$groups)) if (any(within$groups$adjusted <= 0.05)) say("close_path_groups", .nl_and(say, named[unique(within$groups$score[within$groups$adjusted <= 0.05])]))
          else say("close_path_groups_none"),
      .nl_join(say("close_dictionary", found$coverage$rows$percent[2]), .nl_say_few(say, people), if (stats::median(words) < 100) say("close_cat_short", stats::median(words))))
}

.nl_report_categories <- function(say, found, effects, within, named) {
    t <- found$table[order(-found$table$percent), ]
    .nl_join(
        say("report_categories", paste(say("report_category", named[t$class], t$percent, t$times, t$people), collapse = "; ")),
        say("report_coverage", found$coverage$rows$percent[1], found$coverage$rows$percent[2], sum(found$hits$negated), nrow(found$hits)),
        if (!is.null(effects$rows)) .nl_report_effects(say, effects$rows, named),
        if (!is.null(within) && !anyNA(within$rows$p)) say("report_path", paste(vapply(seq_len(min(8, nrow(within$rows))), function(i) with(within$rows[i, ], say(
            "report_path_one", named[class], .nl_no_minus_zero(estimate), .nl_no_minus_zero(lower), .nl_no_minus_zero(upper), .nl_p(adjusted, say))), ""), collapse = "; ")),
        if (!is.null(within$groups)) {
            clear <- within$groups[within$groups$adjusted <= 0.05, ]
            if (nrow(clear) == 0) say("report_path_groups_none", .nl_p(min(within$groups$adjusted), say, FALSE))
            else say("report_path_groups", paste(vapply(seq_len(min(8, nrow(clear))), function(i) with(clear[i, ], say(
                "report_path_group", named[score], level, base, estimate, lower, upper, .nl_p(adjusted, say))), ""), collapse = "; "))
        })
}

.nl_method_categories <- function(say, o, found, effects, within, names, named = say("quoted", found$names)) c(
    say("method_dictionary", nrow(found$entries), paste(say("method_dic_category", named, found$table$wrote), collapse = ", ")),
    if (isTRUE(o$ignoreAccents)) say("method_no_accents"),
    if (o$negation == "count") say("method_denied_count") else say(paste0("method_denied_", o$negation), as.integer(o$negationWindow)),
    say("method_rate"),
    if (!is.null(found$balance)) say("method_balance", .nl_and(say, named[found$sign > 0]), .nl_and(say, named[found$sign < 0])),
    .nl_method_effects(say, o, effects, names),
    if (!is.null(within)) say("method_path"),
    if (!is.null(within) && !anyNA(within$rows$p)) say("method_path_test", o$shuffles, format(o$ciWidth)),
    if (!is.null(within$groups)) say("method_path_groups"))
