# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# The guided constructs put into words. What is said of the variables, the bars and the words is in R/interpret-topics.R.
# ES: Los constructos guiados puestos en palabras. Lo que se dice de las variables, las barras y las palabras está en
# R/interpret-topics.R.
#
# found, in all of them - the constructs of the analysis: m (constructs), k (with the free topics), names, table (.nl_construct_table()),
#   seeds (.nl_seed_table()), words (with `kind`), steady, low, scores, size.
# ES: found, en todas: los constructos del análisis: m (constructos), k (con los temas libres), names, table, seeds, words, steady,
# low, scores, size.
# -----------------------------------------------------------------------------

# From where a correlation is taken as enough: the stability and the agreement with the seeds.
# ES: Desde dónde se da por suficiente una correlación: la estabilidad y el acuerdo con las semillas.
.nl_firm_r <- c(steady = 0.8, half = 0.6, direct = 0.5, lost = 0.2)

# The constructs that can be used and the ones that need caution.
# ES: Los constructos que se pueden usar y los que piden cautela.
.nl_construct_firm <- function(found) {
    direct <- found$table$direct[seq_len(found$m)]
    ok <- !is.na(direct) & direct >= .nl_firm_r[["direct"]]
    if (!is.null(found$steady)) ok & found$steady >= .nl_firm_r[["steady"]] else ok
}

.nl_read_constructs_found <- function(say, lang, found, persons, named) {
    t <- found$table
    mine <- seq_len(found$m)
    big <- which.max(t$percent[mine])
    small <- which.min(t$percent[mine])
    spoken <- sum(!is.na(found$scores[, 1]))
    rest <- if (found$k > found$m) sum(t$percent[-mine])
    one <- function(k) {
        seeds <- found$seeds[found$seeds$class == k, ]
        words <- found$words[found$words$class == k, ]
        none <- seeds$seed[seeds$words == 0]
        top <- seeds[which.max(seeds$times), ]
        added <- words$term[words$kind == "model"]
        c(say("con_room", t$percent[k]),
          if (length(none) == nrow(seeds)) say("con_no_seeds")
          else c(if (length(none) == 0) say("con_all_seeds", nrow(seeds))
                 else say("con_some_seeds", nrow(seeds), nrow(seeds) - length(none), .nl_enumerate(say("quoted", none), lang, 5L)),
                 if (length(persons) > 1) if (t$people[k] == length(persons)) say("con_people_all", length(persons), top$seed, top$times)
                                          else say("con_people", t$people[k], length(persons), top$seed, top$times),
                 if (nrow(seeds) > 2 && top$times >= 0.6 * sum(seeds$times)) say("con_leader", 100 * top$times / sum(seeds$times)),
                 if (length(added) > 0) say(if (length(added) == 1) "con_added_one" else "con_added", .nl_enumerate(say("quoted", added), lang, 5L)) else say("con_only_seeds"),
                 if (!is.na(t$direct[k])) say(if (t$direct[k] >= .nl_firm_r[["direct"]]) "con_follows" else if (t$direct[k] >= .nl_firm_r[["lost"]]) "con_follows_half"
                                              else "con_follows_not", t$direct[k])),
          if (length(persons) > 1 && t$share[k] >= 50) say("con_one_person", persons[t$who[k]], t$share[k]),
          if (!is.null(found$steady)) {
              if (found$steady[k] >= .nl_firm_r[["steady"]]) say("con_steady", found$steady[k])
              else say(if (found$steady[k] >= .nl_firm_r[["half"]]) "con_steady_half" else "con_steady_not", found$steady[k], found$low[k])
          })
    }
    shown <- utils::head(mine[order(-t$percent[mine])], 10)
    firm <- .nl_construct_firm(found)
    known <- !is.null(found$steady)
    do.call(.nl_paragraphs, c(
        list(function(key) if (is.numeric(key)) found$names[key] else say(key)),
        list(list("lead_found", c(
            if (found$m == 1) say("con_size_one", named[1], t$percent[1], spoken)
            else say("con_sizes", sum(t$percent[mine]), spoken, named[big], t$percent[big], named[small], t$percent[small]),
            if (is.null(rest)) say("con_no_rest") else say("con_rest", rest)))),
        lapply(shown, function(k) list(k, one(k))),
        list(list("lead_trust", c(
                 if (!known) say("con_no_repeats")
                 else if (any(firm)) say("con_trust", .nl_and(say, named[mine][firm])) else say("con_trust_none"),
                 if (known && any(firm) && !all(firm)) say("con_doubt", .nl_and(say, named[mine][!firm])))),
             list("lead_next", if (all(firm)) say("con_next_read", named[big]) else say("con_next_seeds", named[which(!firm)[1]])))))
}

# The bars of the words: how many are of the seeds, and where the model added most.
# ES: Las barras de las palabras: cuántas son de las semillas y dónde añadió más el modelo.
.nl_read_construct_words <- function(say, lang, found, named) {
    w <- found$words[found$words$class <= found$m, ]
    added <- vapply(seq_len(found$m), function(k) sum(w$kind[w$class == k] == "model"), 0L)
    size <- vapply(seq_len(found$m), function(k) sum(w$class == k), 0L)
    other <- which(vapply(seq_len(found$m), function(k) w$kind[w$class == k][1] == "model", TRUE))
    c(.nl_read_topic_words(say, lang, found$words, named),
      .nl_join(say("con_bars_seeds", nrow(w), sum(w$kind == "seed")),
               if (max(added) > 0 && (found$m == 1 || min(added) < max(added))) say("con_bars_added", named[which.max(added)], max(added), size[which.max(added)]),
               if (length(other) > 0) say("con_bars_first", .nl_and(say, named[other]))))
}

# The changes from the start to the end of the texts. within - .nl_within().
# ES: Los cambios del principio al final de los textos.
.nl_read_within <- function(say, within, named) {
    rows <- within$rows
    told <- function(row, test = TRUE) paste0(
        say(if (row$estimate >= 0) "within_up" else "within_down", .nl_capital(named[row$class]), row$start, row$end, abs(row$estimate)),
        if (test) paste0(" ", say("effect_interval", if (row$estimate >= 0) row$lower else -row$upper, if (row$estimate >= 0) row$upper else -row$lower, .nl_p(row$adjusted, say))))
    big <- rows[which.max(abs(rows$estimate)), ]
    turn <- function(up) {
        far <- if (up) rows$middle - pmax(rows$start, rows$end) else pmin(rows$start, rows$end) - rows$middle
        if (max(far) >= 3) say(if (up) "within_peak" else "within_valley", named[which.max(far)], rows$middle[which.max(far)])
    }
    if (anyNA(rows$p))
        return(c(say("within_only", told(big, FALSE)), .nl_join(turn(TRUE), turn(FALSE)), say("within_caution")))
    firm <- rows[rows$adjusted <= 0.05, ]
    firm <- firm[order(-abs(firm$estimate)), ]
    c(if (nrow(firm) == 0) .nl_join(say("within_none"), told(big))
      else .nl_join(vapply(seq_len(min(5, nrow(firm))), function(i) told(firm[i, ]), ""),
                    if (nrow(firm) < nrow(rows)) say("within_flat", .nl_and(say, named[setdiff(rows$class, firm$class)]))),
      .nl_join(turn(TRUE), turn(FALSE)),
      .nl_join(if (nrow(firm) > 0) say("within_caution"), .nl_say_few(say, within$people, "effects_few")))
}

# -----------------------------------------------------------------------------
# How the analysis closes
# ES: Cómo cierra el análisis
# -----------------------------------------------------------------------------
.nl_conclude_constructs <- function(say, found, people, effects, within, named) {
    order <- order(-found$table$percent[seq_len(found$m)])
    firm <- .nl_construct_firm(found)
    moved <- if (!is.null(within) && !anyNA(within$rows$p)) within$rows$class[within$rows$adjusted <= 0.05]
    c(if (found$m == 1) say("close_construct_one", people, named[1], found$table$percent[1])
      else say("close_constructs", people, paste(say("close_con_part", named[order], found$table$percent[order]), collapse = "; ")),
      .nl_conclude_effects(say, effects$rows, named),
      if (!is.null(moved)) if (length(moved) > 0) say("close_within", .nl_and(say, named[moved])) else say("close_within_none"),
      .nl_join(if (any(!firm)) say("close_con_weak", .nl_and(say, named[seq_len(found$m)][!firm]))
               else if (is.null(found$steady)) say("con_no_repeats") else say("close_con_firm"),
               .nl_say_few(say, people)))
}

.nl_report_constructs <- function(say, o, found, effects, within, named) {
    t <- found$table[seq_len(found$m), ]
    .nl_join(
        say("report_constructs", paste(say("report_construct", named[t$class], t$percent, t$seeds, t$wrote), collapse = "; ")),
        if (!is.null(found$steady) && !anyNA(t$direct)) if (found$m == 1) say("report_con_steady_one", o$repeats, found$steady, t$direct)
        else say("report_con_steady", o$repeats, min(found$steady), max(found$steady), min(t$direct), max(t$direct)),
        if (!is.null(effects$rows)) .nl_report_effects(say, effects$rows, named),
        if (!is.null(within) && !anyNA(within$rows$p)) say("report_within", paste(vapply(seq_len(min(8, found$m)), function(i) with(within$rows[i, ], say(
            "report_within_one", named[class], estimate, lower, upper, .nl_p(adjusted, say))), ""), collapse = "; ")))
}

.nl_method_constructs <- function(say, o, found, seeds, effects, within, names) c(
    if (isTRUE(o$cut)) say("method_cut", o$segmentSize),
    say("method_constructs", as.character(utils::packageVersion("seededlda")), format(o$seedWeight), as.integer(o$residual),
        paste(say("method_con_seeds", names(seeds), vapply(seeds, paste, "", collapse = ", ")), collapse = "; ")),
    say("method_least", o$minSegments),
    if (isTRUE(o$cut) && isTRUE(o$sequential)) say("method_sequential", format(o$carry)),
    if (!is.null(found$steady)) say("method_runs", o$repeats + 1L, as.integer(found$used)) else say("method_run", as.integer(found$used)),
    if (!is.null(effects$rows)) say("method_blind"),
    .nl_method_effects(say, o, effects, names),
    if (!is.null(within) && !anyNA(within$rows$p)) say("method_within", o$shuffles))
