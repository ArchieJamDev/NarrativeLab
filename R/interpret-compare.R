# -----------------------------------------------------------------------------
# NarrativeLab
# A jamovi module for the quantitative analysis of texts as a research
# strategy.
#
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
#

# -----------------------------------------------------------------------------
# Interpretation of Compare Groups.
# ES: Interpretación de Comparar grupos.
#
# The rules are the ones of R/interpret.R: every sentence carries a value or is written because the data call
# for it. Each paragraph has a name, which opens it in bold: what was found, what each side says, how far it can
# be trusted, what they share and what to do next.
# ES: Las reglas son las de R/interpret.R: cada frase lleva un valor o se escribe porque los datos la piden. Cada
# párrafo tiene un nombre, que lo abre en negrita: qué se encontró, qué dice cada lado, cuánto fiarse, qué
# comparten y qué hacer después.
# -----------------------------------------------------------------------------

# Paragraphs with their names, without the empty ones: list(key of the name, sentences) -> named vector.
# ES: Los párrafos con sus nombres, sin los vacíos.
.nl_paragraphs <- function(say, ...) {
    parts <- Filter(function(part) length(part[[2]]) > 0, list(...))
    stats::setNames(vapply(parts, function(part) paste(part[[2]], collapse = " "), ""),
                    vapply(parts, function(part) say(part[[1]]), ""))
}

# -----------------------------------------------------------------------------
# .nl_read_words()
#
# Input: words - $words of .nl_compare(); sides - the names of the two sides, first the one that a positive
#   difference favours (NULL with more than two groups: each one against the rest); size - data frame with the
#   people of the two sides of each contrast (contrast, a, b); adjust; portraits - .nl_portraits(); alike -
#   .nl_alike(); lengths - the median of words of each group, with its name; change - function(term) with the
#   people in whom the word goes up, down and stays, or NULL.
# ES: Las palabras que difieren: cuántas, qué dice cada lado y en cuántas personas, qué palabras van juntas,
# cuáles son firmes y cuáles de unos pocos, qué comparten y, si no difiere ninguna, qué habría podido pasar
# inadvertido.
# -----------------------------------------------------------------------------
.nl_read_words <- function(say, lang, words, sides, size, adjust, portraits, alike = character(), lengths = NULL, change = NULL) {
    if (nrow(words) == 0)
        return(NULL)
    words <- words[order(words$adjusted, words$p, -abs(words$ratio)), ]
    differ <- words[words$adjusted <= 0.05, ]
    alike <- setdiff(alike, differ$term)
    total <- length(unique(words$term))
    describe <- function(row) .nl_describe_word(say, row, sides, size, change)
    raw <- say("uncorrected", sum(words$p <= 0.05), nrow(words), 0.05 * nrow(words))
    trust <- c(.nl_say_precision(say, words), .nl_say_lengths(say, lengths), .nl_only_g2(say, words, adjust))
    shared <- if (length(alike) > 1) say("alike", length(alike), total, .nl_enumerate(alike, lang, 8L))
        else if (length(alike) == 1) say("alike_one", total, alike) else say("alike_none", total)
    if (nrow(differ) == 0) {
        near <- words[!duplicated(words$term), ]
        return(.nl_paragraphs(say,
            list("lead_found", c(say("none_differs", total), if (adjust != "none") raw,
                                 say(if (adjust == "none") "closest_none" else "closest", .nl_p(near$adjusted[1], say, FALSE)),
                                 describe(near[1, ]))),
            list("lead_trust", trust),
            list("lead_shared", shared),
            list("lead_next", say("next_none", .nl_and(say, say("quoted", utils::head(near$term, 3)))))))
    }
    parts <- c(
        list(list("lead_found", c(.nl_say_found(say, words, differ, sides, portraits), if (adjust == "none") raw,
                                  if (adjust == "bh" && nrow(differ) >= 20) say("may_be_false", 0.05 * nrow(differ))))),
        # The groups with more words of their own first; the table holds the rest.
        # ES: Primero los grupos con más palabras propias; la tabla tiene los demás.
        lapply(utils::head(if (is.null(sides)) portraits[order(-vapply(portraits, function(x) nrow(x$more), 0))]
                           else portraits[match(sides, vapply(portraits, `[[`, "", "name"))], 8),
               function(x) list(x$name, .nl_say_portrait(say, lang, x, describe, if (is.null(sides)) 1 else 2))),
        list(list("lead_trust", c(.nl_say_firmness(say, lang, differ, size), trust)),
             list("lead_shared", shared),
             list("lead_next", say("look_differ", differ$term[1], .nl_side(say, differ[1, ], sides, TRUE),
                                   .nl_side(say, differ[1, ], sides, FALSE)))))
    names <- vapply(portraits, `[[`, "", "name")
    do.call(.nl_paragraphs, c(list(function(key) if (key %in% names) say("lead_side", key) else say(key)), parts))
}

# The name of the first or the second side of a row.
# ES: El nombre del primer o del segundo lado de una fila.
.nl_side <- function(say, row, sides, first)
    if (is.null(sides) && !first) say("the_rest") else say("quoted", if (is.null(sides)) row$contrast else sides[2 - first])

# One word, told from the side that says it more.
# ES: Una palabra, contada desde el lado que más la dice.
.nl_describe_word <- function(say, row, sides, size, change = NULL) {
    people <- size[match(row$contrast, size$contrast), ]
    up <- row$ratio >= 0
    rate <- c(row$rate_a, row$rate_b)
    users <- as.integer(c(row$people_a, row$people_b))
    all <- as.integer(c(people$a, people$b))
    ends <- c(row$lower, row$upper)
    if (!up) {
        rate <- rev(rate)
        users <- rev(users)
        all <- rev(all)
        ends <- -rev(ends)
    }
    high <- .nl_side(say, row, sides, up)
    low <- .nl_side(say, row, sides, !up)
    .nl_join(
        if (rate[2] == 0) say("only_in", row$term, high, low, rate[1], users[1], all[1])
        else say("more_in", row$term, 2^abs(row$ratio), high, low, rate[1], rate[2], users[1], all[1], users[2], all[2]),
        if (rate[2] > 0 && !anyNA(ends))
            if (ends[1] > 0) say("between", 2^ends[1], 2^ends[2]) else say("includes_none", 2^-ends[1], 2^ends[2]),
        if (!is.null(change)) {
            n <- change(row$term)
            say("by_person", n[1], n[2], n[3])
        })
}

# How many differ, towards which side, and how much of what each side says they are.
# ES: Cuántas difieren, hacia qué lado, y cuánto de lo que dice cada lado son.
.nl_say_found <- function(say, words, differ, sides, portraits) {
    total <- length(unique(words$term))
    many <- length(unique(differ$term))
    percent <- 100 * many / total
    if (is.null(sides)) {
        own <- vapply(portraits, function(x) nrow(x$more), 0)
        by <- order(-own)
        return(c(say("found_many", many, total, percent),
                 say("found_by_group", .nl_and(say, say("name_count", vapply(portraits, `[[`, "", "name")[by], as.integer(own[by]))))))
    }
    up <- differ$ratio > 0
    c(say("found_two", many, total, percent, sum(up), say("quoted", sides[1]), sum(!up), say("quoted", sides[2])),
      if (any(up) && any(!up)) say("found_weight", 100 * sum(differ$rate_a[up]) / sum(words$rate_a), say("quoted", sides[1]),
                                   100 * sum(differ$rate_b[!up]) / sum(words$rate_b), say("quoted", sides[2])))
}

# What one side says more: its words, how many of its people they reach, which go together, and the clearest.
# ES: Lo que más dice un lado: sus palabras, a cuántas de sus personas alcanzan, cuáles van juntas y la más clara.
.nl_say_portrait <- function(say, lang, x, describe, most) {
    less <- if (NROW(x$less) > 0) say("portrait_less", .nl_enumerate(x$less$term, lang, 5L))
    if (nrow(x$more) == 0)
        return(c(say("portrait_none"), less))
    share <- x$reach / x$people
    sets <- utils::head(x$bundles, 3)
    c(say("portrait_words", .nl_enumerate(x$more$term, lang, 8L)),
      if (x$looked > 1) c(
          if (x$reach_others == 0) say(if (!is.null(x$less)) "reach_rest_none" else "reach_none", x$looked, x$reach, x$people, x$others)
          else say(if (!is.null(x$less)) "reach_rest" else "reach", x$looked, x$reach, x$people, x$reach_others, x$others),
          say(if (share >= 0.75) "reach_most" else if (share >= 0.4) "reach_part" else "reach_few")),
      if (length(sets) > 0) say("together", paste(vapply(sets, function(set)
          say("together_set", .nl_and(say, utils::head(set$terms, 6)), set$people), ""), collapse = "; "))
      else if (x$looked > 3) say("together_none"),
      vapply(seq_len(min(most, nrow(x$more))), function(i) describe(x$more[i, ]), ""),
      less)
}

# Which differences are large, sure and of many people, and which only one or two of the three.
# ES: Qué diferencias son grandes, seguras y de muchas personas, y cuáles solo una o dos de las tres cosas.
.nl_say_firmness <- function(say, lang, differ, size) {
    people <- size[match(differ$contrast, size$contrast), ]
    up <- differ$ratio >= 0
    users <- as.integer(ifelse(up, differ$people_a, differ$people_b))
    all <- as.integer(ifelse(up, people$a, people$b))
    # The end of the interval nearest to 0: the smallest difference that the data allow.
    # ES: El extremo del intervalo más cercano a 0: la menor diferencia que admiten los datos.
    least <- ifelse(up, differ$lower, -differ$upper)
    firm <- which(!is.na(least) & least >= 1 & users >= all / 2)
    small <- which(abs(differ$ratio) < 1)
    few <- which(users < 5)
    zeros <- which(is.na(differ$lower))
    reach <- which.max(users / all)
    names <- function(rows) .nl_enumerate(unique(differ$term[rows]), lang, 6L)
    c(if (length(firm) > 0) say("firm", names(firm)),
      if (all(users < all / 2)) say("minority_all", differ$term[reach], users[reach], all[reach]),
      if (length(small) > 0) say("small_difference", names(small)),
      if (length(few) > 0) say("few_say_it", length(unique(differ$term[few])), names(few)),
      if (length(zeros) > 0) say("zeros", length(unique(differ$term[zeros])), names(zeros)))
}

.nl_say_precision <- function(say, words) {
    half <- stats::median((words$upper - words$lower) / 2, na.rm = TRUE)
    if (!is.na(half)) say("precision", 2^half)
}

# A side that speaks much less has fewer occasions to say any word.
# ES: Un lado que habla mucho menos tiene menos ocasiones de decir cualquier palabra.
.nl_say_lengths <- function(say, lengths) {
    if (length(lengths) < 2 || max(lengths) < 1.5 * min(lengths))
        return(NULL)
    long <- which.max(lengths)
    short <- which.min(lengths)
    say("uneven_sides", say("quoted", names(lengths)[long]), lengths[long], say("quoted", names(lengths)[short]), lengths[short])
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
#
# Input: found - .nl_similarity(); differ - the words that differ; apart_words - .nl_distance_words() of the two
#   groups, or of the least alike pair; own - .nl_own_similarity() with the names of the people, or NULL.
# ES: Los grupos enteros: cuánto se alejan frente al azar, qué palabras los alejan, qué grupo está más
# apartado y, entre momentos, quién cambia más.
# -----------------------------------------------------------------------------
.nl_read_similarity <- function(say, lang, found, differ, apart_words = character(), own = NULL) {
    quoted <- found
    quoted$one <- say("quoted", found$one)
    quoted$two <- say("quoted", found$two)
    n <- length(apart_words)
    where <- if (n > 0) c(
        say(if (n <= 10) "distance_few" else "distance_many", n, .nl_enumerate(apart_words, lang, 8L)),
        if (all(apart_words %in% differ)) say("distance_all_differ", n)
        else if (any(apart_words %in% differ)) say("distance_differ", sum(apart_words %in% differ), n))
    if (nrow(found) == 1) {
        apart <- found$p <= 0.05
        some <- length(differ) > 0
        return(.nl_paragraphs(say,
            list("lead_found", c(
                say(if (apart) "less_alike" else "as_alike", quoted$one, quoted$two, found$cosine, found$shuffled, .nl_p(found$p, say)),
                if (found$shuffled < 0.995) say("distance", 1 - found$cosine, 1 - found$shuffled, (1 - found$cosine) / (1 - found$shuffled)))),
            list("lead_words", if (apart) where),
            list("lead_people", .nl_say_own(say, own)),
            list("lead_both", if (apart && some) say("both_levels") else if (apart) say("spread_difference")
                 else if (some) say("few_words", .nl_enumerate(differ, lang, 6L)) else say("no_level"))))
    }
    apart <- quoted[found$p <= 0.05, ]
    low <- quoted[which.min(found$cosine), ]
    high <- quoted[which.max(found$cosine), ]
    groups <- unique(c(found$one, found$two))
    mean_of <- vapply(groups, function(g) mean(found$cosine[found$one == g | found$two == g]), 0)
    .nl_paragraphs(say,
        list("lead_found", c(
            if (nrow(apart) == 0) say("pairs_none", nrow(found))
            else if (nrow(apart) == nrow(found)) say("pairs_all", nrow(found))
            else say("pairs_differ", nrow(apart), nrow(found), .nl_enumerate(say("a_pair", apart$one, apart$two), lang, 6L)),
            if (nrow(apart) > 0 && nrow(apart) < nrow(found)) say("pairs_chance", nrow(found), 0.05 * nrow(found)))),
        list("lead_place", c(
            say("pair_extremes", low$one, low$two, low$cosine, high$one, high$two, high$cosine),
            say("most_apart", say("quoted", groups[which.min(mean_of)]), min(mean_of), say("quoted", groups[which.max(mean_of)]), max(mean_of)))),
        list("lead_words", if (low$p <= 0.05 && n > 0) c(say("least_alike_words", low$one, low$two), where)),
        list("lead_both", if (length(differ) > 0 && nrow(apart) > 0) say("both_levels")
             else if (nrow(apart) > 0) say("spread_difference") else if (length(differ) > 0) say("few_words", .nl_enumerate(differ, lang, 6L))
             else say("no_level")))
}

.nl_say_own <- function(say, own) {
    own <- own[!is.na(own$cosine), ]
    if (NROW(own) < 3)
        return(NULL)
    most <- which.min(own$cosine)
    least <- which.max(own$cosine)
    say("own_change", own$person[most], own$cosine[most], own$person[least], own$cosine[least], stats::median(own$cosine))
}

# -----------------------------------------------------------------------------
# What each plot shows.
# ES: Lo que muestra cada gráfico.
# -----------------------------------------------------------------------------

# Input: shown - the rows of the plot of the differences; sides - as in .nl_read_words().
# ES: Las filas del gráfico de las diferencias.
.nl_read_ratio_plot <- function(say, lang, shown, sides) {
    filled <- shown$adjusted <= 0.05
    up <- shown$ratio > 0
    wide <- shown$upper - shown$lower
    crosses <- !is.na(wide) & shown$lower <= 0 & shown$upper >= 0
    name <- function(i) if (is.null(sides)) say("word_of", shown$term[i], say("quoted", shown$contrast[i])) else say("quoted", shown$term[i])
    far <- which.max(abs(shown$ratio))
    c(.nl_join(
          if (is.null(sides)) say("ratio_shown_many", nrow(shown), sum(filled), sum(up), sum(!up))
          else say("ratio_shown_two", nrow(shown), sum(filled), sum(up), say("quoted", sides[1]), sum(!up), say("quoted", sides[2])),
          say("ratio_far", name(far), shown$ratio[far])),
      if (any(!is.na(wide))) .nl_join(
          if (any(crosses)) say("ratio_cross", sum(crosses), sum(!is.na(wide))) else say("ratio_no_cross", sum(!is.na(wide))),
          if (sum(!is.na(wide)) > 2 && max(wide, na.rm = TRUE) > 1.3 * min(wide, na.rm = TRUE)) say("ratio_widths", name(which.min(wide)), min(wide, na.rm = TRUE), name(which.max(wide)), max(wide, na.rm = TRUE))),
      if (anyNA(wide)) say("ratio_no_bar", sum(is.na(wide)), .nl_enumerate(unique(shown$term[is.na(wide)]), lang, 6L)))
}

# Input: words - all the words compared, with their rates.
# ES: Todas las palabras comparadas, con sus tasas.
.nl_read_effect_plot <- function(say, lang, words) {
    rate <- words$rate_a + words$rate_b
    filled <- words$adjusted <= 0.05
    middle <- c(stats::median(rate[filled]), stats::median(rate[!filled]))
    far <- which(!filled & abs(words$ratio) >= 2)
    often <- words[order(-rate), ]
    often <- utils::head(often[!duplicated(often$term), ], 10)
    near <- often$term[abs(often$ratio) < 1 & often$adjusted > 0.05]
    c(if (any(filled) && any(!filled))
          say(if (middle[1] > 1.25 * middle[2]) "effect_often" else if (middle[1] < 0.8 * middle[2]) "effect_rare" else "effect_same", middle[1], middle[2]),
      if (length(far) > 0) say("effect_far", length(far), .nl_enumerate(unique(words$term[far[order(-abs(words$ratio[far]))]]), lang, 5L),
                               stats::median((words$a + words$b)[far]), length(unique(words$term[far]))),
      if (length(near) == 1) say("effect_near_one", nrow(often), near)
      else if (length(near) > 1) say("effect_near", nrow(often), length(near), .nl_and(say, near)))
}

.nl_read_similarity_plot <- function(say, found) {
    groups <- unique(c(found$one, found$two))
    mean_of <- sort(vapply(groups, function(g) mean(found$cosine[found$one == g | found$two == g]), 0))
    low <- which.min(found$cosine)
    high <- which.max(found$cosine)
    c(say("map_cells", say("quoted", found$one[high]), say("quoted", found$two[high]), found$cosine[high],
          say("quoted", found$one[low]), say("quoted", found$two[low]), found$cosine[low]),
      say("map_rows", .nl_and(say, say("name_value", names(mean_of), mean_of))))
}

# -----------------------------------------------------------------------------
# The sentences of a report about the comparison.
# ES: Las frases para un informe sobre la comparación.
.nl_report_compare <- function(say, words, two, ci, similarity = NULL) {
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
        if (nrow(differ) == 0) say("report_none_differ", total, .nl_p(min(words$adjusted), say, FALSE))
        else say(if (two) "report_differ" else "report_differ_groups", many, total, each),
        if (!is.null(similarity)) .nl_report_similarity(say, similarity))
}

# The sentence of a report about the groups as a whole.
# ES: La frase de un informe sobre los grupos enteros.
.nl_report_similarity <- function(say, found) {
    if (nrow(found) == 1) say("report_similarity", found$cosine, found$shuffled, .nl_p(found$p, say))
    else say("report_similarities", min(found$cosine), max(found$cosine), sum(found$p <= 0.05), nrow(found))
}
