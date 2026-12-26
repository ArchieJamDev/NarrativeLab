# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------


# -----------------------------------------------------------------------------
# What each plot shows: one function per plot, with the same rules as R/interpret.R.
# ES: Lo que muestra cada gráfico: una función por gráfico, con las mismas reglas que R/interpret.R.
#
# Each one says what can be seen in the plot with these data, with its values. How to read that kind of plot does not
# change, and it is in the helps. The plots of Compare Groups are in R/interpret-compare.R.
# ES: Cada una dice lo que se ve en el gráfico con estos datos, con sus valores. Cómo se lee ese tipo de gráfico no
# cambia, y va en las ayudas. Los de Comparar grupos están en R/interpret-compare.R.
# -----------------------------------------------------------------------------

# Input: terms - the rows of the plot, .nl_frequencies(); groups - names, or NULL.
# ES: Las palabras más frecuentes: el escalón que separa a las primeras y las más altas de cada grupo.
.nl_read_terms_plot <- function(say, lang, terms, groups = NULL) {
    n <- nrow(terms)
    if (n < 2)
        return(NULL)
    rates <- if (length(groups) > 1) as.matrix(terms[paste0("rate_", seq_along(groups))])
    if (!is.null(rates)) {
        some <- which(colSums(!is.na(rates)) > 0)
        first <- vapply(some, function(g) say("bars_group", say("quoted", groups[g]), .nl_and(say, terms$term[utils::head(order(-rates[, g]), 3)])), "")
        # In every group a bar of more than zero, and none twice another one.
        # ES: En todos los grupos una barra mayor que cero, y ninguna el doble que otra.
        even <- apply(rates[, some, drop = FALSE], 1, function(x) min(x) > 0 && max(x) < 2 * min(x))
        return(c(say("bars_groups", paste(first, collapse = "; ")), say("bars_even", sum(even), n, sum(!even))))
    }
    step <- utils::head(terms$rate, -1) / terms$rate[-1]
    step <- utils::head(step, 10)
    at <- which.max(step)
    c(say("bars_range", terms$term[1], terms$rate[1], terms$term[n], terms$rate[n], terms$rate[1] / terms$rate[n]),
      if (step[at] >= 1.25) say(if (at == 1) "bars_step_one" else "bars_step", .nl_and(say, terms$term[seq_len(at)]), terms$rate[at], terms$rate[at + 1])
      else say("bars_no_step"))
}

# Input: toks - the words of the corpus.
# ES: Rango y frecuencia: cuántas palabras hacen la mitad del texto, la pendiente y las que se dicen una vez.
.nl_read_zipf_plot <- function(say, toks) {
    n <- sort(unname(quanteda::colSums(quanteda::dfm(toks, tolower = FALSE))), decreasing = TRUE)
    # The words said once or twice make steps at the end, and would pull the line.
    # ES: Las que se dicen una o dos veces hacen escalones al final, y moverían la recta.
    used <- which(n >= 3)
    slope <- if (length(used) >= 10) unname(stats::coef(stats::lm(log(n[used]) ~ log(used)))[2])
    c(say("zipf_half", which(cumsum(n) >= sum(n) / 2)[1], length(n)),
      if (!is.null(slope)) say(if (slope > -0.8) "zipf_flat" else if (slope < -1.2) "zipf_steep" else "zipf_near", slope),
      say("zipf_once", sum(n == 1), 100 * mean(n == 1)))
}

# Input: title - of the measure; digits - of its values; values - data frame with name (the document), value and group (a factor).
# ES: Los documentos: el centro, la mitad central, los que se separan y cuánto se solapan los grupos.
.nl_read_documents_plot <- function(say, lang, title, digits, values) {
    show <- function(x) sprintf(digits, x)
    q <- unname(stats::quantile(values$value, c(0.25, 0.5, 0.75)))
    away <- values$value < q[1] - 1.5 * (q[3] - q[1]) | values$value > q[3] + 1.5 * (q[3] - q[1])
    middle <- tapply(values$value, values$group, stats::median)
    size <- table(values$group)
    overlap <- NULL
    if (length(middle) > 1) {
        high <- names(middle)[which.max(middle)]
        low <- names(middle)[which.min(middle)]
        over <- values$value[values$group == low] > middle[[high]]
        overlap <- c(
            say("docs_groups", say("quoted", high), show(middle[[high]]), say("quoted", low), show(middle[[low]])),
            if (sum(over) > 1) say("docs_overlap", sum(over), length(over), say("quoted", low), say("quoted", high))
            else say(if (sum(over) == 1) "docs_overlap_one" else "docs_overlap_none", length(over), say("quoted", low), say("quoted", high)),
            if (min(size) < 5) say("docs_few", say("quoted", names(size)[which.min(size)]), as.integer(min(size))))
    }
    c(if (nrow(values) > 3) say("docs_middle", title, show(q[2]), show(q[1]), show(q[3]))
      else say("docs_values", title, paste(say("name_text", values$name, show(values$value)), collapse = ", ")),
      if (nrow(values) > 3) if (any(away)) say("docs_away", .nl_enumerate(say("name_text", values$name[away], show(values$value[away])), lang, 5L))
          else say("docs_none_away"),
      .nl_join(overlap))
}

# Input: values - data frame with person, place (1, 2...) and value; moments - their names.
# ES: El cambio: cuántas líneas suben y bajan, adónde va la mediana, quién cambia más y si el orden se mantiene.
.nl_read_change_plot <- function(say, title, digits, values, moments) {
    show <- function(x) sprintf(digits, x)
    last <- max(values$place)
    first <- min(values$place)
    at <- function(place) {
        rows <- values[values$place == place, ]
        rows$value[match(unique(values$person), rows$person)]
    }
    from <- at(first)
    to <- at(last)
    both <- which(!is.na(from) & !is.na(to))
    if (length(both) == 0)
        return(NULL)
    change <- (to - from)[both]
    who <- unique(values$person)[both]
    most <- which.max(abs(change))
    up <- sum(change > 0)
    down <- sum(change < 0)
    order <- if (length(both) >= 4 && stats::sd(from[both]) > 0 && stats::sd(to[both]) > 0) stats::cor(from[both], to[both], method = "spearman")
    c(.nl_join(
          say("lines_count", title, say("quoted", moments[first]), say("quoted", moments[last]), up, down, length(both)),
          if (length(both) > 2) say(if (max(up, down) == length(both)) "lines_same_way" else if (max(up, down) >= 0.75 * length(both)) "lines_most" else "lines_cross")),
      say("lines_middle", show(stats::median(from[both])), show(stats::median(to[both]))),
      if (change[most] != 0) say("lines_far", who[most], show(from[both][most]), show(to[both][most])),
      if (!is.null(order)) say(if (order >= 0.5) "lines_order" else "lines_reorder", order))
}

# Input: hits - .nl_find(); names - of the documents; length_of - words and gaps of each one.
# ES: Las marcas de cada documento: quién no tiene, quién tiene más y dónde se juntan en un solo tramo.
.nl_read_dispersion_plot <- function(say, lang, hits, names, length_of) {
    place <- 100 * (hits$from - 0.5) / length_of[hits$doc]
    uses <- tabulate(hits$doc, length(names))
    most <- which.max(uses)
    # Half of the marks or more in a fifth of the document, when there are at least four.
    # ES: Todas las marcas en una quinta parte del documento, si hay al menos cuatro.
    range <- tapply(place, factor(hits$doc, seq_along(names)), function(x) diff(range(x)))
    together <- which(uses >= 4 & range <= 20)
    spread <- which(uses >= 4 & range >= 60)
    without <- which(uses == 0)
    where <- function(i) say("marks_place", names[i], min(place[hits$doc == i]), max(place[hits$doc == i]))
    c(.nl_join(
          if (length(without) == 0) say("marks_all", length(names)) else say("marks_none", length(without), length(names), .nl_enumerate(names[without], lang, 6L)),
          if (length(names) > 1) say("marks_most", names[most], uses[most])),
      if (length(together) > 0) say("marks_together", .nl_enumerate(vapply(together, where, ""), lang, 4L)),
      if (length(spread) > 0) say("marks_spread", .nl_enumerate(names[spread], lang, 6L)))
}

# Input: net - .nl_word_network(); window; min_link - of its options.
# ES: La red: la línea más gruesa, las comunidades, la palabra que las une y los pedazos sueltos.
.nl_read_network <- function(say, net, window, min_link) {
    nodes <- net$nodes
    if (NROW(nodes) == 0)
        return(NULL)
    thick <- which.max(net$links$weight)
    strongest <- say("thickest", nodes$term[net$links$from[thick]], nodes$term[net$links$to[thick]], as.integer(net$links$weight[thick]))
    size <- table(nodes$community)
    if (length(size) == 1)
        return(c(strongest, say("one_community", nrow(nodes), window)))
    of_community <- function(k) {
        mine <- nodes[nodes$community == k, ]
        say("community", k, nrow(mine), paste(utils::head(mine$term[order(-mine$count, mine$term)], 6), collapse = ", "))
    }
    centre <- order(-nodes$between, nodes$term)[1]
    reached <- unique(nodes$community[c(net$links$to[net$links$from == centre], net$links$from[net$links$to == centre])])
    reached <- union(nodes$community[centre], reached)
    pieces <- igraph::components(igraph::graph_from_data_frame(net$links[c("from", "to")], directed = FALSE))$no
    c(strongest, say("communities", nrow(nodes), length(size)), vapply(seq_len(min(8, length(size))), of_community, ""),
      if (nodes$between[centre] > 0)
          if (length(reached) > 1) say("bridge", nodes$term[centre], length(reached))
          else say("inside", nodes$term[centre], as.integer(reached)),
      if (pieces > 1) say("pieces", pieces, min_link))
}

# Input: found - the classes of Lexical Worlds: k, merge, sizes, words.
# ES: El árbol: qué separa la primera división, qué clases se separan al final y cuánto comparten todavía.
.nl_read_tree <- function(say, lang, found) {
    if (is.null(found$merge))
        return(NULL)
    words <- found$words
    of <- function(class, most = 3) paste(utils::head(words$term[words$class %in% class], most), collapse = ", ")
    side <- function(classes) if (length(classes) == 1) say("side_one", classes, of(classes, 4))
        else say("side_many", .nl_and(say, classes), paste(unlist(lapply(classes, of, 2)), collapse = ", "))
    leaves <- function(node) if (node < 0) -node else unlist(lapply(found$merge[node, ], leaves))
    root <- lapply(found$merge[nrow(found$merge), ], leaves)
    part <- vapply(root, function(classes) sum(found$sizes$percent[classes]), 0)
    # The two classes of the last division: many words in common ask for one class fewer.
    # ES: Las dos clases de la última división: muchas palabras en común piden una clase menos.
    last <- if (found$k > 2) -found$merge[1, ]
    common <- if (!is.null(last)) intersect(utils::head(words$term[words$class == last[1]], 15), utils::head(words$term[words$class == last[2]], 15))
    c(.nl_join(say("first_division", side(sort(root[[1]])), side(sort(root[[2]]))), say("division_sizes", part[1], part[2])),
      if (!is.null(last)) if (length(common) >= 2) say("last_division", last[1], last[2], length(common), .nl_enumerate(common, lang, 5L))
          else say("last_apart", last[1], last[2]))
}

# Input: shares - .nl_class_shares() by text; segments - of each text; names; first - the first words of each class.
# ES: Las barras de cada texto: el más concentrado, el más repartido y las clases que están en todos.
.nl_read_shares_plot <- function(say, shares, segments, names, first) {
    # With fewer than 5 segments, a share jumps 20 points or more with a single one.
    # ES: Con menos de 5 segmentos, una parte salta 20 puntos o más con uno solo.
    able <- which(!is.na(shares[, 1]) & segments >= 5)
    top <- apply(shares, 1, max)
    out <- NULL
    if (length(able) > 1) {
        most <- able[which.max(top[able])]
        least <- able[which.min(top[able])]
        in_all <- which(colSums(shares[able, , drop = FALSE] > 0) == length(able))
        main <- table(factor(max.col(shares[able, , drop = FALSE], "first"), seq_len(ncol(shares))))
        out <- c(
            .nl_join(say("most_in_one", names[most], which.max(shares[most, ]), 100 * top[most], first[which.max(shares[most, ])]),
                     if (top[least] < top[most] - 0.1) say("most_mixed", names[least], 100 * top[least], which.max(shares[least, ]))),
            say("main_most", which.max(main), as.integer(max(main)), length(able)),
            if (length(in_all) > 0) say("class_in_all", .nl_and(say, in_all), length(able)))
    }
    short <- sum(!is.na(shares[, 1]) & segments < 5)
    c(out, if (nrow(shares) > 1 && short > nrow(shares) / 2) say("short_texts", short, nrow(shares)))
}
