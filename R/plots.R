# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# The plots of the module.
# ES: Los gráficos del módulo.
#
# One pattern for all of them: `.run()` saves in the image a small list with the numbers, the names
# to show and the translated labels, and never a passage; the render function of the
# analysis passes that list to one function of this file. So a plot is drawn again, exactly
# the same, when it is exported or when the file is opened, without the texts.
#
# The theme and the colours are the ones jamovi sends (`ggtheme`, `theme`). Legends are hidden with
# guides(), never in the scale: the theme of jamovi brings its own scale, which replaces it.
#
# ES: Un solo patrón: `.run()` guarda en la imagen una lista pequeña con los números, los
# nombres que se muestran y los rótulos ya traducidos, y nunca un pasaje; la función de
# render pasa esa lista a una función de este archivo. Así un gráfico se dibuja igual al
# exportarlo o al abrir el archivo, sin los textos. El tema y los colores son los que envía
# jamovi. Las leyendas se ocultan con guides(), nunca en la escala.
# -----------------------------------------------------------------------------

# Long names are cut in the drawing, never in the tables.
# ES: Los nombres largos se recortan en el dibujo, nunca en las tablas.
.nl_short <- function(x, most = 28) ifelse(nchar(x) > most, paste0(substr(x, 1, most - 1), "\u2026"), x)

# Names on the vertical axis, the first one at the top. Two cut names may look the same, so
# the position is a number and the name only its label.
# ES: Nombres en el eje vertical, el primero arriba. Dos nombres recortados pueden verse
# iguales: la posición es un número y el nombre, solo su rótulo.
.nl_names_axis <- function(names) ggplot2::scale_y_continuous(
    breaks = seq_along(names), labels = .nl_short(names), transform = "reverse",
    expand = ggplot2::expansion(add = 0.6))

# Moves apart the labels that would fall on each other, as little as possible.
# ES: Separa lo justo los rótulos que caerían uno sobre otro.
.nl_apart <- function(x, gap) {
    order <- order(x)
    y <- x[order]
    if (gap > 0) for (i in seq_len(200)) {
        short <- gap - diff(y)
        if (all(short < gap / 100)) break
        push <- pmax(short, 0) / 2
        y <- y - c(push, 0) + c(0, push)
    }
    x[order] <- y
    x
}

.nl_grid <- function(axis = "x") {
    line <- ggplot2::element_line(colour = "grey88", linewidth = 0.3)
    if (axis == "x") ggplot2::theme(panel.grid.major.x = line) else ggplot2::theme(panel.grid.major.y = line)
}

# -----------------------------------------------------------------------------
# .nl_safe_plot()
#
# jamovi draws a plot outside the part where it catches errors: one that cannot be drawn stops its engine, and the user reads that
# the analysis ended for lack of resources. Here the plot is built first, and if that fails a message takes its place.
# ES: jamovi dibuja los gráficos fuera de la parte donde recoge los errores: uno que no se puede dibujar cierra su motor, y el
# usuario lee que el análisis terminó por falta de recursos. Aquí el gráfico se arma antes, y si falla, un mensaje ocupa su lugar.
#
# Input: analysis - self; plot - the call that makes it. With NARRATIVELAB_CHECK, as in the tests, the error is not hidden.
# ES: Con NARRATIVELAB_CHECK, como en las pruebas, el error no se oculta.
# -----------------------------------------------------------------------------
.nl_safe_plot <- function(analysis, plot) tryCatch({
    suppressMessages(suppressWarnings(ggplot2::ggplotGrob(plot)))
    plot
}, error = function(e) {
    if (nzchar(Sys.getenv("NARRATIVELAB_CHECK")))
        stop(e)
    txt <- function(key) .nl_text(.nl_lang(analysis$options), "corpus", key)
    said <- paste(strwrap(c(txt("plot_failed"), txt("plot_failed_rest"), "", conditionMessage(e)), 60), collapse = "\n")
    ggplot2::ggplot() + ggplot2::annotate("text", x = 0, y = 0, label = said, size = 4.4) + ggplot2::theme_void()
})

# -----------------------------------------------------------------------------
# .nl_plot_terms()
# How often each word is used per 1000 words, one panel per group: the rate and not the
# count, because the groups did not speak the same amount.
# ES: Uso de cada palabra por 1000 dichas, un panel por grupo: la tasa y no el recuento,
# porque los grupos no hablaron lo mismo.
# -----------------------------------------------------------------------------
.nl_plot_terms <- function(state, ggtheme, theme) {
    p <- ggplot2::ggplot(state$bars, ggplot2::aes(x = .data$rate, y = .data$place)) +
        ggplot2::geom_col(ggplot2::aes(fill = .data$panel), orientation = "y", width = 0.7, colour = theme$color[1],
                          linewidth = 0.3) +
        .nl_names_axis(state$terms) +
        ggplot2::scale_x_continuous(expand = ggplot2::expansion(c(0, 0.05))) +
        ggplot2::labs(x = state$labels$rate, y = NULL) + ggtheme + .nl_grid("x") +
        ggplot2::guides(fill = "none")
    if (nlevels(state$bars$panel) > 1)
        p <- p + ggplot2::facet_wrap(ggplot2::vars(.data$panel), nrow = 1)
    p
}

# -----------------------------------------------------------------------------
# .nl_plot_documents()
# One value per document. With few of them, each one has its name and its line; with many, a
# box with every point, one box per group.
# ES: Un valor por documento. Si son pocos, cada uno lleva su nombre; si son muchos, una caja
# con todos los puntos, una por grupo.
# -----------------------------------------------------------------------------
.nl_plot_documents <- function(state, ggtheme, theme) {
    d <- state$values
    grouped <- nlevels(d$group) > 1
    if (state$named) {
        d <- d[order(as.integer(d$group), -d$value), ]
        d$place <- seq_len(nrow(d))
        middle <- stats::median(d$value)
        return(ggplot2::ggplot(d, ggplot2::aes(x = .data$value, y = .data$place)) +
            ggplot2::geom_vline(xintercept = middle, linetype = "dashed", colour = "grey55") +
            ggplot2::geom_segment(ggplot2::aes(x = middle, xend = .data$value, yend = .data$place), colour = "grey70") +
            ggplot2::geom_point(ggplot2::aes(fill = .data$group), shape = 21, size = 3.2, colour = theme$color[1]) +
            .nl_names_axis(d$name) +
            ggplot2::labs(x = state$labels$measure, y = NULL, fill = state$labels$group) + ggtheme + .nl_grid("y") +
            (if (!grouped) ggplot2::guides(fill = "none")))
    }
    # The sideways shift only separates the points; it is fixed, so the drawing never changes.
    # ES: El desplazamiento lateral solo separa los puntos; es fijo, así el dibujo no cambia.
    d$place <- as.integer(d$group) + .nl_with_seed(1, stats::runif(nrow(d), -0.16, 0.16))
    ggplot2::ggplot(d, ggplot2::aes(x = as.integer(.data$group), y = .data$value, group = .data$group)) +
        ggplot2::geom_boxplot(ggplot2::aes(fill = .data$group), width = 0.55, outlier.shape = NA, colour = theme$color[1]) +
        ggplot2::geom_point(ggplot2::aes(x = .data$place), size = 1.4, alpha = 0.45, colour = theme$color[1]) +
        ggplot2::scale_x_continuous(breaks = seq_len(nlevels(d$group)), labels = .nl_short(levels(d$group)),
                                    expand = ggplot2::expansion(add = 0.6)) +
        ggplot2::labs(x = state$labels$group, y = state$labels$measure) + ggtheme + .nl_grid("y") +
        ggplot2::guides(fill = "none")
}

# -----------------------------------------------------------------------------
# .nl_plot_change()
# One line per person along their interviews, and the median of each moment. It describes:
# two or three interviews of one person are not a test of change.
# ES: Una línea por persona a lo largo de sus entrevistas, y la mediana de cada momento.
# Describe: dos o tres entrevistas de una persona no prueban un cambio.
# -----------------------------------------------------------------------------
.nl_plot_change <- function(state, ggtheme, theme) {
    d <- state$values
    middle <- stats::aggregate(value ~ place, d, stats::median)
    last <- d[order(d$place), ]
    last <- last[!duplicated(last$person, fromLast = TRUE), ]
    few <- length(unique(d$person)) <= 12
    last$at <- .nl_apart(last$value, 0.045 * diff(range(d$value)))
    ggplot2::ggplot(d, ggplot2::aes(x = .data$place, y = .data$value)) +
        ggplot2::geom_line(ggplot2::aes(group = .data$person), colour = "grey60", linewidth = 0.5) +
        ggplot2::geom_point(colour = "grey45", size = 1.8) +
        ggplot2::geom_line(data = middle, colour = theme$color[1], linewidth = 1.3) +
        ggplot2::geom_point(data = middle, shape = 21, fill = theme$fill[2], colour = theme$color[1], size = 3.6) +
        (if (few) ggplot2::geom_text(data = last, ggplot2::aes(y = .data$at, label = .nl_short(.data$person, 12)),
                                     hjust = -0.25, size = 3.3, colour = "grey35")) +
        ggplot2::scale_x_continuous(breaks = seq_along(state$moments), labels = .nl_short(state$moments),
                                    expand = ggplot2::expansion(c(0.08, if (few) 0.2 else 0.08))) +
        ggplot2::labs(x = state$labels$moment, y = state$labels$measure, caption = state$labels$median) + ggtheme +
        .nl_grid("y")
}

# -----------------------------------------------------------------------------
# .nl_plot_zipf()
# Rank and frequency on logarithmic scales, with the line of Zipf's law: the second word used
# half as much as the first, the third a third.
# ES: Rango y frecuencia en escala logarítmica, con la recta de la ley de Zipf: la segunda
# palabra se usa la mitad que la primera; la tercera, un tercio.
# -----------------------------------------------------------------------------
.nl_plot_zipf <- function(state, ggtheme, theme) {
    d <- state$curve
    law <- data.frame(rank = c(1, max(d$count)), count = c(max(d$count), 1))
    ggplot2::ggplot(d, ggplot2::aes(x = .data$rank, y = .data$count)) +
        ggplot2::geom_line(data = law, linetype = "dashed", colour = "grey55") +
        ggplot2::geom_point(shape = 21, size = 2.4, fill = theme$fill[2], colour = theme$color[1]) +
        ggplot2::scale_x_log10() + ggplot2::scale_y_log10() +
        ggplot2::labs(x = state$labels$rank, y = state$labels$count, caption = state$labels$law) + ggtheme
}

# -----------------------------------------------------------------------------
# .nl_plot_dispersion()
# Where the searched words appear along each document, from its start (0 %) to its end.
# ES: Dónde aparecen las palabras buscadas en cada documento, de su inicio (0 %) a su final.
# -----------------------------------------------------------------------------
.nl_plot_dispersion <- function(state, ggtheme, theme) {
    ggplot2::ggplot(state$marks, ggplot2::aes(x = .data$position)) +
        ggplot2::geom_segment(data = data.frame(place = seq_along(state$names)), linewidth = 0.4, colour = "grey80",
                              mapping = ggplot2::aes(x = 0, xend = 100, y = .data$place, yend = .data$place)) +
        ggplot2::geom_segment(ggplot2::aes(xend = .data$position, y = .data$place - 0.36, yend = .data$place + 0.36),
                              linewidth = 0.8, colour = theme$color[1]) +
        .nl_names_axis(state$names) +
        ggplot2::scale_x_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%"),
                                    expand = ggplot2::expansion(0.01)) +
        ggplot2::labs(x = state$labels$position, y = NULL) + ggtheme
}

# -----------------------------------------------------------------------------
# .nl_plot_network()
# Size: how much the word is used. Width of a line: times that two words are close. Colour:
# community. The distance on the paper only helps to read; it measures nothing.
# ES: Tamaño: cuánto se usa la palabra. Grosor de la línea: veces que dos palabras están cerca.
# Color: comunidad. La distancia en el papel solo ayuda a leer; no mide nada.
# -----------------------------------------------------------------------------
.nl_plot_network <- function(state, ggtheme, theme) {
    nodes <- state$nodes
    links <- state$links
    links$x <- nodes$x[links$from]
    links$y <- nodes$y[links$from]
    links$xend <- nodes$x[links$to]
    links$yend <- nodes$y[links$to]
    ggplot2::ggplot(nodes, ggplot2::aes(x = .data$x, y = .data$y)) +
        ggplot2::geom_segment(data = links, colour = "grey72",
                              mapping = ggplot2::aes(xend = .data$xend, yend = .data$yend, linewidth = .data$weight)) +
        ggplot2::geom_point(ggplot2::aes(size = .data$count, fill = factor(.data$community)), shape = 21,
                            colour = theme$color[1]) +
        # A pale ground behind each name, so that a line that crosses it does not strike it out.
        # ES: Un fondo claro tras cada nombre, para que una línea que lo cruce no lo tache.
        ggplot2::geom_label(ggplot2::aes(label = .data$term, vjust = -0.45 - 0.9 * sqrt(.data$count / max(.data$count))),
                            size = 3.9, colour = theme$color[1], fill = "#FFFFFFC0", border.colour = NA,
                            label.padding = ggplot2::unit(0.08, "lines")) +
        ggplot2::scale_linewidth(range = c(0.3, 2.2)) + ggplot2::scale_size_area(max_size = 9) +
        ggplot2::scale_x_continuous(expand = ggplot2::expansion(0.1)) +
        ggplot2::scale_y_continuous(expand = ggplot2::expansion(c(0.08, 0.18))) + ggtheme + .nl_no_axes() +
        ggplot2::scale_fill_manual(values = .nl_global_palette(max(nodes$community), theme)) +
        ggplot2::guides(fill = "none", size = "none", linewidth = "none")
}

# -----------------------------------------------------------------------------
# .nl_plot_ratio()
# The size of each difference with its interval, one panel per comparison. The filled points are
# the words that differ after the correction. A very wide interval is cut at the edge.
# ES: El tamaño de cada diferencia con su intervalo, un panel por comparación. Los puntos llenos son
# las palabras que difieren tras la corrección. Un intervalo muy ancho se corta en el borde.
# -----------------------------------------------------------------------------
.nl_verdict_scale <- function(theme) ggplot2::scale_fill_manual(values = c(theme$fill[2], "white"), drop = FALSE, name = NULL)

.nl_plot_ratio <- function(state, ggtheme, theme) {
    d <- state$words
    d$place <- seq_len(nrow(d))
    far <- 1.3 * max(abs(d$ratio)) + 1
    p <- ggplot2::ggplot(d, ggplot2::aes(x = .data$ratio, y = .data$place)) +
        ggplot2::geom_vline(xintercept = 0, linetype = "dashed", colour = "grey55") +
        ggplot2::geom_segment(data = d[!is.na(d$lower), ],
                              ggplot2::aes(x = pmax(.data$lower, -far), xend = pmin(.data$upper, far), yend = .data$place),
                              colour = "grey45", linewidth = 0.6) +
        ggplot2::geom_point(ggplot2::aes(fill = .data$verdict), shape = 21, size = 3, colour = theme$color[1], show.legend = TRUE) +
        .nl_names_axis(d$term) +
        ggplot2::labs(x = state$labels$ratio, y = NULL) + ggtheme + .nl_grid("x") + .nl_verdict_scale(theme) +
        ggplot2::theme(legend.position = "bottom", axis.title.x = ggplot2::element_text(size = 13))
    if (nlevels(d$panel) > 1)
        p <- p + ggplot2::facet_wrap(ggplot2::vars(.data$panel), scales = "free_y", ncol = 2)
    p
}

# -----------------------------------------------------------------------------
# .nl_plot_effect()
# Difference against frequency: rare words have large differences by chance, so a point far from
# zero on the left says little. The names are those of the words that differ.
# ES: Diferencia frente a frecuencia: las palabras raras tienen diferencias grandes por azar, así que
# un punto lejos de cero a la izquierda dice poco. Los nombres son los de las que difieren.
# -----------------------------------------------------------------------------
.nl_plot_effect <- function(state, ggtheme, theme) {
    d <- state$words
    p <- ggplot2::ggplot(d, ggplot2::aes(x = .data$rate, y = .data$ratio)) +
        ggplot2::geom_hline(yintercept = 0, linetype = "dashed", colour = "grey55") +
        ggplot2::geom_point(ggplot2::aes(fill = .data$verdict), shape = 21, size = 2.6, colour = theme$color[1], show.legend = TRUE) +
        ggplot2::geom_text(ggplot2::aes(label = .nl_short(.data$name, 18)), vjust = -0.9, size = 3.6, check_overlap = TRUE) +
        ggplot2::scale_x_log10() + ggplot2::scale_y_continuous(expand = ggplot2::expansion(0.1)) +
        ggplot2::labs(x = state$labels$rate, y = state$labels$ratio) + ggtheme + .nl_grid("y") + .nl_verdict_scale(theme) +
        ggplot2::theme(legend.position = "bottom", axis.title.y = ggplot2::element_text(size = 13))
    if (nlevels(d$panel) > 1)
        p <- p + ggplot2::facet_wrap(ggplot2::vars(.data$panel), ncol = 2)
    p
}

# -----------------------------------------------------------------------------
# .nl_plot_similarity()
# A cell per pair of groups, with its number: the colour alone cannot be read exactly.
# ES: Una celda por par de grupos, con su número: el color solo no se lee con exactitud.
# -----------------------------------------------------------------------------
.nl_plot_similarity <- function(state, ggtheme, theme) {
    d <- state$cells
    d <- rbind(d, data.frame(one = d$two, two = d$one, cosine = d$cosine))
    names <- .nl_short(state$names, 16)
    ggplot2::ggplot(d, ggplot2::aes(x = .data$one, y = .data$two)) +
        ggplot2::geom_tile(ggplot2::aes(fill = .data$cosine), colour = "white", linewidth = 1) +
        ggplot2::geom_text(ggplot2::aes(label = formatC(.data$cosine, digits = 2, format = "f")), size = 4.5) +
        ggplot2::scale_x_continuous(breaks = seq_along(names), labels = names) + .nl_names_axis(names) +
        ggplot2::labs(x = NULL, y = NULL) + ggtheme +
        ggplot2::scale_fill_gradient(low = "white", high = theme$fill[2], name = state$labels$cosine)
}

# -----------------------------------------------------------------------------
# .nl_plot_tree()
# The divisions of Reinert's method, from the first one at the left, and beside each class its size and
# its words, from the most typical. A double classification has classes and no tree.
# ES: Las divisiones del método de Reinert, de la primera, a la izquierda, a la última; junto a cada clase, su
# tamaño y sus palabras, de la más típica a la menos. Una clasificación doble tiene clases y no árbol.
# -----------------------------------------------------------------------------
.nl_plot_tree <- function(state, ggtheme, theme) {
    k <- length(state$names)
    leaves <- data.frame(y = seq_len(k), name = state$names, class = factor(seq_len(k)),
                         words = vapply(state$words, function(x) paste(strwrap(x, if (is.null(state$merge)) 80 else 58), collapse = "\n"), ""))
    p <- ggplot2::ggplot(leaves, ggplot2::aes(y = .data$y))
    if (!is.null(state$merge)) {
        # The place of each division is its chi-square; each one joins two branches.
        # ES: El lugar de cada división es su chi-cuadrado; cada una une dos ramas.
        at <- 1 - state$height / max(state$height) * 0.92
        middle <- numeric(nrow(state$merge))
        lines <- NULL
        for (i in seq_len(nrow(state$merge))) {
            child <- state$merge[i, ]
            y <- ifelse(child < 0, -child, middle[pmax(child, 1)])
            x <- ifelse(child < 0, 1, at[pmax(child, 1)])
            middle[i] <- mean(y)
            lines <- rbind(lines, data.frame(x = at[i], xend = x, y = y, yend = y),
                           data.frame(x = at[i], xend = at[i], y = y[1], yend = y[2]))
        }
        p <- p + ggplot2::geom_segment(data = lines, ggplot2::aes(x = .data$x, xend = .data$xend, y = .data$y, yend = .data$yend),
                                       colour = "grey40", linewidth = 0.7)
    }
    p + ggplot2::geom_point(ggplot2::aes(fill = .data$class), x = 1, shape = 21, size = 6, colour = theme$color[1]) +
        ggplot2::geom_text(ggplot2::aes(label = .data$name), x = 1.08, hjust = 0, vjust = -0.9, size = 4.6, fontface = "bold",
                           colour = theme$color[1]) +
        ggplot2::geom_text(ggplot2::aes(label = .data$words), x = 1.08, hjust = 0, vjust = 1, nudge_y = -0.02, size = 4.2, lineheight = 0.95,
                           colour = theme$color[1]) +
        ggplot2::scale_x_continuous(limits = c(if (is.null(state$merge)) 0.95 else 0, 3), expand = ggplot2::expansion(0.01)) +
        ggplot2::scale_y_continuous(transform = "reverse", limits = c(k + 0.6, 0.4), expand = ggplot2::expansion(0)) +
        ggtheme + .nl_no_axes() + ggplot2::scale_fill_manual(values = .nl_global_palette(k, theme)) + ggplot2::guides(fill = "none")
}

# -----------------------------------------------------------------------------
# .nl_shares_state()
#
# What the bars show: each text while there are 30 or fewer, in the panel of its group; with more, the mean of each group or, without
#   groups, the whole.
# Input: shares - texts by classes, topics or constructs (%); names; level - factor or NULL; whole - the percentages of the whole corpus;
#   kinds - the name of each class; labels - each, mean (the axis in each case) and all (the name of the only bar).
# ES: Lo que muestran las barras: cada texto si son 30 o menos, en el panel de su grupo; si son más, la media de cada
# grupo o, sin grupos, el conjunto.
# -----------------------------------------------------------------------------
.nl_shares_state <- function(shares, names, level, whole, kinds, labels) {
    known <- !is.na(shares[, 1])
    many <- sum(known) > 30
    state <- if (many) list(shares = matrix(whole, 1), names = labels$all, panel = "")
        else list(shares = shares[known, , drop = FALSE], names = names[known], panel = rep("", sum(known)))
    if (nlevels(level) > 1) {
        if (many) {
            rows <- known & !is.na(level)
            state$shares <- apply(shares[rows, , drop = FALSE], 2, function(x) tapply(x, level[rows, drop = TRUE], mean))
            state$names <- rownames(state$shares)
            state$panel <- rep("", nrow(state$shares))
        } else
            state$panel <- ifelse(is.na(level[known]), "\u2013", as.character(level[known]))
    }
    c(state, list(classes = kinds, label = if (many) labels$mean else labels$each, many = many))
}
.nl_shares_height <- function(state) 130 + 24 * length(state$names) + 28 * length(unique(state$panel)) + 18 * (length(state$classes) %/% 6)

# -----------------------------------------------------------------------------
# .nl_plot_shares()
# One bar per text, or per group, divided among the classes.
# ES: Una barra por texto, o por grupo, repartida entre las clases.
# -----------------------------------------------------------------------------
.nl_plot_shares <- function(state, ggtheme, theme) {
    k <- length(state$classes)
    n <- length(state$names)
    # Two cut names may look the same: the position is a number.
    # ES: Dos nombres recortados pueden verse iguales: la posición es un número.
    d <- data.frame(place = factor(rep(seq_len(n), k), rev(seq_len(n))), value = c(state$shares), panel = rep(state$panel, k),
                    kind = factor(rep(state$classes, each = n), state$classes))
    d$panel <- factor(d$panel, unique(state$panel))
    p <- ggplot2::ggplot(d, ggplot2::aes(x = .data$value, y = .data$place, fill = .data$kind)) +
        ggplot2::geom_col(position = ggplot2::position_stack(reverse = TRUE), width = 0.72, colour = "white", linewidth = 0.4) +
        ggplot2::scale_y_discrete(labels = stats::setNames(.nl_short(state$names, 22), seq_len(n))) +
        ggplot2::scale_x_continuous(expand = ggplot2::expansion(c(0, 0.02))) +
        ggplot2::labs(x = state$label, y = NULL, fill = NULL) + ggtheme + .nl_grid("x") +
        ggplot2::scale_fill_manual(values = .nl_global_palette(k, theme)) +
        ggplot2::theme(legend.position = "bottom", axis.title.x = ggplot2::element_text(size = 13))
    if (nlevels(d$panel) > 1)
        p <- p + ggplot2::facet_grid(rows = ggplot2::vars(.data$panel), scales = "free_y", space = "free_y")
    p
}

# -----------------------------------------------------------------------------
# .nl_plot_topic_words()
# The words of each topic or construct, one panel each: how much of what is said in it each word takes.
# ES: Las palabras de cada tema o constructo, un panel por cada uno: qué parte de lo dicho en él ocupa cada palabra.
# -----------------------------------------------------------------------------
.nl_plot_topic_words <- function(state, ggtheme, theme) {
    d <- state$words
    d$place <- factor(seq_len(nrow(d)), rev(seq_len(nrow(d))))
    d$panel <- factor(state$names[d$class], state$names)
    # The seed words of a construct are filled bars, and the ones that the model added, pale ones.
    # ES: Las palabras semilla de un constructo son barras llenas, y las que añadió el modelo, barras claras.
    seeds <- !is.null(d$kind)
    p <- ggplot2::ggplot(d, ggplot2::aes(x = .data$percent, y = .data$place)) +
        (if (seeds) ggplot2::geom_col(ggplot2::aes(fill = .data$panel, alpha = .data$kind), width = 0.7, colour = theme$color[1], linewidth = 0.3)
         else ggplot2::geom_col(ggplot2::aes(fill = .data$panel), width = 0.7, colour = theme$color[1], linewidth = 0.3)) +
        ggplot2::scale_y_discrete(labels = stats::setNames(.nl_short(d$term, 20), seq_len(nrow(d)))) +
        ggplot2::scale_x_continuous(expand = ggplot2::expansion(c(0, 0.05))) +
        ggplot2::facet_wrap(ggplot2::vars(.data$panel), scales = "free_y", ncol = 2) +
        ggplot2::labs(x = state$label, y = NULL, alpha = NULL) + ggtheme + .nl_grid("x") +
        ggplot2::scale_fill_manual(values = .nl_global_palette(length(state$names), theme)) + ggplot2::guides(fill = "none") +
        ggplot2::theme(axis.title.x = ggplot2::element_text(size = 13))
    if (seeds)
        p <- p + ggplot2::scale_alpha_manual(values = c(1, 0.25), drop = FALSE) + ggplot2::theme(legend.position = "bottom") +
            ggplot2::guides(alpha = ggplot2::guide_legend(override.aes = list(fill = theme$color[1])))
    p
}

# -----------------------------------------------------------------------------
# .nl_plot_choice()
# Each number of topics by how much its words go together (coherence) and how much they are of one topic only
# (exclusivity). The colour is how many of its words return when some people are missing.
# ES: Cada número de temas según cuánto van juntas sus palabras (coherencia) y cuánto son de un solo tema (exclusividad). El
# color es cuántas de sus palabras vuelven cuando faltan algunas personas.
# -----------------------------------------------------------------------------
.nl_plot_choice <- function(state, ggtheme, theme) {
    d <- state$choice
    p <- ggplot2::ggplot(d, ggplot2::aes(x = .data$coherence, y = .data$exclusivity)) +
        ggplot2::geom_path(colour = "grey75", linewidth = 0.4)
    p <- if (anyNA(d$steady)) p + ggplot2::geom_point(shape = 21, size = 9, fill = "white", colour = theme$color[1])
        else p + ggplot2::geom_point(ggplot2::aes(fill = .data$steady), shape = 21, size = 9, colour = theme$color[1])
    p <- p + ggplot2::geom_text(ggplot2::aes(label = .data$k), size = 4.4, colour = theme$color[1]) +
        ggplot2::scale_x_continuous(expand = ggplot2::expansion(0.1)) + ggplot2::scale_y_continuous(expand = ggplot2::expansion(0.12)) +
        ggplot2::labs(x = state$labels$coherence, y = state$labels$exclusivity) + ggtheme + .nl_grid("y") +
        ggplot2::theme(axis.title = ggplot2::element_text(size = 13), legend.title = ggplot2::element_text(size = 11))
    # After jamovi's theme, which brings a scale of its own for groups: before it, the plot would stop.
    # ES: Después del tema de jamovi, que trae su propia escala para grupos: antes de él, el gráfico se detendría.
    if (anyNA(d$steady)) p else p + ggplot2::scale_fill_gradient(low = "white", high = theme$fill[2], name = state$labels$steady)
}

# -----------------------------------------------------------------------------
# .nl_plot_links()
# The correlation between each pair of topics, with its number.
# ES: La correlación entre cada par de temas, con su número.
# -----------------------------------------------------------------------------
.nl_plot_links <- function(state, ggtheme, theme) {
    k <- nrow(state$links)
    d <- data.frame(one = rep(seq_len(k), k), two = rep(seq_len(k), each = k), r = c(state$links))
    d <- d[d$one != d$two, ]
    ggplot2::ggplot(d, ggplot2::aes(x = .data$one, y = .data$two)) +
        ggplot2::geom_tile(ggplot2::aes(fill = .data$r), colour = "white", linewidth = 1) +
        ggplot2::geom_text(ggplot2::aes(label = formatC(.data$r, digits = 2, format = "f")), size = 4.2) +
        ggplot2::scale_x_continuous(breaks = seq_len(k), labels = seq_len(k)) + .nl_names_axis(state$names) +
        ggplot2::labs(x = NULL, y = NULL) + ggtheme +
        ggplot2::scale_fill_gradient2(low = "grey60", mid = "white", high = theme$fill[2], limits = c(-1, 1), name = state$label)
}

# -----------------------------------------------------------------------------
# .nl_plot_effects()
# The difference in each topic or construct with its interval, one panel per comparison. The filled points are the ones that
# differ after the correction.
# ES: La diferencia en cada tema o constructo con su intervalo, un panel por comparación. Los puntos llenos son los que
# difieren tras la corrección.
# -----------------------------------------------------------------------------
.nl_plot_effects <- function(state, ggtheme, theme) {
    d <- state$rows
    p <- ggplot2::ggplot(d, ggplot2::aes(x = .data$estimate, y = .data$score)) +
        ggplot2::geom_vline(xintercept = 0, linetype = "dashed", colour = "grey55") +
        ggplot2::geom_segment(ggplot2::aes(x = .data$lower, xend = .data$upper, yend = .data$score), colour = "grey45", linewidth = 0.6) +
        ggplot2::geom_point(ggplot2::aes(fill = .data$verdict), shape = 21, size = 3, colour = theme$color[1], show.legend = TRUE) +
        .nl_names_axis(state$names) + ggplot2::labs(x = state$label, y = NULL) + ggtheme + .nl_grid("x") + .nl_verdict_scale(theme) +
        ggplot2::facet_wrap(ggplot2::vars(.data$panel), ncol = 1, scales = "free_x") +
        ggplot2::theme(legend.position = "bottom", axis.title.x = ggplot2::element_text(size = 13))
    p
}

# -----------------------------------------------------------------------------
# .nl_plot_within()
# How much of each construct there is at the start, in the middle and at the end of the texts, as the mean of the people. The interval
# of the change is in the table: here only the way of each line is read.
# ES: Cuánto hay de cada constructo al principio, en la mitad y al final de los textos, como media de las personas. El intervalo del
# cambio está en la tabla: aquí solo se lee el recorrido de cada línea.
# -----------------------------------------------------------------------------
.nl_plot_within <- function(state, ggtheme, theme) {
    k <- nrow(state$means)
    d <- data.frame(third = rep(1:3, each = k), value = c(state$means), kind = factor(rep(state$names, 3), state$names))
    ends <- d[d$third == 3, ]
    ends$value <- .nl_apart(ends$value, 0.055 * max(d$value))
    ggplot2::ggplot(d, ggplot2::aes(x = .data$third, y = .data$value, group = .data$kind)) +
        ggplot2::geom_line(colour = "grey45", linewidth = 0.7) +
        ggplot2::geom_point(ggplot2::aes(fill = .data$kind), shape = 21, size = 4, colour = theme$color[1]) +
        ggplot2::geom_text(data = ends, ggplot2::aes(x = 3.08, label = .nl_short(as.character(.data$kind), 22)), hjust = 0, size = 4.4, colour = theme$color[1]) +
        ggplot2::scale_x_continuous(breaks = 1:3, labels = state$thirds, limits = c(0.9, 4.05)) +
        ggplot2::scale_y_continuous(limits = c(0, NA), expand = ggplot2::expansion(c(0, 0.08))) +
        ggplot2::labs(x = NULL, y = state$label) + ggtheme + .nl_grid("y") +
        ggplot2::scale_fill_manual(values = .nl_global_palette(k, theme)) + ggplot2::guides(fill = "none") +
        ggplot2::theme(axis.title.y = ggplot2::element_text(size = 13))
}

# -----------------------------------------------------------------------------
# .nl_profile_state()
#
# What the plot of the categories shows: each text as a point and the mean of the people of each group.
# Input: scores - texts by categories; people; level - factor or NULL; titles; labels - axis, all (without groups), mean (what the large point is).
# Output: list(points: class, row, value; means: class, row, value; rows, names, labels).
# ES: Lo que muestra el gráfico de las categorías: cada texto como un punto y la media de las personas de cada grupo.
# -----------------------------------------------------------------------------
.nl_profile_state <- function(scores, people, level, titles, labels) {
    if (nlevels(level) < 2) level <- factor(rep(labels$all, nrow(scores)))
    known <- !is.na(scores[, 1]) & !is.na(level)
    level <- droplevels(level[known])
    scores <- scores[known, , drop = FALSE]
    k <- ncol(scores)
    # Each person counts once in the mean of each group.
    # ES: Cada persona cuenta una vez en la media de cada grupo.
    cell <- paste(as.integer(level), people[known])
    each <- rowsum(scores, cell, reorder = FALSE) / c(table(factor(cell, unique(cell))))
    of <- as.integer(level)[!duplicated(cell)]
    means <- rowsum(each, factor(of, seq_len(nlevels(level)))) / tabulate(of, nlevels(level))
    list(points = data.frame(class = rep(seq_len(k), each = nrow(scores)), row = rep(as.integer(level), k), value = c(scores)),
         means = data.frame(class = rep(seq_len(k), each = nlevels(level)), row = rep(seq_len(nlevels(level)), k), value = c(means)),
         sizes = tabulate(of, nlevels(level)), rows = levels(level), names = titles, labels = labels)
}
.nl_profile_height <- function(state) 90 + ceiling(length(state$names) / 2) * (62 + 34 * length(state$rows))

# -----------------------------------------------------------------------------
# .nl_plot_profile()
# A panel per category: each text is a small point, and the mean of each group a large one, with its number.
# ES: Un panel por categoría: cada texto es un punto pequeño, y la media de cada grupo, uno grande con su número.
# -----------------------------------------------------------------------------
.nl_plot_profile <- function(state, ggtheme, theme) {
    panel <- function(d) { d$panel <- factor(state$names[d$class], state$names); d }
    points <- panel(state$points)
    means <- panel(state$means)
    # The shift only separates the points; it is fixed, so the drawing never changes.
    # ES: El desplazamiento solo separa los puntos; es fijo, así el dibujo no cambia.
    points$row <- points$row + .nl_with_seed(1, stats::runif(nrow(points), -0.2, 0.2))
    ggplot2::ggplot(points, ggplot2::aes(x = .data$value, y = .data$row)) +
        ggplot2::geom_point(size = 1.6, alpha = max(0.18, min(0.6, 25 / nrow(state$points) * length(state$names))), colour = theme$color[1]) +
        ggplot2::geom_point(data = means, ggplot2::aes(fill = factor(.data$row)), shape = 23, size = 4.4, colour = theme$color[1]) +
        ggplot2::geom_text(data = means, ggplot2::aes(label = formatC(.data$value, digits = 1, format = "f")), vjust = -1.15, size = 3.9,
                           colour = theme$color[1]) +
        ggplot2::scale_y_continuous(breaks = seq_along(state$rows), labels = .nl_short(state$rows, 18), transform = "reverse",
                                    expand = ggplot2::expansion(add = c(0.4, 0.55))) +
        ggplot2::facet_wrap(ggplot2::vars(.data$panel), ncol = 2, scales = "free_x") +
        ggplot2::labs(x = state$labels$axis, y = NULL, caption = state$labels$mean) + ggtheme + .nl_grid("x") +
        ggplot2::scale_fill_manual(values = .nl_global_palette(length(state$rows), theme)) + ggplot2::guides(fill = "none") +
        ggplot2::theme(axis.title.x = ggplot2::element_text(size = 13))
}

# -----------------------------------------------------------------------------
# .nl_plot_trajectory()
# A panel per category, from the first part of the texts to the last one, with a line per group.
# ES: Un panel por categoría, de la primera parte de los textos a la última, con una línea por grupo.
# -----------------------------------------------------------------------------
.nl_plot_trajectory <- function(state, ggtheme, theme) {
    d <- state$means
    d$panel <- factor(state$names[d$class], state$names)
    p <- ggplot2::ggplot(d, ggplot2::aes(x = .data$part, y = .data$value, group = .data$level)) +
        ggplot2::geom_line(ggplot2::aes(linetype = .data$level), colour = "grey40", linewidth = 0.7) +
        ggplot2::geom_point(ggplot2::aes(fill = .data$level), shape = 21, size = 3.2, colour = theme$color[1]) +
        ggplot2::scale_x_continuous(breaks = seq_len(state$parts), expand = ggplot2::expansion(0.06)) +
        ggplot2::scale_y_continuous(expand = ggplot2::expansion(c(0.05, 0.12))) +
        ggplot2::facet_wrap(ggplot2::vars(.data$panel), ncol = 2, scales = "free_y") +
        ggplot2::labs(x = state$labels$x, y = state$labels$y, fill = NULL, linetype = NULL) + ggtheme + .nl_grid("y") +
        ggplot2::scale_fill_manual(values = .nl_global_palette(nlevels(d$level), theme)) +
        ggplot2::theme(axis.title = ggplot2::element_text(size = 13), legend.position = "bottom")
    if (!state$by) p <- p + ggplot2::guides(fill = "none", linetype = "none")
    p
}

# -----------------------------------------------------------------------------
# .nl_plot_evolution()
# A panel per person: each session in its order, a dashed line where the phase changes, and the mean of each phase; or its trend.
# ES: Un panel por persona: cada sesión en su orden, una línea discontinua donde cambia la fase y la media de cada fase, o su tendencia.
# -----------------------------------------------------------------------------
.nl_plot_evolution <- function(state, ggtheme, theme) {
    panel <- function(d) { d$panel <- factor(state$people[d$who], state$people); d }
    points <- panel(state$points)
    phases <- panel(state$phases)
    # The phase changes halfway between two sessions.
    # ES: La fase cambia a mitad de camino entre dos sesiones.
    later <- phases[phases$run > 1, ]
    later$at <- vapply(seq_len(nrow(later)), function(i) mean(c(later$from[i], phases$to[phases$who == later$who[i] & phases$run == later$run[i] - 1])), 0)
    top <- max(points$value) + 0.13 * max(diff(range(points$value)), 1e-6)
    fill <- .nl_global_palette(2, theme)
    ggplot2::ggplot(points, ggplot2::aes(x = .data$time, y = .data$value)) +
        ggplot2::geom_vline(data = later, ggplot2::aes(xintercept = .data$at), linetype = "dashed", colour = "grey45") +
        ggplot2::geom_segment(data = phases[!is.na(phases$mean), ], ggplot2::aes(x = .data$from - 0.25, xend = .data$to + 0.25, y = .data$mean, yend = .data$mean, linewidth = "mean"), colour = "grey55") +
        (if (state$trend) ggplot2::geom_segment(data = phases[!is.na(phases$start), ], ggplot2::aes(x = .data$from, xend = .data$to, y = .data$start, yend = .data$end), linetype = "dotted",
                                                linewidth = 0.9, colour = theme$color[1])) +
        ggplot2::geom_line(ggplot2::aes(group = .data$run), colour = "grey40", linewidth = 0.6) +
        ggplot2::geom_point(ggplot2::aes(fill = .data$base), shape = 21, size = 3.2, colour = theme$color[1]) +
        ggplot2::geom_text(data = phases, ggplot2::aes(x = (.data$from + .data$to) / 2, label = .nl_short(.data$name, 16)), y = top, size = 4.4, colour = theme$color[1]) +
        ggplot2::scale_linewidth_manual(values = c(mean = 1.1)) +
        ggplot2::scale_x_continuous(breaks = function(x) unique(round(pretty(x, 8)))) +
        ggplot2::scale_y_continuous(limits = c(NA, top), expand = ggplot2::expansion(c(0.06, 0.07))) +
        ggplot2::facet_wrap(ggplot2::vars(.data$panel), ncol = 1) +
        ggplot2::labs(x = state$labels$x, y = state$labels$y, caption = paste(c(state$labels$mean, if (state$trend) state$labels$trend), collapse = " ")) + ggtheme + .nl_grid("y") +
        ggplot2::scale_fill_manual(values = c("TRUE" = fill[1], "FALSE" = fill[2])) + ggplot2::guides(fill = "none", linewidth = "none") +
        ggplot2::theme(axis.title = ggplot2::element_text(size = 13))
}

# -----------------------------------------------------------------------------
# .nl_plot_phases()
# A row per phase, together by person: each session is a small point and the mean of the phase a diamond.
# ES: Una fila por fase, juntas por persona: cada sesión es un punto pequeño y la media de la fase, un rombo.
# -----------------------------------------------------------------------------
.nl_plot_phases <- function(state, ggtheme, theme) {
    panel <- function(d) { d$panel <- factor(state$people[d$who], state$people); d }
    points <- panel(state$points)
    phases <- panel(state$phases[!is.na(state$phases$mean), ])
    points$row <- points$run + .nl_with_seed(1, stats::runif(nrow(points), -0.16, 0.16))
    fill <- .nl_global_palette(2, theme)
    ggplot2::ggplot(points, ggplot2::aes(x = .data$value, y = .data$row)) +
        ggplot2::geom_point(size = 2.2, alpha = 0.55, colour = theme$color[1]) +
        ggplot2::geom_point(data = phases, ggplot2::aes(x = .data$mean, y = .data$run, fill = .data$base), shape = 23, size = 5, colour = theme$color[1]) +
        # The name of each phase goes beside its row: each person has their own phases.
        # ES: El nombre de cada fase va junto a su fila: cada persona tiene sus fases.
        ggplot2::geom_text(data = phases, ggplot2::aes(y = .data$run, label = .nl_short(.data$name, 14)), x = -Inf, hjust = -0.25, size = 4.4, colour = theme$color[1]) +
        ggplot2::scale_y_continuous(breaks = NULL, transform = "reverse", expand = ggplot2::expansion(add = 0.45)) +
        ggplot2::scale_x_continuous(expand = ggplot2::expansion(c(0.16, 0.05))) +
        ggplot2::facet_grid(ggplot2::vars(.data$panel), scales = "free_y", space = "free_y", switch = "y") +
        ggplot2::labs(x = state$labels$y, y = NULL) + ggtheme + .nl_grid("x") +
        ggplot2::scale_fill_manual(values = c("TRUE" = fill[1], "FALSE" = fill[2])) + ggplot2::guides(fill = "none") +
        ggplot2::theme(axis.title.x = ggplot2::element_text(size = 13), strip.placement = "outside", strip.text.y.left = ggplot2::element_text(angle = 0))
}

# -----------------------------------------------------------------------------
# .nl_plot_random()
# The difference that each draw of the start would have given, and the one that was seen.
# ES: La diferencia que habría dado cada sorteo del inicio, y la que se vio.
# -----------------------------------------------------------------------------
.nl_plot_random <- function(state, ggtheme, theme) {
    d <- data.frame(value = state$values, times = state$times)
    bins <- min(30, max(5, length(state$values)))
    ggplot2::ggplot(d, ggplot2::aes(x = .data$value, weight = .data$times)) +
        ggplot2::geom_histogram(bins = bins, fill = theme$fill[2], colour = theme$color[1], linewidth = 0.3) +
        ggplot2::geom_vline(xintercept = state$observed, linetype = "dashed", linewidth = 0.9, colour = theme$color[1]) +
        ggplot2::scale_x_continuous(expand = ggplot2::expansion(0.05)) +
        ggplot2::scale_y_continuous(expand = ggplot2::expansion(c(0, 0.08))) +
        ggplot2::labs(x = state$labels$x, y = state$labels$y, caption = state$labels$seen) + ggtheme + .nl_grid("y") +
        ggplot2::theme(axis.title = ggplot2::element_text(size = 13))
}

# -----------------------------------------------------------------------------
# .nl_plot_word_change()
# Each word with its use in the baseline and after it, joined by a line.
# ES: Cada palabra con su uso en la línea base y después, unidos por una línea.
# -----------------------------------------------------------------------------
.nl_plot_word_change <- function(state, ggtheme, theme) {
    d <- state$rows
    d$row <- seq_len(nrow(d))
    sides <- c(state$labels$before, state$labels$after)
    long <- data.frame(row = rep(d$row, 2), value = c(d$before, d$after), side = factor(rep(sides, each = nrow(d)), sides))
    ggplot2::ggplot(long, ggplot2::aes(x = .data$value, y = .data$row)) +
        ggplot2::geom_segment(data = d, ggplot2::aes(x = .data$before, xend = .data$after, y = .data$row, yend = .data$row), colour = "grey55", linewidth = 0.8) +
        ggplot2::geom_point(ggplot2::aes(fill = .data$side), shape = 21, size = 3.8, colour = theme$color[1]) +
        .nl_names_axis(d$term) +
        ggplot2::labs(x = state$labels$x, y = NULL, fill = NULL) + ggtheme + .nl_grid("x") +
        ggplot2::scale_fill_manual(values = .nl_global_palette(2, theme)) +
        ggplot2::theme(axis.title.x = ggplot2::element_text(size = 13), legend.position = "bottom")
}
