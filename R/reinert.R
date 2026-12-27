# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------


# -----------------------------------------------------------------------------
# Reinert's method: the ways of speaking of a few long texts.
# ES: El método de Reinert: las maneras de hablar de unos pocos textos largos.
#
# The texts are cut into segments, and the segments are divided again and again into the two parts
# whose words differ most. rainette does both things, and nothing of its calculation is changed here.
#
# The segments of one person resemble each other. So the tables count people next to segments, the
# words of a class have no p (the classes were built with those same words), and the only test,
# whether a class takes more room in one group, shuffles whole people with .nl_shuffles().
#
# ES: Los textos se cortan en segmentos y estos se dividen una y otra vez en las dos partes cuyas
# palabras más difieren. rainette hace ambas cosas, y aquí no se cambia nada de su cálculo. Los segmentos de
# una persona se parecen entre sí. Por eso las tablas cuentan personas junto a los segmentos, las palabras
# de una clase no llevan p (las clases se hicieron con esas mismas palabras) y la única prueba, si una clase
# ocupa más sitio en un grupo, baraja personas completas.
#
# None of these functions depends on jmvcore.
# ES: Ninguna de estas funciones depende de jmvcore.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# .nl_watched()
# Runs rainette without its messages, and calls `checkpoint` each time it reports progress: after each
# text that it cuts and after each division. So jamovi can stop it in the middle, and the
# calculation is the one of rainette, untouched. What matters of its warnings is checked here and said in the report.
# ES: Ejecuta rainette sin sus mensajes y llama a `checkpoint` cada vez que informa de su progreso: tras cada
# texto que corta y tras cada división. Así jamovi puede detenerlo a la mitad, y el cálculo es el de rainette,
# sin tocar. Lo que importa de sus avisos se comprueba aquí y se dice en el informe.
# -----------------------------------------------------------------------------
.nl_watched <- function(expr, checkpoint = function() NULL) {
    # The progress is signalled, but with no bar of its own: the signal only reaches this handler.
    # ES: El progreso se señala, pero sin barra propia: la señal solo llega a este manejador.
    old <- options(progressr.enable = TRUE, progressr.handlers = list())
    on.exit(options(old))
    withCallingHandlers(suppressWarnings(suppressMessages(expr)), progression = function(signal) checkpoint())
}

# -----------------------------------------------------------------------------
# .nl_segments()
#
# Input: docs - the texts of .nl_documents(); size - words of a segment. rainette cuts near that number,
#   at a full stop if there is one.
# Output: list(text, doc): the segments, and the position of the document of each one.
# ES: Los segmentos y la posición del documento de cada uno. rainette corta cerca de ese número de
# palabras, en un punto si lo hay.
# -----------------------------------------------------------------------------
.nl_segments <- function(docs, size = 40, checkpoint = function() NULL) {
    found <- .nl_watched(rainette::split_segments(quanteda::corpus(docs), segment_size = size), checkpoint)
    list(text = unlist(as.list(found), use.names = FALSE), doc = match(quanteda::docvars(found, "segment_source"), names(docs)))
}

# -----------------------------------------------------------------------------
# .nl_segment_counts()
# Segments by words, without the stop words nor the words of very few segments. Each segment keeps its
# document, because two segments are only joined if they are of the same one.
# ES: Segmentos por palabras, sin las palabras vacías ni las que salen en muy pocos segmentos. Cada
# segmento conserva su documento, porque solo se unen dos segmentos del mismo.
# -----------------------------------------------------------------------------
.nl_segment_counts <- function(segments, stop_words = character(), remove_numbers = TRUE, min_segments = 3) {
    toks <- .nl_drop_stop(.nl_tokens(segments$text, remove_numbers), stop_words)
    counts <- quanteda::dfm_trim(quanteda::dfm(toks, tolower = FALSE), min_docfreq = min_segments)
    quanteda::docvars(counts, "segment_source") <- segments$doc
    counts
}

# -----------------------------------------------------------------------------
# .nl_reinert()
#
# Input: counts - .nl_segment_counts(); k - classes; min_words - segments with fewer words are joined to
#   the next one of their document; min_members - a class with fewer segments is not divided.
# Output: the tree of rainette::rainette(), or NULL when nothing can be divided. `group` is the class of
#   each segment, NA for the ones without words; it may have fewer classes than k.
# ES: El árbol de rainette, o NULL si no se puede dividir nada. `group` es la clase de cada segmento, NA
# para los que no tienen palabras; puede tener menos clases que k.
# -----------------------------------------------------------------------------
.nl_reinert <- function(counts, k, min_words = 10, min_members = 10, checkpoint = function() NULL) {
    if (nrow(counts) < 3 || ncol(counts) < 3)
        return(NULL)
    .nl_watched(rainette::rainette(counts, k = k, min_segment_size = min_words, doc_id = "segment_source",
                                   min_split_members = min_members), checkpoint)
}

# -----------------------------------------------------------------------------
# .nl_double_reinert()
# Two classifications that only differ in the length of the joined segments, crossed by
# rainette::rainette2(): a segment has a class only if both put it with the same ones.
# Output: list(group, k), or NULL when the two share no classes. With several solutions of k classes
#   it is the one with the largest association, as in rainette.
# ES: Dos clasificaciones que solo difieren en la longitud de los segmentos unidos, cruzadas por
# rainette2(): un segmento tiene clase solo si ambas lo ponen con los mismos. Si hay varias soluciones de k
# clases es la de mayor asociación, como en rainette.
# -----------------------------------------------------------------------------
.nl_double_reinert <- function(counts, k, min_words, min_words2, min_members = 10, checkpoint = function() NULL) {
    one <- .nl_reinert(counts, k, min_words, min_members, checkpoint)
    two <- .nl_reinert(counts, k, min_words2, min_members, checkpoint)
    if (is.null(one) || is.null(two))
        return(NULL)
    # rainette2() stops with an error when the two have fewer than two classes in common.
    # ES: rainette2() se detiene con un error si las dos tienen menos de dos clases en común.
    crossed <- tryCatch(.nl_watched(rainette::rainette2(one, two, max_k = k, min_members = min_members), checkpoint), error = function(e) {
        .nl_keep_restart(e)
        NULL
    })
    if (is.null(crossed))
        return(NULL)
    k <- max(crossed$k)
    best <- crossed[crossed$k == k, ]
    list(group = as.integer(rainette::cutree_rainette2(best[which.max(best$chi2), ], k)), k = k)
}

# -----------------------------------------------------------------------------
# .nl_agreement()
# The percentage of segments that two classifications put together, after pairing their classes in
# the way that fits best.
# ES: El porcentaje de segmentos que dos clasificaciones ponen juntos, tras emparejar sus clases de la
# manera que mejor encaja.
# -----------------------------------------------------------------------------
.nl_agreement <- function(a, b) {
    both <- !is.na(a) & !is.na(b)
    cross <- table(a[both], b[both])
    pairs <- which(cross > 0, arr.ind = TRUE)
    graph <- igraph::make_bipartite_graph(rep(c(FALSE, TRUE), dim(cross)), c(rbind(pairs[, 1], nrow(cross) + pairs[, 2])))
    100 * igraph::max_bipartite_match(graph, weights = cross[pairs])$matching_weight / sum(both)
}

# -----------------------------------------------------------------------------
# .nl_class_sizes()
# Output: per class, its segments, their percentage among the ones with a class, the people who speak in
#   it, the largest part that is of one person (%) and who that is (.nl_people() number).
# ES: Por clase: sus segmentos, su porcentaje entre los que tienen clase, las personas que hablan en ella,
# la mayor parte que es de una sola persona (%) y quién es.
# -----------------------------------------------------------------------------
.nl_class_sizes <- function(group, people, k = max(group, na.rm = TRUE)) {
    by_person <- table(factor(people), factor(group, seq_len(k)))
    segments <- colSums(by_person)
    data.frame(class = seq_len(k), segments = as.integer(segments), percent = 100 * segments / sum(segments),
               people = as.integer(colSums(by_person > 0)), share = 100 * apply(by_person, 2, max) / segments,
               who = as.integer(rownames(by_person)[apply(by_person, 2, which.max)]), row.names = NULL)
}

# -----------------------------------------------------------------------------
# .nl_class_words()
#
# Output: a row for each class and word that is in more of its segments than elsewhere: inside and
#   outside (% of the segments that have it), people (who say it in the class) and chi2, of the 2 x 2 table of
#   segments, without correction. Only from 3.84 on, the usual limit; it orders and does not test.
# ES: Una fila por clase y palabra que está en más de sus segmentos que en los demás: el porcentaje de
# segmentos que la tienen dentro y fuera, las personas que la dicen en la clase y chi2, de la tabla 2 x 2 de
# segmentos, sin corrección. Solo desde 3,84, el límite habitual; ordena y no prueba.
# -----------------------------------------------------------------------------
.nl_class_words <- function(counts, group, people, k = max(group, na.rm = TRUE), least = 3.84) {
    present <- quanteda::dfm_weight(counts, scheme = "boolean")
    total <- unname(quanteda::colSums(present))
    rows <- lapply(seq_len(k), function(class) {
        here <- which(group == class)
        a <- unname(quanteda::colSums(present[here, ]))
        rest <- nrow(present) - length(here)
        chi2 <- .nl_keyness(a, total - a, length(here), rest)$chi2
        keep <- which(a / length(here) > (total - a) / rest & chi2 >= least)
        keep <- keep[order(-chi2[keep], quanteda::featnames(present)[keep])]
        said <- present[here, keep]
        data.frame(class = rep(class, length(keep)), term = quanteda::featnames(present)[keep], inside = 100 * a[keep] / length(here),
                   outside = 100 * (total - a)[keep] / rest,
                   people = as.integer(Matrix::colSums(Matrix::sparseMatrix(match(people[here], unique(people[here])),
                                                                           seq_along(here), x = 1) %*% said > 0)),
                   chi2 = chi2[keep], stringsAsFactors = FALSE)
    })
    do.call(rbind, rows)
}

# -----------------------------------------------------------------------------
# .nl_class_shares()
# Output: units by classes, the part (0 to 1) of the segments of each unit (a document, a person) that is
#   in each class; NA for the units without any classified segment.
# ES: La parte (de 0 a 1) de los segmentos de cada unidad (documento o persona) que está en cada clase; NA
# si no tiene ningún segmento clasificado.
# -----------------------------------------------------------------------------
.nl_class_shares <- function(group, unit, n, k = max(group, na.rm = TRUE)) {
    counts <- unclass(table(factor(unit, seq_len(n)), factor(group, seq_len(k))))
    out <- matrix(counts / rowSums(counts), n, k)
    out[is.nan(out)] <- NA
    out
}

# -----------------------------------------------------------------------------
# .nl_main_class()
# The class with most segments of each unit, or NA if two are tied: a tie has no main class.
# ES: La clase con más segmentos de cada unidad, o NA si dos empatan: un empate no tiene clase principal.
# -----------------------------------------------------------------------------
.nl_main_class <- function(shares) apply(shares, 1, function(x) {
    top <- which(x == max(x))
    if (length(top) == 1) top else NA_integer_
})

# -----------------------------------------------------------------------------
# .nl_class_test()
#
# Whether a class takes more room in one group (or moment) than in another.
# Input: shares - .nl_class_shares(), without NA; level - factor; people; within - the units are
#   interviews and are shuffled inside each person.
# Output: list(mean: classes by levels, the mean of the shares; p; adjusted (Holm); exact, arrangements).
#   Each unit counts the same, whatever it speaks. The statistic is the variation between the means.
#   The classes were made without looking at the groups, so shuffling them afterwards is a fair test.
# ES: Si una clase ocupa más sitio en un grupo (o momento) que en otro. Cada unidad cuenta igual, hable lo que
# hable. El estadístico es la variación entre las medias. Las clases se hicieron sin mirar los grupos, así
# que barajarlos después es una prueba limpia.
# -----------------------------------------------------------------------------
.nl_class_test <- function(shares, level, people, within = FALSE, shuffles = 4999, seed = 1234) {
    code <- as.integer(level)
    drawn <- .nl_shuffles(code, people, within, shuffles, seed)
    x <- if (within) shares - apply(shares, 2, stats::ave, people) else sweep(shares, 2, colMeans(shares))
    between <- Reduce(`+`, lapply(seq_len(nlevels(level)), function(l) {
        here <- drawn$labels == l
        crossprod(x, here + 0)^2 / rep(colSums(here), each = ncol(x))
    }))
    p <- rowMeans(between >= between[, 1] - 1e-9)
    list(mean = vapply(levels(level), function(l) colMeans(shares[level == l, , drop = FALSE]), numeric(ncol(shares))),
         p = p, adjusted = stats::p.adjust(p, "holm"), exact = drawn$exact, arrangements = ncol(drawn$labels))
}

# -----------------------------------------------------------------------------
# .nl_class_difference()
# Input: as .nl_class_test(), with two levels. Output: data.frame(difference, lower, upper) for each class: the mean of the second level
#   less that of the first, with a 95% t interval (Welch between people; paired inside each person). NA without enough units.
# ES: La media del segundo lado menos la del primero, con un intervalo t del 95 % (Welch entre personas; por parejas dentro de cada
# persona).
# -----------------------------------------------------------------------------
.nl_class_difference <- function(shares, level, people, within = FALSE) {
    do.call(rbind, lapply(seq_len(ncol(shares)), function(k) {
        sides <- if (within) {
            each <- tapply(shares[, k], list(people, level), mean)
            list(each[, 2] - each[, 1])
        } else list(shares[as.integer(level) == 2, k], shares[as.integer(level) == 1, k])
        made <- tryCatch(do.call(stats::t.test, sides), error = function(e) NULL)
        difference <- mean(sides[[1]]) - if (within) 0 else mean(sides[[2]])
        data.frame(difference = difference, lower = if (is.null(made)) NA_real_ else made$conf.int[1],
                   upper = if (is.null(made)) NA_real_ else made$conf.int[2])
    }))
}

# -----------------------------------------------------------------------------
# .nl_class_fragments()
#
# The most typical segments of each class: the ones with the largest sum of chi2 of the words of the class,
# as in Iramuteq. One per person first, so that they are not all of the same one.
# Input: words - .nl_class_words(); top - how many of each class.
# Output: class, segment (its position).
# ES: Los segmentos más típicos de cada clase: los de mayor suma de chi2 de las palabras de la clase, como
# en Iramuteq. Primero uno por persona, para que no sean todos de la misma.
# -----------------------------------------------------------------------------
.nl_class_fragments <- function(counts, group, people, words, top = 3) {
    present <- quanteda::dfm_weight(counts, scheme = "boolean")
    do.call(rbind, lapply(unique(words$class), function(class) {
        here <- which(group == class)
        own <- words[words$class == class, ]
        score <- as.numeric(present[here, own$term] %*% own$chi2)
        turn <- stats::ave(-score, people[here], FUN = function(x) rank(x, ties.method = "first"))
        data.frame(class = class, segment = utils::head(here[order(turn, -score)], top))
    }))
}

# -----------------------------------------------------------------------------
# .nl_unbalanced()
#
# Almost everything in one class: the method found no worlds, and it has a likely cause. In the tests with
# short and varied quotes, 98 % of the segments fell in one class.
# Input: sizes - .nl_class_sizes(); words - kept words of each segment; per_text - segments of each text.
# Output: NULL, or list(class, percent, cause, value, per_text, classes): "short" (few segments or few words), "person" (the small classes are of one person) or "other".
# ES: Casi todo en una clase: el método no encontró mundos, y tiene una causa probable. En las pruebas con citas
# cortas y variadas, el 98 % de los segmentos cayó en una clase. Causas: segmentos con pocas palabras que se
# repitan, clases pequeñas de una sola persona, u otra.
# -----------------------------------------------------------------------------
.nl_unbalanced <- function(sizes, words, per_text, limit = 80) {
    big <- which.max(sizes$percent)
    if (sizes$percent[big] < limit)
        return(NULL)
    small <- sizes[-big, ]
    middle <- stats::median(words)
    list(class = big, percent = sizes$percent[big], value = middle, per_text = stats::median(per_text), classes = small$class,
         cause = if (middle < 8 || stats::median(per_text) == 1) "short" else if (all(small$share >= 50)) "person" else "other")
}
