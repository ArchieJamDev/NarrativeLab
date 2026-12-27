# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# Guided constructs: how much each text speaks of what the user is looking for, with seededlda.
# ES: Constructos guiados: cuánto habla cada texto de lo que el usuario busca, con seededlda.
#
# The user writes some words of each construct (its seeds). The model starts from them, adds the words that are said with
# them and gives each text a part of every construct; the free topics gather the rest. Nothing of the calculation of seededlda
# is changed here. It draws random numbers, so it is made again with other seeds of the generator to see what depends on them.
# ES: El usuario escribe algunas palabras de cada constructo (sus semillas). El modelo parte de ellas, añade las que se dicen
# con ellas y da a cada texto una parte de cada constructo; los temas libres recogen el resto. Aquí no se cambia nada del
# cálculo de seededlda. Usa números al azar, así que se repite con otras semillas del generador para ver qué depende de ellas.
#
# None of these functions depends on jmvcore.
# ES: Ninguna de estas funciones depende de jmvcore.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# .nl_read_constructs()
#
# Input: written - list of list(name, words), as the user wrote them; unnamed - pattern for one without a name ("Construct %d").
# Output: list(seeds: named list of the words of each construct, in lower case, `*` for any ending; incomplete: names without words).
#   The words are single: a comma, a space or a new line separates them. Two constructs with one name are joined.
# ES: Las palabras de cada constructo, en minúsculas; el asterisco vale por cualquier terminación. Son palabras sueltas: las separa una
# coma, un espacio o una línea. Dos constructos con el mismo nombre se unen.
# -----------------------------------------------------------------------------
.nl_read_constructs <- function(written, unnamed = "%d") {
    text <- function(x) if (is.null(x)) "" else trimws(as.character(x))
    names <- vapply(written, function(one) text(one$name), "")
    words <- lapply(written, function(one) unique(gsub("\\*+", "*", unlist(strsplit(.nl_search_terms(text(one$words)), "\\s+")))))
    words <- lapply(words, function(x) x[grepl("[\\p{L}\\p{N}]", x, perl = TRUE)])
    full <- lengths(words) > 0
    names[full & !nzchar(names)] <- sprintf(unnamed, which(full & !nzchar(names)))
    seeds <- lapply(split(words[full], factor(names[full], unique(names[full]))), function(x) unique(unlist(x)))
    list(seeds = seeds, incomplete = setdiff(names[!full & nzchar(names)], names(seeds)))
}

# -----------------------------------------------------------------------------
# .nl_found_constructs()
# A construct with no seed word in the texts has no score that means anything: it is left out of the model.
# Input: seeds - named list of the words of each construct; at - .nl_seed_words(seeds, words of the texts).
# Output: list(seeds, at: the constructs with some seed found; lost: data.frame(name, wrote) of the others).
# ES: Un constructo sin ninguna palabra semilla en los textos no tiene una puntuación que signifique algo: queda fuera del modelo.
# -----------------------------------------------------------------------------
.nl_found_constructs <- function(seeds, at) {
    found <- vapply(at, function(one) sum(lengths(one)) > 0, TRUE)
    list(seeds = seeds[found], at = at[found], lost = data.frame(name = names(seeds)[!found], wrote = unname(lengths(seeds)[!found]), stringsAsFactors = FALSE))
}

# -----------------------------------------------------------------------------
# .nl_construct_counts()
# Pieces by words, as .nl_segment_counts(), but a word that the user wrote is always kept, also when few pieces have it. The rows say
#   which text each one is of (quanteda::docid()): seededlda's sequential version needs it to know which sentence goes before.
# ES: Trozos por palabras, pero una palabra que escribió el usuario siempre se conserva, aunque la tengan pocos trozos. Las filas
# dicen de qué texto es cada una: la versión secuencial de seededlda lo necesita para saber qué frase va antes.
# -----------------------------------------------------------------------------
.nl_construct_counts <- function(pieces, seeds, stop_words = character(), remove_numbers = TRUE, min_segments = 3) {
    counts <- .nl_segment_counts(pieces, setdiff(stop_words, unlist(seeds)), remove_numbers, 1)
    keep <- quanteda::docfreq(counts) >= min_segments
    keep[unique(unlist(.nl_seed_words(seeds, quanteda::featnames(counts))))] <- TRUE
    counts <- counts[, keep]
    counts@docvars$docid_ <- factor(pieces$doc, unique(pieces$doc))
    counts
}

# The positions of the words that each seed finds: a list per construct, with a vector per seed.
# ES: Las posiciones de las palabras que encuentra cada semilla: una lista por constructo, con un vector por semilla.
.nl_seed_words <- function(seeds, words) lapply(seeds, function(patterns)
    stats::setNames(lapply(patterns, function(pattern) grep(utils::glob2rx(pattern, trim.head = FALSE), words, perl = TRUE)), patterns))

# -----------------------------------------------------------------------------
# .nl_constructs()
#
# Input: counts - .nl_construct_counts(); seeds; residual - free topics; gamma - how much each segment takes from the one before
#   (0: nothing); seed.
# Output: list(share: pieces by constructs and free topics, NA for a piece without words; word: the probability of each word in
#   each one), or NULL when there are fewer than two things to share the texts among, or no text.
# ES: La parte de cada constructo y tema libre en cada trozo (NA sin palabras) y la probabilidad de cada palabra en cada uno. NULL
# si no hay al menos dos cosas entre las que repartir los textos, o no hay textos.
# -----------------------------------------------------------------------------
.nl_constructs <- function(counts, seeds, residual = 1, gamma = 0, weight = 0.01, seed = 1234) {
    used <- which(quanteda::rowSums(counts) > 0)
    if (length(seeds) + residual < 2 || length(used) < 2)
        return(NULL)
    dictionary <- quanteda::dictionary(stats::setNames(lapply(seeds, as.character), sprintf("c%03d", seq_along(seeds))), tolower = FALSE)
    made <- .nl_with_seed(seed, seededlda::textmodel_seededlda(
        counts[used, ], dictionary, residual = residual, gamma = gamma, weight = weight, verbose = FALSE))
    share <- matrix(NA_real_, nrow(counts), ncol(made$theta))
    share[used, ] <- made$theta
    word <- made$phi
    rownames(word) <- NULL
    list(share = share, word = word)
}

# -----------------------------------------------------------------------------
# .nl_construct_runs()
#
# seededlda draws random numbers, and in some runs a construct loses its seeds: another one, or a free topic, takes them. So the model is
# made with `seed` and `times` more, seed + 1, seed + 2 and so on, and the run kept is the one that most resembles the others. It is one
# of the runs of seededlda, not a mean: with its seed the same numbers come out.
# Output: list(share, word, scores: documents by constructs, 0 to 100; used: its seed; steady: for each construct, the mean
#   correlation between its scores and the ones of the other runs; low: the lowest one), or NULL as .nl_constructs(). Without
#   repetitions, steady and low are NULL. A construct that does not change from one text to another has no correlation, and counts as 0.
# ES: seededlda usa números al azar, y en algunas ejecuciones un constructo pierde sus semillas: se las lleva otro, o un tema libre. Por
# eso el modelo se hace con `seed` y con `times` más, y se conserva la ejecución que más se parece a las otras. Es una de las
# ejecuciones de seededlda y no un promedio: con su semilla salen los mismos números. Salida: además, la correlación media de cada
# constructo con las demás ejecuciones y la más baja.
# -----------------------------------------------------------------------------
.nl_construct_runs <- function(counts, seeds, residual, gamma, weight, unit, n, times = 10, seed = 1234, checkpoint = function() NULL) {
    size <- quanteda::rowSums(counts)
    runs <- list()
    for (i in 0:times) {
        checkpoint()
        made <- .nl_constructs(counts, seeds, residual, gamma, weight, seed + i)
        if (is.null(made))
            return(NULL)
        runs[[i + 1]] <- c(made, list(scores = 100 * .nl_unit_scores(made$share, size, unit, n), used = seed + i))
    }
    known <- !is.na(runs[[1]]$scores[, 1])
    if (times < 1 || sum(known) < 3)
        return(runs[[1]])
    # r: runs by runs, for each construct.
    # ES: r: ejecuciones por ejecuciones, para cada constructo.
    r <- lapply(seq_along(seeds), function(k) {
        x <- vapply(runs, function(run) run$scores[known, k], numeric(sum(known)))
        r <- suppressWarnings(stats::cor(x))
        r[is.na(r)] <- 0
        diag(r) <- NA
        r
    })
    best <- which.max(rowMeans(Reduce(`+`, r), na.rm = TRUE))
    c(runs[[best]], list(steady = vapply(r, function(x) mean(x[best, ], na.rm = TRUE), 0), low = vapply(r, function(x) min(x[best, ], na.rm = TRUE), 0)))
}
.nl_correlation <- function(x, y) if (stats::sd(x) > 0 && stats::sd(y) > 0) stats::cor(x, y) else 0

# -----------------------------------------------------------------------------
# .nl_seed_table()
# Output: a row per seed: class, seed, words (positions of what it finds, a list), found (names of the first ones), times, texts (pieces),
#   people; and two: the seed finds a word that is also a seed of another construct.
# ES: Una fila por semilla: las palabras que encuentra, cuántas veces, en cuántos trozos y personas, y si alguna es también semilla de
# otro constructo.
# -----------------------------------------------------------------------------
.nl_seed_table <- function(counts, seeds, people) {
    at <- .nl_seed_words(seeds, quanteda::featnames(counts))
    uses <- quanteda::colSums(counts)
    rows <- do.call(rbind, lapply(seq_along(at), function(class) do.call(rbind, lapply(names(at[[class]]), function(seed) {
        words <- at[[class]][[seed]]
        words <- words[order(-uses[words])]
        pieces <- which(quanteda::rowSums(counts[, words]) > 0)
        data.frame(class = class, seed = seed, found = paste(utils::head(quanteda::featnames(counts)[words], 5), collapse = ", "),
                   words = length(words), times = as.integer(sum(uses[words])), people = length(unique(people[pieces])),
                   two = any(words %in% unlist(at[-class])), stringsAsFactors = FALSE)
    }))))
    rows
}

# -----------------------------------------------------------------------------
# .nl_construct_table()
#
# Input: found - list(share, word, scores); counts; at - .nl_seed_words(); unit - the document of each piece; people - whose each piece is.
# Output: a row per construct and free topic: percent (of all that was said), wrote and seeds (seeds written and found), people
#   (who say some seed), share (the largest part of the construct that is of one person, %), who, and direct: the correlation between
#   the score of the texts and the percentage of their words that are seeds. NA in a free topic for what depends on the seeds.
# ES: Una fila por constructo y tema libre: qué parte es de todo lo dicho, semillas escritas y encontradas, personas que dicen alguna, la
# parte mayor de una sola persona, quién, y la correlación entre la puntuación de los textos y el porcentaje de sus palabras que son
# semillas.
# -----------------------------------------------------------------------------
.nl_construct_table <- function(found, counts, at, unit, people) {
    size <- quanteda::rowSums(counts)
    said <- ifelse(is.na(found$share), 0, found$share) * size
    by_person <- rowsum(said, people)
    n <- nrow(found$scores)
    total <- c(rowsum(c(size, rep(0, n)), c(unit, seq_len(n))))
    known <- !is.na(found$scores[, 1])
    table <- data.frame(class = seq_len(ncol(said)), percent = 100 * colSums(said) / sum(said), wrote = NA_integer_, seeds = NA_integer_, people = NA_integer_,
                        share = 100 * apply(by_person, 2, max) / colSums(said), who = as.integer(rownames(by_person)[apply(by_person, 2, which.max)]), direct = NA_real_,
                        row.names = NULL)
    for (k in seq_along(at)) {
        uses <- quanteda::rowSums(counts[, unique(unlist(at[[k]]))])
        table$wrote[k] <- length(at[[k]])
        table$seeds[k] <- sum(lengths(at[[k]]) > 0)
        table$people[k] <- length(unique(people[uses > 0]))
        rate <- c(rowsum(c(uses, rep(0, n)), c(unit, seq_len(n)))) / total
        if (sum(known) > 2)
            table$direct[k] <- .nl_correlation(found$scores[known, k], rate[known])
    }
    table
}

# -----------------------------------------------------------------------------
# .nl_thirds()
#
# How much of each construct there is at the beginning, in the middle and at the end of each text, which is cut into segments.
# Input: share, size - of the pieces; unit - the document of each one, in the order of the text.
# Output: list(scores: three rows per document (all the beginnings, all the middles, all the ends), NA for a document with fewer than
#   three segments with words; unit, third).
# ES: Cuánto hay de cada constructo al principio, en medio y al final de cada texto. Tres filas por documento; NA si tiene menos de
# tres segmentos con palabras.
# -----------------------------------------------------------------------------
.nl_thirds <- function(share, size, unit, n) {
    use <- !is.na(share[, 1])
    place <- stats::ave(as.numeric(use), unit, FUN = cumsum)
    count <- stats::ave(as.numeric(use), unit, FUN = sum)
    third <- pmin(3, floor(3 * (place - 0.5) / count) + 1)
    use <- use & count >= 3
    list(scores = 100 * .nl_unit_scores(share[use, , drop = FALSE], size[use], unit[use] + n * (third[use] - 1), 3 * n),
         unit = rep(seq_len(n), 3), third = factor(rep(1:3, each = n)))
}

# -----------------------------------------------------------------------------
# .nl_within()
# The change from the start to the end of the texts, by people. Output: list(rows: class, start, middle, end, estimate, lower, upper, p,
#   adjusted (Holm); people), the last five NA with fewer than four people; NULL when no text has three segments with words.
# ES: El cambio del principio al final de los textos, por personas. NA en lo probado con menos de cuatro personas; NULL si ningún texto
# tiene tres segmentos con palabras.
# -----------------------------------------------------------------------------
.nl_within <- function(thirds, people, shuffles = 4999, seed = 1234, width = 95) {
    known <- !is.na(thirds$scores[, 1])
    if (!any(known))
        return(NULL)
    who <- people[thirds$unit]
    # Each person, one mean for each third.
    # ES: Cada persona, una media por cada tercio.
    by <- lapply(1:3, function(third) {
        use <- known & thirds$third == third
        rowsum(thirds$scores[use, , drop = FALSE], who[use]) / c(table(who[use]))
    })
    rows <- data.frame(class = seq_len(ncol(by[[1]])), start = colMeans(by[[1]]), middle = colMeans(by[[2]]), end = colMeans(by[[3]]), row.names = NULL)
    rows$estimate <- rows$end - rows$start
    tested <- if (nrow(by[[1]]) >= 4) .nl_effect_test(unname(by[[3]] - by[[1]]), shuffles = shuffles, seed = seed, width = width)
    rows[c("lower", "upper", "p")] <- if (is.null(tested)) NA_real_ else tested[order(tested$score), c("lower", "upper", "p")]
    rows$adjusted <- stats::p.adjust(rows$p, "holm")
    list(rows = rows, people = nrow(by[[1]]))
}
