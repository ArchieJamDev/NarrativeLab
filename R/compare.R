# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# How often words and groups of words are used, and by whom.
# -----------------------------------------------------------------------------
# Which words tell the groups apart, and by how much.
# ES: Qué palabras distinguen a los grupos, y cuánto.
#
# The usual keyness (G2, chi-square) takes every word as an independent observation. The words
# of one person are not: someone who repeats a word makes a "difference" between groups. In
# our simulations G2 calls 21 to 34 % of the words different when no group differs (validation/).
# Here the unit is the person: the interval is computed from the variation between people, and
# the test shuffles whole people between the groups or, to compare moments, the
# interviews within each person. G2 and chi-square stay as a description.
#
# ES: La keyness habitual toma cada palabra como una observación independiente. Las de una
# persona no lo son: alguien que repite una palabra crea una «diferencia» entre grupos. En
# nuestras simulaciones G2 declara distintas del 21 al 34 % de las palabras cuando ningún grupo
# difiere (validation/). Aquí la unidad es la persona: el intervalo sale de la variación
# entre personas, y la prueba baraja personas completas entre los grupos o, para comparar
# momentos, las entrevistas dentro de cada persona. G2 y chi-cuadrado quedan como descripción.
#
# None of these functions depends on jmvcore.
# ES: Ninguna de estas funciones depende de jmvcore.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# .nl_shuffles()
#
# Input: level - the group or moment of each document (integers from 1); people - whose it is;
#   within - shuffle inside each person (moments) instead of between people (groups); n -
#   how many; seed.
# Output: list(labels, exact). `labels` has a row per document and a column per
#   arrangement; the first column is the observed one. When there are no more than n
#   arrangements all of them are listed, and the test is exact.
# ES: Una columna por reparto; la primera es la observada. Si los repartos posibles no pasan de
# n se enumeran todos y la prueba es exacta.
# -----------------------------------------------------------------------------
.nl_shuffles <- function(level, people, within = FALSE, n = 4999, seed = 1234) {
    k <- max(level)
    if (within) {
        blocks <- split(seq_along(level), people)
        ways <- prod(factorial(lengths(blocks)))
        if (ways <= n + 1) {
            labels <- matrix(0L, length(level), ways)
            repeats <- 1
            for (block in blocks) {
                orders <- .nl_orders(level[block])
                labels[block, ] <- orders[, rep(rep(seq_len(ncol(orders)), each = repeats), length.out = ways)]
                repeats <- repeats * ncol(orders)
            }
            return(list(labels = labels, exact = TRUE))
        }
        block <- match(people, unique(people))
        draw <- function() {
            out <- integer(length(level))
            out[order(block, stats::runif(length(level)))] <- level[order(block)]
            out
        }
    } else {
        first <- !duplicated(people)
        whose <- match(people, people[first])
        own <- level[first]
        if (k == 2 && choose(length(own), sum(own == 1)) <= n + 1) {
            one <- utils::combn(length(own), sum(own == 1))
            labels <- matrix(2L, length(own), ncol(one))
            labels[cbind(c(one), rep(seq_len(ncol(one)), each = nrow(one)))] <- 1L
            same <- which(colSums(labels != own) == 0)
            return(list(labels = labels[whose, c(same, setdiff(seq_len(ncol(labels)), same)), drop = FALSE], exact = TRUE))
        }
        draw <- function() own[sample.int(length(own))][whose]
    }
    labels <- .nl_with_seed(seed, vapply(seq_len(n), function(i) as.integer(draw()), integer(length(level))))
    list(labels = cbind(as.integer(level), labels, deparse.level = 0), exact = FALSE)
}

# Every order of the values, the given one first.
# ES: Todos los órdenes de los valores, el dado primero.
.nl_orders <- function(x) {
    if (length(x) <= 1)
        return(matrix(x, length(x), 1))
    do.call(cbind, lapply(seq_along(x), function(i) rbind(x[i], .nl_orders(x[-i]), deparse.level = 0)))
}

# -----------------------------------------------------------------------------
# .nl_contrast()
#
# One group against the rest, for every word and every arrangement at once.
# Input: counts - documents by words (sparse); words - all the words of each document; people;
#   here - logical matrix, documents by arrangements: which documents are of the group; within.
# Output: list(a, b: the times; na, nb: the words said; diff: difference between the two
#   rates; se: its standard error from the variation between people), words by arrangements.
#
# The rate of a group is a ratio, all its uses over all its words, so its error is the one of
# a ratio estimator with the person as the unit: the residual of a person is what they said of
# the word minus what the rate predicts for the length of their text. In a comparison of
# moments, the residuals of the two moments of a person are subtracted first.
# The sums of squares are expanded so that every arrangement is one matrix product.
#
# ES: Un grupo frente al resto, para todas las palabras y todos los repartos a la vez. La tasa de
# un grupo es una razón, todos sus usos entre todas sus palabras, y su error es el de un
# estimador de razón con la persona como unidad: el residuo de una persona es lo que usó la
# palabra menos lo que predice la tasa para la longitud de su texto. Al comparar momentos se
# restan antes los residuos de los dos momentos de cada persona. Las sumas de cuadrados están
# desarrolladas para que cada reparto sea un producto de matrices.
# -----------------------------------------------------------------------------
.nl_contrast <- function(counts, words, people, here, within = FALSE) {
    z <- here + 0
    of <- function(m) unname(as.matrix(Matrix::crossprod(m, z)))
    each <- function(x) matrix(x, ncol(counts), ncol(z), byrow = TRUE)
    whole <- unname(Matrix::colSums(counts))
    a <- of(counts)
    b <- whole - a
    na <- each(colSums(z * words))
    nb <- sum(words) - na
    ra <- a / na
    rb <- b / nb
    squares <- counts^2
    by_words <- counts * words
    if (within) {
        # The two sides of a person, and their products.
        # ES: Los dos lados de una persona, y sus productos.
        person <- match(people, unique(people))
        total <- Matrix::sparseMatrix(person, seq_along(person), x = 1) %*% counts
        length_of <- as.numeric(rowsum(words, person, reorder = FALSE))
        alpha <- 1 / na + 1 / nb
        beta <- ra / na + rb / nb
        rest <- (Matrix::colSums(total^2) - 2 * rb * Matrix::colSums(total * length_of) + rb^2 * sum(length_of^2)) / nb^2
        with_total <- (of(counts * total[person, , drop = FALSE]) - rb * of(counts * length_of[person])) / nb
        length_total <- (of(total[person, , drop = FALSE] * words) - rb * each(colSums(z * words * length_of[person]))) / nb
        ss <- alpha^2 * of(squares) + beta^2 * each(colSums(z * words^2)) + rest - 2 * alpha * beta * of(by_words) -
            2 * alpha * with_total + 2 * beta * length_total
        m <- length(length_of)
        variance <- ss * m / (m - 1)
    } else {
        side <- function(own, squared, crossed, length2, rate, n, m)
            (squared - 2 * rate * crossed + rate^2 * length2) / n^2 * m / (m - 1)
        s <- of(squares)
        w <- of(by_words)
        l <- each(colSums(z * words^2))
        ma <- each(colSums(z))
        variance <- side(a, s, w, l, ra, na, ma) +
            side(b, Matrix::colSums(squares) - s, Matrix::colSums(by_words) - w, sum(words^2) - l, rb, nb, nrow(counts) - ma)
    }
    # What is left of a zero after rounding is a zero.
    # ES: Lo que queda de un cero tras el redondeo es un cero.
    variance[variance < 1e-12 * (ra^2 + rb^2)] <- 0
    list(a = a, b = b, na = na, nb = nb, diff = ra - rb, se = sqrt(variance))
}

# -----------------------------------------------------------------------------
# .nl_ratio()
#
# The size of the difference: how many times more, as a base-2 logarithm (1 is twice as much;
# -1, half), with an interval from the variation between people (jackknife: in the simulations it
# holds the true value 94 to 96 times in 100, and the usual approximation 90 to 96). When a group never
# uses the word, half a use stands for the zero and there is no interval.
# ES: El tamaño de la diferencia: cuántas veces más, en logaritmo de base 2 (1 es el doble; -1, la
# mitad), con un intervalo que sale de la variación entre personas (jackknife: en las simulaciones
# contiene el valor verdadero de 94 a 96 veces de cada 100). Si un grupo no usa nunca
# la palabra, medio uso hace de cero y no hay intervalo.
# -----------------------------------------------------------------------------
.nl_ratio <- function(counts, words, people, here, within = FALSE, level = 0.95) {
    y <- as.matrix(counts)
    a <- colSums(y[here, , drop = FALSE])
    b <- colSums(y[!here, , drop = FALSE])
    na <- sum(words[here])
    nb <- sum(words[!here])
    ratio <- log2((pmax(a, 0.5) / na) / (pmax(b, 0.5) / nb))
    # Jackknife: how much the ratio changes when each person is left out.
    # ES: Jackknife: cuánto cambia la razón al dejar fuera a cada persona.
    person <- match(people, unique(people))
    without <- function(rows, total) {
        mine <- matrix(0, max(person), ncol(y))
        sums <- rowsum(y[rows, , drop = FALSE], person[rows])
        mine[as.integer(rownames(sums)), ] <- sums
        said <- numeric(max(person))
        length_of <- rowsum(words[rows], person[rows])
        said[as.integer(rownames(length_of))] <- length_of
        log2(pmax(sweep(-mine, 2, total, "+"), 0.5) / (sum(words[rows]) - said))
    }
    spread <- function(x) (nrow(x) - 1) / nrow(x) * colSums(sweep(x, 2, colMeans(x))^2)
    left <- without(here, a)
    right <- without(!here, b)
    if (within) {
        variance <- spread(left - right)
        df <- max(person) - 1
    } else {
        m <- c(length(unique(person[here])), length(unique(person[!here])))
        va <- spread(left[unique(person[here]), , drop = FALSE])
        vb <- spread(right[unique(person[!here]), , drop = FALSE])
        variance <- va + vb
        df <- variance^2 / (va^2 / (m[1] - 1) + vb^2 / (m[2] - 1))
    }
    half <- stats::qt((1 + level) / 2, df) * sqrt(variance)
    half[a == 0 | b == 0] <- NA
    list(ratio = unname(ratio), lower = unname(ratio - half), upper = unname(ratio + half))
}

# -----------------------------------------------------------------------------
# .nl_keyness()
# G2 and chi-square of the 2 x 2 table of each word, as quanteda.textstats computes them
# without correction. They describe: their p would take every word as independent.
# ES: G2 y chi-cuadrado de la tabla 2 x 2 de cada palabra, como quanteda.textstats sin corrección.
# Describen: su p tomaría cada palabra como independiente.
# -----------------------------------------------------------------------------
.nl_keyness <- function(a, b, na, nb) {
    observed <- cbind(a, b, na - a, nb - b)
    uses <- a + b
    n <- na + nb
    expected <- cbind(uses * na, uses * nb, (n - uses) * na, (n - uses) * nb) / n
    parts <- ifelse(observed > 0, observed * log(observed / expected), 0)
    list(g2 = 2 * rowSums(parts), chi2 = rowSums((observed - expected)^2 / expected))
}

# -----------------------------------------------------------------------------
# .nl_compare()
#
# Input: counts - documents by words (sparse, all the words); words - all the words of each
#   document; people; level - factor, the group or moment of each document; within - moments
#   of the same people; min_count, min_people - which words are compared; adjust - "bh" (share
#   of false findings), "max" (any false finding) or "none"; ci; shuffles; seed; checkpoint -
#   called between blocks, so that jamovi can stop the calculation.
#   With `within` = FALSE each person has one document.
# Output: list(words, exact, arrangements, smallest). `words` has a row per word and contrast:
#   contrast (the level compared with the rest), term, a, b, rate_a, rate_b, people_a, people_b,
#   ratio, lower, upper, p, adjusted, g2, chi2. `smallest` is the lowest p these people allow.
#
# Which words are compared depends on the whole corpus, never on the groups, so the choice
# does not favour any difference. The statistic is the difference of rates divided by its
# error: a word of one person has a large error and does not stand out. Dividing also keeps the
# test right when the groups speak different amounts.
#
# ES: Qué palabras se comparan depende del corpus entero, nunca de los grupos, así que la elección no
# favorece ninguna diferencia. El estadístico es la diferencia de tasas dividida por su error:
# una palabra de una sola persona tiene un error grande y no destaca. Dividir mantiene
# además la prueba cuando los grupos hablan cantidades distintas.
# -----------------------------------------------------------------------------
.nl_compare <- function(counts, words, people, level, within = FALSE, min_count = 5, min_people = 3,
                        adjust = "bh", ci = 0.95, shuffles = 4999, seed = 1234, checkpoint = function() NULL) {
    level <- droplevels(as.factor(level))
    counts <- methods::as(counts, "CsparseMatrix")
    use <- Matrix::colSums(counts)
    users <- .nl_users(counts, people)
    counts <- counts[, use >= min_count & users >= min_people, drop = FALSE]
    # Two levels are one comparison. Between moments, the last against the first: more is an increase.
    # ES: Dos niveles son una comparación. Entre momentos, el último frente al primero: más es un aumento.
    contrasts <- if (nlevels(level) == 2) 1L + within else seq_len(nlevels(level))
    code <- as.integer(level)
    drawn <- .nl_shuffles(code, people, within, shuffles, seed)
    labels <- drawn$labels
    # A person without this moment, or with no other, says nothing about its change.
    # ES: Una persona sin este momento, o sin ningún otro, no informa de su cambio.
    rows_of <- function(g) {
        if (!within) return(seq_along(code))
        which(people %in% people[code == g] & people %in% people[code != g])
    }
    rows <- lapply(contrasts, rows_of)
    statistic <- function(i, columns) {
        r <- rows[[i]]
        x <- .nl_contrast(counts[r, , drop = FALSE], words[r], people[r], labels[r, columns, drop = FALSE] == contrasts[i], within)
        ifelse(x$diff == 0, 0, abs(x$diff) / x$se)
    }
    out <- do.call(rbind, lapply(seq_along(contrasts), function(i) {
        r <- rows[[i]]
        here <- code[r] == contrasts[i]
        x <- counts[r, , drop = FALSE]
        a <- Matrix::colSums(x[here, , drop = FALSE])
        b <- Matrix::colSums(x[!here, , drop = FALSE])
        na <- sum(words[r][here])
        nb <- sum(words[r][!here])
        data.frame(contrast = rep(levels(level)[contrasts[i]], ncol(x)), term = as.character(colnames(x)),
                   a = a, b = b, rate_a = 1000 * a / na, rate_b = 1000 * b / nb,
                   people_a = .nl_users(x[here, , drop = FALSE], people[r][here]),
                   people_b = .nl_users(x[!here, , drop = FALSE], people[r][!here]),
                   .nl_ratio(x, words[r], people[r], here, within, ci), .nl_keyness(a, b, na, nb),
                   row.names = NULL, stringsAsFactors = FALSE)
    }))
    if (ncol(counts) == 0)
        return(list(words = out, exact = drawn$exact, arrangements = ncol(labels), smallest = NA))
    seen <- unlist(lapply(seq_along(contrasts), function(i) statistic(i, 1L)))
    # Ties with the observed value count, also when rounding separates them.
    # ES: Los empates con el valor observado cuentan, también si el redondeo los separa.
    limit <- seen * (1 - 1e-9)
    larger <- larger_max <- numeric(length(seen))
    down <- order(seen)
    for (block in split(seq_len(ncol(labels)), ceiling(seq_len(ncol(labels)) / 250))) {
        checkpoint()
        found <- do.call(rbind, lapply(seq_along(contrasts), statistic, columns = block))
        larger <- larger + rowSums(found >= limit)
        if (adjust == "max") {
            # Westfall and Young: each word against the largest value among it and the weaker ones.
            # ES: Westfall y Young: cada palabra frente al mayor valor entre ella y las más débiles.
            top <- rep(0, length(block))
            for (j in down) {
                top <- pmax(top, found[j, ])
                larger_max[j] <- larger_max[j] + sum(top >= limit[j])
            }
        }
    }
    out$p <- larger / ncol(labels)
    out$adjusted <- switch(adjust, bh = stats::p.adjust(out$p, "BH"), none = out$p, max = {
        p <- larger_max / ncol(labels)
        p[rev(down)] <- cummax(p[rev(down)])
        p
    })
    list(words = out, exact = drawn$exact, arrangements = ncol(labels), smallest = .nl_smallest_p(code, people, within, ncol(labels)))
}

# How many people use each word.
# ES: Cuántas personas usan cada palabra.
.nl_users <- function(counts, people) {
    person <- match(people, unique(people))
    joined <- Matrix::sparseMatrix(person, seq_along(person), x = 1, dims = c(max(0, person), length(person))) %*% counts
    unname(Matrix::colSums(joined > 0))
}

# The lowest p that these people allow, however large the difference is.
# ES: La p más baja que permiten estas personas, por grande que sea la diferencia.
.nl_smallest_p <- function(code, people, within, arrangements) {
    ways <- if (within) prod(factorial(lengths(split(code, people)))) else {
        own <- code[!duplicated(people)]
        exp(lfactorial(length(own)) - sum(lfactorial(table(own))))
    }
    # Turning every difference round gives the same size when the two sides are alike.
    # ES: Invertir todas las diferencias da el mismo tamaño si los dos lados son iguales.
    mirror <- if (max(code) == 2 && (within || diff(range(table(code[!duplicated(people)]))) == 0)) 2 else 1
    max(mirror / ways, 1 / arrangements)
}

# -----------------------------------------------------------------------------
# .nl_similarity()
#
# How alike two groups talk: the cosine of their frequencies, from 0 (no word in common) to 1 (the
# same words in the same proportions). Its size depends on how much text there is, so it comes with
# the one of the same people shuffled: what would be seen with no difference.
# Input: as .nl_compare(). Output: a row per pair: one, two, cosine, shuffled (median), p.
# ES: Cuánto se parecen dos grupos al hablar: el coseno de sus frecuencias, de 0 (ninguna palabra en
# común) a 1 (las mismas palabras en la misma proporción). Su tamaño depende de cuánto texto hay,
# así que va con el de las mismas personas barajadas: lo que se vería sin ninguna diferencia.
# -----------------------------------------------------------------------------
.nl_similarity <- function(counts, people, level, within = FALSE, shuffles = 999, seed = 1234) {
    level <- droplevels(as.factor(level))
    counts <- methods::as(counts, "CsparseMatrix")
    labels <- .nl_shuffles(as.integer(level), people, within, shuffles, seed)$labels
    sums <- lapply(seq_len(nlevels(level)), function(g) as.matrix(Matrix::crossprod(counts, (labels == g) + 0)))
    pairs <- utils::combn(nlevels(level), 2)
    cosine <- apply(pairs, 2, function(p) {
        x <- sums[[p[1]]]
        y <- sums[[p[2]]]
        colSums(x * y) / sqrt(colSums(x^2) * colSums(y^2))
    })
    cosine <- matrix(cosine, ncol = ncol(pairs))
    data.frame(one = levels(level)[pairs[1, ]], two = levels(level)[pairs[2, ]], cosine = cosine[1, ],
               shuffled = apply(cosine, 2, stats::median, na.rm = TRUE),
               p = colMeans(sweep(cosine, 2, cosine[1, ] * (1 + 1e-9), "<=")), stringsAsFactors = FALSE)
}
