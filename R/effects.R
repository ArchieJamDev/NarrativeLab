# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# What moves with a score: the variables of the people and the time, tested by people.
# ES: Qué se mueve con una puntuación: las variables de las personas y el tiempo, probadas por personas.
#
# A topic or a construct gives each document a score. Two interviews of one person are not two people, so the variables
# of the people are tested on one mean per person, and the moments on the change of each person. The p comes from
# shuffling people: what the other variables explain stays in place and only the rest is shuffled (Freedman and
# Lane, 1983), which allows several variables and their interactions without supposing a normal distribution. The
# interval is the one of a linear model with errors of type HC3, which do not suppose equal variances.
# ES: Un tema o un constructo da a cada documento una puntuación. Dos entrevistas de una persona no son dos
# personas: las variables de las personas se prueban con una media por persona, y los momentos, con el cambio de cada una.
# La p sale de barajar personas: lo que explican las demás variables queda en su sitio y solo se baraja el resto
# (Freedman y Lane, 1983), lo que admite varias variables y sus interacciones sin suponer una distribución normal. El
# intervalo es el de un modelo lineal con errores HC3, que no suponen varianzas iguales.
#
# None of these functions depends on jmvcore.
# ES: Ninguna de estas funciones depende de jmvcore.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# .nl_effect_columns()
#
# Input: data - a row per person: factors and numbers, without missing values; interaction - cross the first variable
#   with each of the others.
# Output: list(x, info). x has a centred column per contrast: each level against the first one, and a number divided by
#   its standard deviation. As the columns are centred, with an interaction the effect of a variable is still the one at the mean
#   of the others. info has a row per column: variable, level, base (of the first variable), spread (of a number), with,
#   with_level, with_base, with_spread; "" or NA where it does not apply.
# ES: Una columna centrada por contraste: cada nivel frente al primero, y un número dividido por su desviación típica. Al
# estar centradas, con una interacción el efecto de una variable sigue siendo el que tiene en la media de las demás.
# -----------------------------------------------------------------------------
.nl_effect_columns <- function(data, interaction = FALSE) {
    one <- lapply(names(data), function(name) {
        value <- data[[name]]
        if (is.factor(value)) {
            value <- droplevels(value)
            if (nlevels(value) < 2)
                return(NULL)
            return(list(x = vapply(levels(value)[-1], function(l) as.numeric(value == l), numeric(length(value))),
                        info = data.frame(variable = name, level = levels(value)[-1], base = levels(value)[1], spread = NA_real_, stringsAsFactors = FALSE)))
        }
        spread <- stats::sd(value)
        if (is.na(spread) || spread == 0)
            return(NULL)
        list(x = matrix(value / spread), info = data.frame(variable = name, level = "", base = "", spread = spread, stringsAsFactors = FALSE))
    })
    names(one) <- names(data)
    one <- Filter(Negate(is.null), one)
    if (length(one) == 0)
        return(NULL)
    centre <- function(x) sweep(x, 2, colMeans(x))
    x <- centre(do.call(cbind, lapply(one, `[[`, "x")))
    info <- do.call(rbind, lapply(one, `[[`, "info"))
    info[c("with", "with_level", "with_base")] <- ""
    info$with_spread <- NA_real_
    whose <- info$variable
    if (interaction && length(one) > 1) {
        pairs <- expand.grid(a = which(whose == names(one)[1]), b = which(whose != names(one)[1]))
        crossed <- info[pairs$a, ]
        crossed[c("with", "with_level", "with_base", "with_spread")] <- info[pairs$b, c("variable", "level", "base", "spread")]
        x <- cbind(x, centre(x[, pairs$a, drop = FALSE] * x[, pairs$b, drop = FALSE]))
        info <- rbind(info, crossed)
    }
    rownames(info) <- NULL
    list(x = unname(x), info = info)
}

# -----------------------------------------------------------------------------
# .nl_effect_test()
#
# Input: y - people by scores; x - .nl_effect_columns()$x, or a matrix without columns to test only the mean.
# Output: a row per column of x and score: column, score, estimate, lower, upper, p. With no columns, whether
#   the mean of each score is zero: the signs are changed instead of shuffling (the change of each person between two moments).
#   NULL when there are fewer than 3 people more than columns, or two columns say the same.
# ES: Una fila por columna de x y puntuación. Sin columnas, si la media de cada puntuación es cero: se cambian los signos en
# lugar de barajar (el cambio de cada persona entre dos momentos). NULL si no hay al menos 3 personas más que
# columnas, o si dos columnas dicen lo mismo.
# -----------------------------------------------------------------------------
.nl_effect_test <- function(y, x = matrix(0, nrow(y), 0), shuffles = 4999, seed = 1234, width = 95) {
    n <- nrow(y)
    full <- cbind(1, x)
    q <- qr(full)
    free <- n - ncol(full)
    if (free < 3 || q$rank < ncol(full))
        return(NULL)
    beta <- qr.coef(q, y)
    left <- qr.resid(q, y)
    inverse <- chol2inv(qr.R(q))
    lever <- pmin(rowSums(qr.Q(q)^2), 1 - 1e-8)
    each <- full %*% inverse
    error <- sqrt(crossprod(each^2, (left / (1 - lever))^2))
    reach <- stats::qt(0.5 + width / 200, free) * error
    signs <- ncol(x) == 0
    # The observed arrangement is the first one of each test.
    # ES: El reparto observado es el primero de cada prueba.
    drawn <- .nl_with_seed(seed, if (signs) cbind(1, matrix(sample(c(-1, 1), n * shuffles, TRUE), n))
                           else cbind(seq_len(n), vapply(seq_len(shuffles), function(i) sample.int(n), integer(n))))
    basis <- qr.Q(q)
    tested <- if (signs) 1L else seq_len(ncol(x)) + 1L
    rows <- lapply(tested, function(j) {
        others <- full[, -j, drop = FALSE]
        own <- if (signs) full[, 1] else qr.resid(qr(others), full[, j])
        rest <- if (signs) y else qr.resid(qr(others), y)
        p <- vapply(seq_len(ncol(y)), function(k) {
            moved <- if (signs) drawn * rest[, k] else matrix(rest[drawn, k], n)
            fitted <- colSums(own * moved)^2 / sum(own^2)
            error <- pmax(colSums(moved^2) - colSums(crossprod(basis, moved)^2), 0)
            stat <- fitted / pmax(error, 1e-12)
            mean(stat >= stat[1] * (1 - 1e-9))
        }, 0)
        data.frame(column = if (signs) 0L else j - 1L, score = seq_len(ncol(y)), estimate = beta[j, ],
                   lower = beta[j, ] - reach[j, ], upper = beta[j, ] + reach[j, ], p = p)
    })
    out <- do.call(rbind, rows)
    rownames(out) <- NULL
    out
}

# -----------------------------------------------------------------------------
# .nl_effects()
#
# Input: scores - documents by topics or constructs (0 to 100; NA rows are left out); people - whose each document is;
#   data - a row per document with the variables of the people, or NULL; moment - factor, or NULL; interaction.
# Output: list(rows, people, moments, dropped, why). rows: kind ("people", "change", "change_by"), the columns of
#   .nl_effect_columns(), from, to (the moments), score, estimate, lower, upper, p and adjusted (Holm, over the rows of each question: a variable, a crossing or a change).
#   "change" is the last moment less the first, and each one in between less the first; "change_by" is whether that
#   change differs with the variables. people - people used; dropped - people without a value in some variable.
# ES: kind: "people", las variables de las personas; "change", cada momento menos el primero; "change_by", si ese cambio
# difiere según las variables. La corrección de Holm es sobre las filas de cada pregunta: una variable, un cruce o un cambio.
# -----------------------------------------------------------------------------
.nl_effects <- function(scores, people, data = NULL, moment = NULL, interaction = FALSE, shuffles = 4999, seed = 1234, width = 95) {
    known <- !is.na(scores[, 1])
    scores <- scores[known, , drop = FALSE]
    people <- people[known]
    ids <- unique(people)
    place <- match(people, ids)
    own <- if (!is.null(data)) data[known, , drop = FALSE][match(ids, people), , drop = FALSE]
    whole <- if (is.null(own)) rep(TRUE, length(ids)) else stats::complete.cases(own)
    shown <- function(found, info, kind, from = "", to = "") if (!is.null(found)) {
        if (is.null(info))
            info <- data.frame(variable = "", level = "", base = "", spread = NA_real_, with = "", with_level = "", with_base = "",
                               with_spread = NA_real_, stringsAsFactors = FALSE)
        cbind(kind = kind, info[pmax(found$column, 1), ], from = from, to = to, found[-1], stringsAsFactors = FALSE)
    }
    rows <- NULL
    why <- character()
    between <- function(y, use, kind, from = "", to = "") {
        columns <- .nl_effect_columns(own[use, , drop = FALSE], interaction)
        if (is.null(columns))
            return(NULL)
        found <- .nl_effect_test(y, columns$x, shuffles, seed, width)
        if (is.null(found)) why <<- union(why, if (sum(use) < ncol(columns$x) + 4) "few" else "same")
        shown(found, columns$info, kind, from, to)
    }
    if (!is.null(own)) {
        means <- rowsum(scores, place) / tabulate(place)
        rows <- between(means[whole, , drop = FALSE], whole, "people")
    }
    moments <- NULL
    if (!is.null(moment)) {
        moment <- droplevels(moment[known])
        moments <- levels(moment)
        for (later in moments[-1]) {
            of <- function(level) match(seq_along(ids), place[moment == level])
            first <- scores[moment == moments[1], , drop = FALSE][of(moments[1]), , drop = FALSE]
            change <- scores[moment == later, , drop = FALSE][of(later), , drop = FALSE] - first
            both <- !is.na(change[, 1])
            found <- if (sum(both) > 0) .nl_effect_test(change[both, , drop = FALSE], shuffles = shuffles, seed = seed, width = width)
            if (is.null(found)) why <- union(why, "few_moments")
            rows <- rbind(rows, shown(found, NULL, "change", moments[1], later))
            if (!is.null(own) && any(both & whole))
                rows <- rbind(rows, between(change[both & whole, , drop = FALSE], both & whole, "change_by", moments[1], later))
        }
    }
    if (!is.null(rows)) {
        rows$adjusted <- stats::ave(rows$p, rows$kind, rows$to, rows$variable, rows$with, FUN = function(p) stats::p.adjust(p, "holm"))
        rownames(rows) <- NULL
    }
    list(rows = rows, people = length(ids), moments = moments, dropped = sum(!whole), why = why)
}

# -----------------------------------------------------------------------------
# .nl_effect_names()
# Output: rows with variable_shown and contrast, as they are written in the table; and question, the rows that ask the same thing.
#   time - how the moments are called.
# ES: Las filas con la variable y el contraste tal como se escriben en la tabla, y la pregunta a la que responde cada una.
# -----------------------------------------------------------------------------
.nl_effect_names <- function(rows, txt, time) {
    one <- function(level, base, spread) if (nzchar(level)) sprintf(txt("minus"), level, base) else sprintf(txt("one_sd"), format(signif(spread, 3)))
    named <- lapply(seq_len(nrow(rows)), function(i) {
        r <- rows[i, ]
        crossed <- function(a, b, key = "crossed") sprintf(txt(key), a, b)
        own <- if (nzchar(r$variable)) one(r$level, r$base, r$spread)
        if (nzchar(r$with))
            own <- crossed(own, one(r$with_level, r$with_base, r$with_spread))
        variable <- if (nzchar(r$with)) crossed(r$variable, r$with, "crossed_names") else r$variable
        if (r$kind == "people")
            return(c(variable, own))
        change <- sprintf(txt("minus"), r$to, r$from)
        if (r$kind == "change") c(time, change) else c(crossed(variable, time, "crossed_names"), crossed(own, change))
    })
    rows$variable_shown <- vapply(named, `[`, "", 1)
    rows$contrast <- vapply(named, `[`, "", 2)
    rows$question <- match(paste(rows$variable_shown, rows$to), unique(paste(rows$variable_shown, rows$to)))
    rows
}

# -----------------------------------------------------------------------------
# .nl_doc_variables()
# The variables of the people for each document: the group of each one, or the mean of a number. NULL without variables.
# ES: Las variables de las personas para cada documento: su grupo, o la media de un número.
# -----------------------------------------------------------------------------
.nl_doc_variables <- function(data, names, rows, n) {
    if (length(names) == 0 || is.null(rows))
        return(NULL)
    doc <- unlist(rows)
    out <- lapply(names, function(name) {
        value <- data[[name]]
        if (!is.numeric(value))
            return(.nl_doc_groups(value, rows, n)$group)
        each <- rep(as.numeric(value), length(rows))
        known <- !is.na(doc) & !is.na(each)
        as.numeric(tapply(each[known], factor(doc[known], seq_len(n)), mean))
    })
    as.data.frame(stats::setNames(out, names), optional = TRUE, stringsAsFactors = FALSE)
}

# How many rows the table will have, known from the options and the levels.
# ES: Cuántas filas tendrá la tabla, que se sabe por las opciones y los niveles.
.nl_effect_size <- function(data, names, interaction, moments) {
    each <- vapply(names, function(name) if (is.numeric(data[[name]])) 1L else max(nlevels(as.factor(data[[name]])) - 1L, 0L), 0L)
    one <- sum(each) + if (interaction && length(each) > 1) each[[1]] * sum(each[-1]) else 0
    later <- max(moments - 1, 0)
    one * (1 + later) + later
}
