# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# Topics and Variables: the topics are the ones of stm, the calculation can be stopped, and the test by people finds
# what is there and nothing else.
# ES: Temas y variables: los temas son los de stm, el cálculo se puede detener y la prueba por personas encuentra lo que
# hay y nada más.
# -----------------------------------------------------------------------------

ns <- asNamespace("NarrativeLab")
data <- utils::read.csv(test_path("..", "..", "data", "narrativelab_respuestas_es.csv"), fileEncoding = "UTF-8-BOM", stringsAsFactors = TRUE)
docs <- ns$.nl_documents(as.character(data$respuesta))
pieces <- ns$.nl_pieces(docs$text)
counts <- ns$.nl_segment_counts(pieces, ns$.nl_stopwords("es"))
people <- seq_along(docs$text)
found <- ns$.nl_topics(counts, 5)
restart <- structure(class = c("error", "condition"), list(message = "restart", call = NULL, code = "restart"))

test_that("the topics are the ones of stm with the same seed", {
    used <- quanteda::rowSums(counts) > 0
    corpus <- quanteda::convert(counts[used, ], to = "stm")
    own <- withr::with_preserve_seed(stm::stm(corpus$documents, corpus$vocab, K = 5, init.type = "Spectral", seed = 1234, verbose = FALSE))
    expect_equal(found$share[used, ], unname(own$theta))
    expect_equal(unname(found$word), unname(exp(own$beta$logbeta[[1]])[, match(colnames(found$word), own$vocab)]))
    words <- ns$.nl_topic_words(found, counts, people, 7)
    expect_equal(matrix(words$term, 5, byrow = TRUE), unname(stm::labelTopics(own, n = 7)$prob))
    frex <- ns$.nl_topic_words(found, counts, people, 5, "own")
    expect_equal(matrix(frex$term, 5, byrow = TRUE), unname(stm::labelTopics(own, n = 5)$frex))
    table <- ns$.nl_topic_table(found, quanteda::rowSums(counts), people)
    expect_equal(table$coherence, stm::semanticCoherence(own, corpus$documents))
    expect_equal(table$exclusivity, stm::exclusivity(own))
})

test_that("the five topics put in the answers are found", {
    truth <- data$tema_introducido[docs$row_doc > 0 & !is.na(docs$row_doc)]
    cross <- table(max.col(found$share[!is.na(found$share[, 1]), ]), truth[!is.na(found$share[, 1])])
    expect_gt(sum(apply(cross, 1, max)) / sum(cross), 0.8)
    expect_length(unique(apply(cross, 1, which.max)), 5)
})

test_that("jamovi can stop the model in the middle, and too few texts give no topics", {
    calls <- 0
    expect_error(ns$.nl_topics(counts, 5, checkpoint = function() if ((calls <<- calls + 1) == 2) stop(restart)), "restart")
    expect_equal(calls, 2)
    expect_null(ns$.nl_topics(counts[1:4, ], 5))
})

test_that("the score of a text is the mean of its segments by their words", {
    share <- rbind(c(1, 0), c(0, 1), c(NA, NA), c(0.5, 0.5))
    expect_equal(ns$.nl_unit_scores(share, c(30, 10, 0, 5), c(1, 1, 1, 3), 3), rbind(c(0.75, 0.25), c(NA, NA), c(0.5, 0.5)))
})

test_that("the pairs of topics are the ones with the largest total", {
    value <- rbind(c(9, 8, 0), c(9, 1, 0), c(0, 0, 3))
    expect_equal(ns$.nl_pair_up(value), c(8, 9, 3))
})

test_that("firm topics return without some people, and invented words do not", {
    steady <- ns$.nl_topic_steady(found, counts, people, 5)
    expect_true(all(steady > 6 & steady <= 10))
    noise <- withr::with_seed(1, matrix(stats::rpois(60 * 200, 0.15), 60, dimnames = list(NULL, sprintf("w%03d", 1:200))))
    noise <- quanteda::as.dfm(noise)
    expect_lt(mean(ns$.nl_topic_steady(ns$.nl_topics(noise, 5), noise, 1:60, 5)), 5)
    expect_null(ns$.nl_topic_steady(found, counts, rep(1:5, length.out = nrow(counts)), 5))
})

# -----------------------------------------------------------------------------
# The variables and the time
# ES: Las variables y el tiempo
# -----------------------------------------------------------------------------
invented <- withr::with_seed(3, {
    n <- 40
    g <- factor(rep(c("a", "b"), n / 2))
    age <- stats::rnorm(n, 40, 10)
    list(data = data.frame(g = g, age = age), y = cbind(50 + 8 * (g == "b") + stats::rnorm(n, 0, 6), 20 + 0.6 * age + stats::rnorm(n, 0, 5), stats::rnorm(n, 30, 5)))
})

test_that("the differences are the ones of a linear model, with HC3 errors", {
    rows <- ns$.nl_effects(invented$y, 1:40, invented$data, shuffles = 199)$rows
    z <- invented$data$age / stats::sd(invented$data$age)
    for (k in 1:3) {
        model <- stats::lm(invented$y[, k] ~ invented$data$g + z)
        mine <- rows[rows$score == k, ]
        expect_equal(mine$estimate, unname(stats::coef(model)[-1]))
        x <- stats::model.matrix(model)
        bread <- solve(crossprod(x))
        error <- sqrt(diag(bread %*% crossprod(x * stats::residuals(model) / (1 - stats::hatvalues(model))) %*% bread))[-1]
        expect_equal(mine$upper - mine$estimate, unname(stats::qt(0.975, 37) * error))
    }
    expect_lt(rows$adjusted[rows$score == 1 & rows$variable == "g"], 0.05)
    expect_lt(rows$adjusted[rows$score == 2 & rows$variable == "age"], 0.05)
    expect_gt(rows$adjusted[rows$score == 3 & rows$variable == "g"], 0.05)
})

test_that("with one variable of two groups, the p is the one of shuffling people", {
    rows <- ns$.nl_effects(invented$y[1:8, ], 1:8, invented$data[1:8, "g", drop = FALSE], shuffles = 9999)$rows
    exact <- ns$.nl_class_test(invented$y[1:8, ], invented$data$g[1:8], 1:8, shuffles = 9999)
    expect_equal(rows$p, exact$p, tolerance = 0.03)
})

test_that("repeating the texts of each person adds no evidence", {
    once <- ns$.nl_effects(invented$y, 1:40, invented$data, shuffles = 199)$rows
    many <- ns$.nl_effects(invented$y[rep(1:40, each = 5), ], rep(1:40, each = 5), invented$data[rep(1:40, each = 5), ], shuffles = 199)$rows
    expect_equal(many, once)
})

test_that("time is compared inside each person, and also by group", {
    y <- withr::with_seed(4, {
        base <- matrix(stats::rnorm(30, 40, 15), 30, 2)
        rbind(base, base + cbind(5 + 10 * rep(0:1, 15), 0) + stats::rnorm(60))
    })
    moment <- factor(rep(c("before", "after"), each = 30), c("before", "after"))
    found <- ns$.nl_effects(y, rep(1:30, 2), data.frame(g = factor(rep(rep(c("a", "b"), 15), 2))), moment, shuffles = 999)
    change <- found$rows[found$rows$kind == "change" & found$rows$score == 1, ]
    expect_equal(change$estimate, mean(y[31:60, 1] - y[1:30, 1]))
    expect_equal(c(change$lower, change$upper), as.numeric(stats::t.test(y[31:60, 1], y[1:30, 1], paired = TRUE)$conf.int), tolerance = 0.02)
    by <- found$rows[found$rows$kind == "change_by", ]
    expect_equal(by$estimate[1], 10, tolerance = 0.15)
    expect_true(by$adjusted[1] < 0.05 && by$adjusted[2] > 0.05)
})

test_that("a crossing is found, and what cannot be calculated is said", {
    y <- invented$y
    y[, 3] <- y[, 3] + 8 * (invented$data$g == "b") * scale(invented$data$age)[, 1]
    rows <- ns$.nl_effects(y, 1:40, invented$data, interaction = TRUE, shuffles = 499)$rows
    expect_lt(rows$adjusted[rows$with == "age" & rows$score == 3], 0.05)
    expect_equal(ns$.nl_effects(y[1:5, ], 1:5, invented$data[1:5, ])$why, "few")
    twice <- cbind(invented$data["age"], again = invented$data$age * 2)
    expect_equal(ns$.nl_effects(y, 1:40, twice)$why, "same")
    hole <- invented$data
    hole$age[1:3] <- NA
    expect_equal(ns$.nl_effects(y, 1:40, hole, shuffles = 199)$dropped, 3)
})

# -----------------------------------------------------------------------------
# The analysis
# ES: El análisis
# -----------------------------------------------------------------------------
analysis <- function(..., data = get("data", parent.env(environment()))) {
    a <- ns$topicsClass$new(options = ns$topicsOptions$new(source = "column", text = "respuesta", ...), data = data)
    a$init()
    a$run()
    a
}

test_that("the relations put in the answers come out: children and family, remote work and isolation, age and technology", {
    a <- analysis(group = "hijos", covs = c("edad", "modalidad"), shuffles = 499)
    rows <- a$results$effects$asDF
    topic <- function(word) with(a$results$words$asDF, class[term == word])[1]
    p <- function(variable, word) rows$adjusted[rows$variable == variable & rows$class == topic(word)]
    expect_lt(p("hijos", "familia"), 0.05)
    expect_lt(p("modalidad", "soledad"), 0.05)
    expect_lt(p("edad", "internet"), 0.05)
    expect_match(a$results$peopleReading$content, "hijos", fixed = TRUE)
    expect_equal(nrow(rows), 15)
})

test_that("the main topic and the part of each one are saved in the rows of the data set", {
    opts <- ns$topicsOptions$new(source = "column", text = "respuesta", repeats = 0, shuffles = 199)
    for (name in c("..mainOV", "..sharesOV"))
        opts$.__enclos_env__$private[[name]]$value <- list(value = TRUE, synced = FALSE)
    a <- ns$topicsClass$new(options = opts, data = data)
    a$init()
    a$run()
    main <- a$results$mainOV$.__enclos_env__$private$.values[[1]]
    shares <- do.call(cbind, a$results$sharesOV$.__enclos_env__$private$.values)
    expect_equal(dim(shares), c(300, 5))
    expect_equal(which(is.na(main)), which(data$respuesta %in% c(NA, "")))
    expect_equal(as.numeric(main), as.numeric(ns$.nl_main_class(shares)))
})

test_that("showing one more result does not form the topics again, and the saved state holds no words", {
    first <- analysis(group = "hijos", shuffles = 199, repeats = 2)
    state <- first$results$topicTable$state
    expect_false(any(grepl("familia", utils::capture.output(utils::str(state, nchar.max = 1e6)))))
    testthat::local_mocked_bindings(.nl_topics = function(...) stop("formed again"), .package = "NarrativeLab")
    again <- ns$topicsClass$new(options = ns$topicsOptions$new(source = "column", text = "respuesta", group = "hijos", shuffles = 199, repeats = 2,
                                                               plotLinks = TRUE), data = data)
    again$init()
    again$results$topicTable$setState(state)
    again$run()
    expect_equal(again$results$words$asDF, first$results$words$asDF)
})

test_that("few texts, long texts and topics that cannot be formed are said", {
    notices <- function(a) paste(vapply(Filter(function(x) inherits(x, "Notice"), a$results$items), function(x) x$content, ""), collapse = " ")
    expect_match(notices(analysis(data = data[1:30, ], topics = 5, minSegments = 1)), "fewer than 10 for each one")
    long <- data.frame(respuesta = vapply(1:12, function(i) paste(rep(as.character(data$respuesta[i * 10 + 1:10]), 2), collapse = " "), ""))
    expect_match(notices(analysis(data = long, topics = 2)), "The texts are long")
    expect_error(analysis(data = data[1:3, ], topics = 5), "5 topics cannot be formed")
})

test_that("the choice of how many topics is drawn with the theme of jamovi, also when the words that return are known", {
    state <- list(choice = data.frame(k = 3:5, coherence = c(-60, -70, -75), exclusivity = c(8, 9, 9.2), steady = c(9, 8, 6.5)),
                  labels = list(coherence = "a", exclusivity = "b", steady = "c"))
    theme <- list(palette = "jmv", color = c("#333333", "#333333"), fill = c("#FFFFFF", "#9F9F9F"))
    jamovi <- jmvcore::theme_default(16, "discrete", "jmv")
    expect_no_error(ggplot2::ggplotGrob(suppressMessages(ns$.nl_plot_choice(state, jamovi, theme))))
    state$choice$steady <- NA_real_
    expect_no_error(ggplot2::ggplotGrob(suppressMessages(ns$.nl_plot_choice(state, jamovi, theme))))
})

test_that("a plot that cannot be drawn leaves a message and does not stop the analysis", {
    withr::local_envvar(NARRATIVELAB_CHECK = "")
    analysis <- list(options = ns$topicsOptions$new())
    broken <- ggplot2::ggplot(data.frame(a = 1:3), ggplot2::aes(a, a, fill = a)) + ggplot2::geom_point() + ggplot2::scale_fill_manual(values = "red")
    expect_match(ggplot2::layer_data(ns$.nl_safe_plot(analysis, broken))$label, "could not be drawn")
    withr::local_envvar(NARRATIVELAB_CHECK = "1")
    expect_error(ns$.nl_safe_plot(analysis, broken))
})

# qr() of R only moves a column to the end when it adds nothing to the ones before it, and then nothing is estimated: the pivot is the
# identity in every model that reaches the standard errors.
# ES: qr() de R solo mueve al final una columna que no añade nada, y entonces no se estima: el pivote es la identidad en todo modelo que
# llega a los errores típicos.
test_that("the HC3 intervals are those of the formula also with columns of very different size, and none with a deficient rank", {
    set.seed(1)
    x <- cbind(small = stats::rnorm(30) / 1e4, large = stats::rnorm(30) * 1e4, one = stats::rnorm(30))
    y <- matrix(stats::rnorm(60), 30)
    rows <- ns$.nl_effect_test(y, x, shuffles = 99)
    full <- cbind(1, x)
    bread <- solve(crossprod(full), tol = 1e-30)
    lever <- rowSums((full %*% bread) * full)
    for (score in 1:2) {
        left <- y[, score] - full %*% (bread %*% crossprod(full, y[, score]))
        error <- sqrt(diag(bread %*% crossprod(full * c(left / (1 - lever))) %*% bread))[-1]
        mine <- rows[rows$score == score, ]
        expect_equal((mine$upper - mine$lower) / 2, stats::qt(0.975, 26) * unname(error), tolerance = 1e-6)
    }
    expect_identical(qr(full)$pivot, 1:4)
    expect_null(ns$.nl_effect_test(y, cbind(x, x[, 1] + x[, 3]), shuffles = 99))
    expect_null(ns$.nl_effect_test(y, cbind(x[, 1], 2 * x[, 1], x[, 2]), shuffles = 99))
})
