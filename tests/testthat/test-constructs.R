# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# Guided Constructs: the scores are the ones of seededlda, the seed words are always counted, the run kept is one of its runs, and the
# constructs put in the example stories come out.
# ES: Constructos guiados: las puntuaciones son las de seededlda, las semillas siempre se cuentan, la ejecución que se conserva es una
# de las suyas, y los constructos puestos en los relatos de ejemplo aparecen.
# -----------------------------------------------------------------------------

ns <- asNamespace("NarrativeLab")
data <- utils::read.csv(test_path("..", "..", "data", "narrativelab_relatos_es.csv"), fileEncoding = "UTF-8-BOM", stringsAsFactors = TRUE)
written <- list(list(name = "Autonom\u00eda", words = "decid*, elegir, independencia, reglas, decisi\u00f3n"),
                list(name = "Competencia", words = "aprend* logr* practi*; habilidad"), list(name = "V\u00ednculo", words = "amig*, vecin*, hermana, abraz*"))
seeds <- ns$.nl_read_constructs(written)$seeds
docs <- ns$.nl_documents(as.character(data$relato))
own <- function(counts, seed, ...) withr::with_seed(seed, .rng_kind = "Mersenne-Twister", .rng_normal_kind = "Inversion", .rng_sample_kind = "Rejection",
    seededlda::textmodel_seededlda(counts, quanteda::dictionary(seeds, tolower = FALSE), residual = 1, ..., verbose = FALSE))

test_that("the words that the user writes are read", {
    read <- ns$.nl_read_constructs(list(list(name = " A ", words = "Uno, dos\ntres*; **"), list(name = "", words = "cuatro"), list(name = "B", words = " "),
                                        list(name = "A", words = "uno cinco"), list(name = "", words = ""), list()), "C%d")
    expect_equal(read, list(seeds = list(A = c("uno", "dos", "tres*", "cinco"), C2 = "cuatro"), incomplete = "B"))
    expect_equal(ns$.nl_read_constructs(list()), list(seeds = stats::setNames(list(), character()), incomplete = character()))
})

test_that("a seed word is counted although it is a stop word or few texts have it, and the asterisk finds its endings", {
    pieces <- ns$.nl_pieces(c("solo digo mesa", "mesa grande mesita", "mesa c.a"))
    counts <- ns$.nl_construct_counts(pieces, list(a = c("solo", "mesi*"), b = "c.*"), "solo", TRUE, 2)
    expect_setequal(quanteda::featnames(counts), c("solo", "mesa", "mesita", if ("c.a" %in% quanteda::featnames(counts)) "c.a"))
    at <- ns$.nl_seed_words(list(a = c("mes*", "mesa", "no")), c("mesa", "mesita", "lames"))
    expect_equal(at, list(a = list("mes*" = 1:2, mesa = 1L, no = integer())))
})

test_that("the scores are the ones of seededlda with the same seed, also in the sequential version", {
    pieces <- ns$.nl_pieces(docs$text)
    counts <- ns$.nl_construct_counts(pieces, seeds, ns$.nl_stopwords("es"))
    model <- own(counts, 7)
    found <- ns$.nl_constructs(counts, seeds, residual = 1, seed = 7)
    expect_equal(found$share, unname(model$theta))
    expect_equal(unname(found$word), unname(model$phi))
    words <- ns$.nl_topic_words(found, counts, pieces$doc, 5)
    expect_equal(matrix(words$term, 5), unname(seededlda::terms(model, 5)))

    pieces <- ns$.nl_pieces(docs$text, TRUE, 15)
    counts <- ns$.nl_construct_counts(pieces, seeds, ns$.nl_stopwords("es"))
    expect_equal(as.integer(quanteda::docid(counts)), pieces$doc)
    counts <- counts[quanteda::rowSums(counts) > 0, ]
    expect_equal(ns$.nl_constructs(counts, seeds, gamma = 0.5, seed = 3)$share, unname(own(counts, 3, gamma = 0.5)$theta))
    expect_false(isTRUE(all.equal(ns$.nl_constructs(counts, seeds, gamma = 0, seed = 3)$share, unname(own(counts, 3, gamma = 0.5)$theta))))
})

test_that("the run kept is the one most like the others, and it can be stopped between runs", {
    pieces <- ns$.nl_pieces(docs$text)
    counts <- ns$.nl_construct_counts(pieces, seeds, ns$.nl_stopwords("es"))
    kept <- ns$.nl_construct_runs(counts, seeds, 1, 0, 0.01, pieces$doc, 120, times = 4, seed = 10)
    scores <- lapply(10:14, function(seed) 100 * ns$.nl_constructs(counts, seeds, 1, 0, 0.01, seed)$share)
    r <- vapply(1:3, function(k) { r <- stats::cor(vapply(scores, function(x) x[, k], numeric(120))); (rowSums(r) - 1) / 4 }, numeric(5))
    best <- which.max(rowMeans(r))
    expect_equal(kept$used, 9 + best)
    expect_equal(kept$scores, scores[[best]])
    expect_equal(kept$steady, r[best, ])
    expect_true(all(kept$low <= kept$steady))
    calls <- 0
    restart <- structure(class = c("error", "condition"), list(message = "restart", call = NULL, code = "restart"))
    expect_error(ns$.nl_construct_runs(counts, seeds, 1, 0, 0.01, pieces$doc, 120, 4, 10, function() if ((calls <<- calls + 1) == 2) stop(restart)), "restart")
    expect_null(ns$.nl_construct_runs(counts, seeds["V\u00ednculo"], 0, 0, 0.01, pieces$doc, 120, 1)$steady)
})

test_that("the seeds found, the people who say them and the agreement are counted well", {
    pieces <- list(text = c("mesa mesa silla", "silla sol", "sol luna sol"), doc = c(1L, 1L, 2L))
    seeds <- list(a = c("mesa", "sill*", "nada"), b = c("sol", "silla"))
    counts <- ns$.nl_construct_counts(pieces, seeds, character(), TRUE, 1)
    table <- ns$.nl_seed_table(counts, seeds, pieces$doc)
    expect_equal(table$times, c(2, 2, 0, 3, 2))
    expect_equal(table$people, c(1, 1, 0, 2, 1))
    expect_equal(table$two, c(FALSE, TRUE, FALSE, FALSE, TRUE))
    share <- rbind(c(1, 0), c(0.5, 0.5), c(0, 1))
    size <- quanteda::rowSums(counts)
    found <- list(share = share, scores = 100 * ns$.nl_unit_scores(share, size, pieces$doc, 2))
    out <- ns$.nl_construct_table(found, counts, ns$.nl_seed_words(seeds, quanteda::featnames(counts)), pieces$doc, pieces$doc)
    expect_equal(out$percent, 100 * c(4, 4) / 8)
    expect_equal(out$seeds, c(2, 2))
    expect_equal(out$wrote, c(3, 2))
    expect_equal(out$people, c(1, 2))
    expect_equal(out$share, c(100, 75))
    expect_equal(out$who, c(1, 2))
})

test_that("the thirds of a text and the change of each person", {
    share <- cbind(c(1, 1, 0, 0, 0.5, 0.2, 1, NA, 0.4), 0)
    share[, 2] <- 1 - share[, 1]
    size <- c(10, 10, 5, 5, 10, 10, 10, 0, 7)
    thirds <- ns$.nl_thirds(share, size, c(1, 1, 1, 1, 1, 1, 2, 2, 2), 2)
    expect_equal(thirds$scores[c(1, 3, 5), 1], c(100, 0, 35))
    expect_true(all(is.na(thirds$scores[c(2, 4, 6), 1])))
    n <- 20
    change <- withr::with_seed(1, list(scores = cbind(c(stats::rnorm(n, 10), stats::rnorm(n, 30), stats::rnorm(n, 20)), stats::rnorm(3 * n, 40)),
                                       unit = rep(1:n, 3), third = factor(rep(1:3, each = n))))
    within <- ns$.nl_within(change, 1:n, 999)
    expect_equal(within$rows$estimate, within$rows$end - within$rows$start)
    expect_lt(within$rows$adjusted[1], 0.05)
    expect_gt(within$rows$adjusted[2], 0.05)
    # Two interviews of each person are one person.
    # ES: Dos entrevistas de cada persona son una persona.
    expect_equal(ns$.nl_within(change, rep(1:3, length.out = n), 999)$people, 3)
    expect_true(all(is.na(ns$.nl_within(change, rep(1:3, length.out = n), 999)$rows$p)))
    expect_null(ns$.nl_within(list(scores = matrix(NA_real_, 6, 1), unit = rep(1:2, 3), third = factor(rep(1:3, each = 2))), 1:2))
})

# -----------------------------------------------------------------------------
# The analysis
# ES: El análisis
# -----------------------------------------------------------------------------
analysis <- function(..., save = FALSE, constructs = written, data = get("data", parent.env(environment()))) {
    opts <- ns$constructsOptions$new(source = "column", text = "relato", constructs = constructs, segmentSize = 15, shuffles = 499, ...)
    if (save)
        opts$.__enclos_env__$private$..sharesOV$value <- list(value = TRUE, synced = FALSE)
    a <- ns$constructsClass$new(options = opts, data = data)
    a$init()
    a$run()
    a
}
notices <- function(a) paste(vapply(Filter(function(x) inherits(x, "Notice"), a$results$items), function(x) x$content, ""), collapse = "\n")

test_that("the constructs put in the stories come out, and the saved state holds no words", {
    a <- analysis(group = "recurso_introducido", cut = FALSE, save = TRUE)
    rows <- a$results$effects$asDF
    expect_equal(nrow(rows), 6)
    of <- function(contrast, class) rows[startsWith(rows$contrast, contrast) & rows$class == class, ]
    expect_gt(of("competencia", "Competencia")$estimate, 8)
    expect_lt(of("competencia", "Competencia")$adjusted, 0.05)
    expect_gt(of("v\u00ednculo", "V\u00ednculo")$estimate, 8)
    expect_lt(of("v\u00ednculo", "Autonom\u00eda")$estimate, -8)
    table <- a$results$constructTable$asDF
    expect_equal(table$seeds, c(5, 4, 3, NA))
    expect_true(all(table$direct[1:3] > 0.4))
    # In the state, only numbers.
    # ES: En el estado, solo números.
    state <- a$results$constructTable$state
    expect_false(any(grepl("decidir|aprend", utils::capture.output(utils::str(state, nchar.max = 1e6)))))
    saved <- a$results$sharesOV$.__enclos_env__$private
    expect_equal(saved$.titles, c("Autonom\u00eda", "Competencia", "V\u00ednculo", "The rest"))
    expect_equal(saved$.values[[2]], state$scores[, 2])

    testthat::local_mocked_bindings(.nl_constructs = function(...) stop("fitted again"), .package = "NarrativeLab")
    again <- ns$constructsClass$new(options = ns$constructsOptions$new(source = "column", text = "relato", constructs = written, segmentSize = 15, shuffles = 499,
                                                                       cut = FALSE, showTexts = TRUE), data = data)
    again$init()
    again$results$constructTable$setState(state)
    again$run()
    expect_equal(again$results$words$asDF, a$results$words$asDF)
})

test_that("the code of the record gives the scores of the report", {
    a <- analysis(repeats = 2, sequential = TRUE, group = "trayectoria")
    code <- a$results$reproducibilityCode$content
    env <- new.env(parent = globalenv())
    env$data <- data
    withr::with_preserve_seed({ kind <- RNGkind(); out <- eval(parse(text = code), env); do.call(RNGkind, as.list(kind)) })
    expect_equal(env$scores, a$results$constructTable$state$scores[, 1:3], ignore_attr = TRUE)
    expect_equal(out$estimate, a$results$effects$asDF$estimate)
})

test_that("what is missing or doubtful is said, and nothing is calculated without seed words", {
    a <- analysis(constructs = list(list(name = "", words = "")))
    expect_match(a$results$start$content, "Write at least one construct", fixed = TRUE)
    expect_false(a$results$constructTable$visible)
    expect_match(analysis(constructs = written[1], residual = 0)$results$start$content, "at least one free topic", fixed = TRUE)
    expect_error(analysis(constructs = list(list(name = "A", words = "zzzz"))), "none of the seed words")
    said <- notices(analysis(repeats = 1, cut = FALSE, constructs = c(written[1:2], list(
        list(name = "Lost", words = "zzzz"), list(name = "Few", words = "amigos, aprend*"), list(name = "Empty", words = "")))))
    expect_match(said, "no words, and are left out: Empty", fixed = TRUE)
    expect_match(said, "is in the texts: Lost", fixed = TRUE)
    expect_match(said, "Fewer than 4 seed words found in: Few", fixed = TRUE)
    expect_match(said, "in two constructs: aprend*", fixed = TRUE)
    short <- analysis(repeats = 1, showWithin = TRUE, constructs = written, data = transform(data[1:30, ], relato = substr(as.character(relato), 200, 360)))
    expect_match(notices(short), "at least three segments", fixed = TRUE)
    expect_false(short$results$withinPlot$visible)
})

test_that("with one construct the sentences are in the singular, and one free topic gives a notice", {
    a <- analysis(repeats = 1, constructs = written[1], group = "trayectoria")
    expect_match(notices(a), "With one construct and one free topic", fixed = TRUE)
    expect_match(a$results$conclusion$content, "people say, 'Autonom\u00eda' takes", fixed = TRUE)
    expect_false(grepl("None of its 1|1 differences", paste(a$results$peopleReading$content, a$results$conclusion$content, a$results$keySummary$content)))
})

test_that("the change inside the stories is told: unpleasant words first or last do not decide the constructs", {
    a <- analysis(repeats = 1, showWithin = TRUE)
    rows <- a$results$within$asDF
    expect_equal(rows$class, c("Autonom\u00eda", "Competencia", "V\u00ednculo"))
    expect_equal(rows$estimate, rows$end - rows$start)
    expect_match(a$results$withinPlotReading$content, "start", fixed = TRUE)
    expect_match(a$results$method$content, "Each text was divided into three parts", fixed = TRUE)
})

test_that("a construct without any seed word in the texts is left out", {
    at <- list(a = list(x = 1L, y = integer()), b = list(z = integer()))
    out <- ns$.nl_found_constructs(list(a = c("x", "y"), b = "z"), at)
    expect_identical(names(out$seeds), "a")
    expect_identical(out$lost$name, "b")
    expect_identical(out$lost$wrote, 1L)
})

test_that("a lost construct is marked in its table and is not in effects, people or saved columns", {
    options <- ns$constructsOptions$new(source = "column", text = "relato", docId = "id", language = "es", group = "trayectoria",
                                        repeats = 0, shuffles = 200,
                                        constructs = c(written, list(list(name = "Nada", words = "zzzz*, qqqq"))))
    analysis <- ns$constructsClass$new(options = options, data = data)
    analysis$run()
    res <- analysis$results
    shown <- res$constructTable$asDF
    expect_identical(as.character(shown$class[nrow(shown) - 0]), "Nada (not calculated)")
    expect_true(is.na(shown$percent[nrow(shown)]) || identical(shown$percent[nrow(shown)], ""))
    expect_false(any(grepl("Nada", res$effects$asDF$score)))
    expect_false(any(grepl("Nada", res$keySummary$content)))
})
