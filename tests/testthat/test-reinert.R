# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------


# -----------------------------------------------------------------------------
# Lexical Worlds: the classes are the ones of rainette, the calculation can be stopped, and each result
# is compared with one obtained in another way.
# ES: Mundos léxicos: las clases son las de rainette, el cálculo se puede detener y cada resultado se
# compara con otro obtenido de otra manera.
# -----------------------------------------------------------------------------

ns <- asNamespace("NarrativeLab")
quiet <- function(x) suppressWarnings(suppressMessages(x))
interviews <- function(language = "es") utils::read.csv(test_path("..", "..", "data", paste0("narrativelab_", c(
    es = "entrevistas_es", en = "interviews_en")[[language]], ".csv")), fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)
data <- interviews()
docs <- ns$.nl_documents(data$respuesta, data$participante)
stop_words <- ns$.nl_stopwords("es")
segments <- ns$.nl_segments(docs$text, 30)
counts <- ns$.nl_segment_counts(segments, stop_words)
restart <- structure(class = c("error", "condition"), list(message = "restart", call = NULL, code = "restart"))

test_that("the segments are the ones of rainette, and none loses or changes its person", {
    whole <- quiet(rainette::split_segments(quanteda::corpus(docs$text), segment_size = 30))
    expect_equal(segments$text, unname(as.character(whole)))
    expect_equal(sort(unique(segments$doc)), 1:8)
    joined <- vapply(1:8, function(d) paste(segments$text[segments$doc == d], collapse = " "), "")
    expect_equal(gsub("\\s+", " ", joined), unname(gsub("\\s+", " ", docs$text)))
})

test_that("the classes are the ones of rainette, simple and double", {
    for (k in c(2, 4, 7)) for (words in c(1, 10)) {
        theirs <- quiet(rainette::rainette(counts, k = k, min_segment_size = words, doc_id = "segment_source", min_split_members = 10))
        ours <- ns$.nl_reinert(counts, k, words, 10)
        expect_equal(ours$group, theirs$group)
        expect_equal(ours$height, theirs$height)
    }
    both <- quiet(rainette::rainette2(counts, max_k = 4, min_segment_size1 = 10, min_segment_size2 = 15,
                                      doc_id = "segment_source", min_members = 10))
    ours <- ns$.nl_double_reinert(counts, 4, 10, 15, 10)
    expect_equal(ours$group, as.integer(quiet(rainette::cutree_rainette2(both, ours$k))))
})

test_that("the four worlds put in the example interviews are found", {
    # The world of each answer is a column of the data.
    # ES: El mundo de cada respuesta es una columna de los datos.
    answers <- ns$.nl_documents(data$respuesta)
    cut <- ns$.nl_segments(answers$text, 30)
    group <- ns$.nl_reinert(ns$.nl_segment_counts(cut, stop_words), 4, 10, 10)$group
    expect_gt(ns$.nl_agreement(group, match(data$mundo_introducido, unique(data$mundo_introducido))[cut$doc]), 90)
})

test_that("the calculation can be stopped in the middle, and leaves no trace", {
    steps <- 0
    ns$.nl_reinert(counts, 5, 10, 10, function() steps <<- steps + 1)
    expect_gte(steps, 4)
    old <- options("progressr.enable", "progressr.handlers")
    stop_at <- function(n) { i <- 0; function() { i <<- i + 1; if (i >= n) stop(restart) } }
    expect_error(ns$.nl_segments(docs$text, 30, stop_at(3)), "restart")
    expect_error(ns$.nl_reinert(counts, 5, 10, 10, stop_at(3)), "restart")
    # Also where the double one catches its own errors.
    # ES: También donde la doble captura sus propios errores.
    simple <- 0
    ns$.nl_double_reinert(counts, 4, 10, 15, 10, function() simple <<- simple + 1)
    expect_error(ns$.nl_double_reinert(counts, 4, 10, 15, 10, stop_at(simple)), "restart")
    expect_equal(options("progressr.enable", "progressr.handlers"), old)
})

test_that("texts that cannot be divided give nothing instead of an error", {
    few <- ns$.nl_segment_counts(list(text = c("mar", "sol"), doc = 1:2), min_segments = 1)
    expect_null(ns$.nl_reinert(few, 3))
    expect_null(ns$.nl_double_reinert(few, 3, 1, 2))
    same <- ns$.nl_segment_counts(list(text = rep("mar sol", 40), doc = 1:40))
    expect_null(ns$.nl_reinert(same, 3, 1, 10))
})

group <- c(1, 1, 1, 2, 2, 2, 2, NA)
people <- c(1, 1, 2, 2, 3, 3, 3, 3)
small <- ns$.nl_segment_counts(list(text = c("mar sol", "mar", "mar pan", "pan", "pan sal", "pan", "sal", "sol"), doc = people), min_segments = 1)

test_that("the sizes, the words and the shares are the ones counted by hand", {
    sizes <- ns$.nl_class_sizes(group, people)
    expect_equal(sizes$segments, c(3, 4))
    expect_equal(sizes$percent, 100 * c(3, 4) / 7)
    expect_equal(sizes$people, c(2, 2))
    expect_equal(sizes$share, 100 * c(2 / 3, 3 / 4))
    expect_equal(sizes$who, c(1, 3))
    words <- ns$.nl_class_words(small, group, people, least = 0)
    mar <- words[words$term == "mar", ]
    expect_equal(c(mar$class, mar$inside, mar$outside, mar$people), c(1, 100, 0, 2))
    expect_equal(mar$chi2, unname(quiet(stats::chisq.test(matrix(c(3, 0, 0, 5), 2), correct = FALSE))$statistic))
    expect_true(all(words$inside > words$outside))
    shares <- ns$.nl_class_shares(group, people, 4)
    expect_equal(shares, rbind(c(1, 0), c(0.5, 0.5), c(0, 1), c(NA, NA)))
    # A tie has no main class.
    # ES: Un empate no tiene clase principal.
    expect_equal(ns$.nl_main_class(shares), c(1, NA, 2, NA))
})

test_that("two classifications agree whatever their numbers, and not when they are not alike", {
    expect_equal(ns$.nl_agreement(c(1, 1, 2, 2, 3), c(3, 3, 1, 1, 2)), 100)
    expect_equal(ns$.nl_agreement(c(1, 1, 2, 2, NA), c(1, 2, 1, 2, 1)), 50)
})

test_that("the groups are compared by people, and the moments within them", {
    shares <- cbind(c(0.9, 0.8, 0.7, 0.2, 0.1, 0.3), 1 - c(0.9, 0.8, 0.7, 0.2, 0.1, 0.3))
    level <- factor(c("a", "a", "a", "b", "b", "b"))
    found <- ns$.nl_class_test(shares, level, 1:6)
    expect_equal(found$mean[1, ], c(a = 0.8, b = 0.2))
    expect_true(found$exact)
    expect_equal(found$p, c(0.1, 0.1))                 # 2 of the 20 ways of sharing the people
    expect_equal(found$adjusted, c(0.2, 0.2))
    # Everybody goes up: only 2 of the 8 orders give a change like this one.
    # ES: Todos suben: solo 2 de los 8 órdenes dan un cambio como este.
    before_after <- ns$.nl_class_test(cbind(c(0.1, 0.3, 0.5, 0.7, 0.2, 0.4)), factor(rep(1:2, 3)), rep(1:3, each = 2), within = TRUE)
    expect_equal(before_after$p, 0.25)
})

test_that("without differences, a class is called different no more often than it should", {
    p <- vapply(1:200, function(i) {
        x <- ns$.nl_with_seed(i, stats::runif(16))
        ns$.nl_class_test(cbind(x, 1 - x), factor(rep(1:2, 8)), 1:16, shuffles = 199, seed = i)$p[1]
    }, 0)
    expect_lt(mean(p <= 0.05), 0.09)
})

test_that("the typical fragments are of the class, one per person first", {
    words <- ns$.nl_class_words(small, group, people, least = 0)
    found <- ns$.nl_class_fragments(small, group, people, words, 2)
    expect_equal(found$class, c(1, 1, 2, 2))
    expect_equal(group[found$segment], found$class)
    expect_equal(people[found$segment[1:2]], c(1, 2))
    expect_equal(sort(people[found$segment[3:4]]), c(2, 3))
})

test_that("an unbalanced solution is told with its likely cause", {
    sizes <- function(share) data.frame(class = 1:3, segments = c(90, 5, 5), percent = c(90, 5, 5), people = 3, share = share)
    expect_null(ns$.nl_unbalanced(transform(sizes(10), percent = c(40, 30, 30)), 20, 10))
    expect_equal(ns$.nl_unbalanced(sizes(10), 4, 10)$cause, "short")
    expect_equal(ns$.nl_unbalanced(sizes(10), 20, 1)$cause, "short")
    expect_equal(ns$.nl_unbalanced(sizes(80), 20, 10)$cause, "person")
    expect_equal(ns$.nl_unbalanced(sizes(10), 20, 10)$cause, "other")
})

# -----------------------------------------------------------------------------
# The analysis
# ES: El análisis
# -----------------------------------------------------------------------------

analyse <- function(..., data = interviews(), before = identity, save = FALSE) {
    options <- ns$lexicalworldsOptions$new(...)
    if (save)
        for (name in c("..mainOV", "..sharesOV"))
            options$.__enclos_env__$private[[name]]$value <- list(value = TRUE, synced = FALSE)
    a <- ns$lexicalworldsClass$new(options = options, data = data)
    a$init()
    before(a)
    a$run()
    a
}
notices <- function(a) vapply(Filter(function(x) inherits(x, "Notice"), a$results$items), function(x) x$content, "")
column <- list(source = "column", text = "respuesta", docId = "participante")
transcripts <- function(d) paste(sprintf("### %s | %s\nP: %s", d$participante, ifelse(d$turno <= 4, "antes", "despu\u00e9s"), d$respuesta), collapse = "\n")

test_that("each person has one row that adds up to 100, and one value in the data set", {
    a <- do.call(analyse, c(column, list(save = TRUE)))
    table <- a$results$people$asDF
    expect_equal(table$person, sprintf("E%02d", 1:8))
    expect_equal(unname(rowSums(table[paste0("class_", 1:4)])), rep(100, 8))
    expect_equal(sum(table$segments), sum(a$results$classTable$asDF$segments))
    saved <- lapply(c(main = "mainOV", shares = "sharesOV"), function(name) a$results[[name]]$.__enclos_env__$private)
    first <- !duplicated(interviews()$participante)
    expect_equal(as.numeric(saved$main$.values[[1]])[first], as.numeric(table$main))
    expect_true(all(is.na(saved$main$.values[[1]][!first])))
    expect_equal(saved$shares$.titles, paste("Class", 1:4))
    expect_equal(saved$shares$.values[[2]][first], table$class_2)
    # Interviews of the box: one column per class and moment; without the codes, it says why there is none.
    # ES: Entrevistas de la caja: una columna por clase y momento; sin los códigos, dice por qué no hay ninguna.
    d <- interviews()
    a <- analyse(source = "box", transcripts = transcripts(d), unit = "interview", docId = "participante", data = d, save = TRUE)
    expect_equal(a$results$mainOV$.__enclos_env__$private$.titles, c("Main class: antes", "Main class: despu\u00e9s"))
    expect_length(a$results$sharesOV$.__enclos_env__$private$.titles, 8)
    a <- analyse(source = "box", transcripts = transcripts(d), data = data.frame(), save = TRUE)
    expect_match(notices(a), "Participant ID", all = FALSE)
})

test_that("the group is read through the code of the box, and the moments without a group", {
    d <- interviews()
    d$convive <- factor(d$convive)
    a <- analyse(source = "box", transcripts = transcripts(d), docId = "participante", group = "convive", data = d)
    by_column <- do.call(analyse, c(column, list(group = "convive", data = d)))
    expect_true(a$results$groups$visible)
    expect_equal(a$results$groups$getColumn("level_1")$title, "no")
    expect_equal(nrow(by_column$results$groups$asDF), 4)
    moments <- analyse(source = "box", transcripts = transcripts(d), unit = "interview", data = data.frame())
    expect_match(moments$results$groups$notes[["test"]]$note, "interviews of each person", fixed = TRUE)
    expect_equal(moments$results$people$asDF$person[1:2], c("E01 | antes", "E01 | despu\u00e9s"))
    # A group without the codes cannot be linked: it says so and goes on.
    # ES: Un grupo sin los códigos no se puede enlazar: lo dice y sigue.
    alone <- analyse(source = "box", transcripts = transcripts(d), group = "convive", data = d)
    expect_false(alone$results$groups$visible)
    expect_match(notices(alone), "Participant ID", all = FALSE)
})

test_that("the passages are only shown when they are asked for, and never saved with the classes", {
    a <- do.call(analyse, column)
    expect_false(a$results$fragments$visible)
    a <- do.call(analyse, c(column, list(showFragments = TRUE)))
    shown <- a$results$fragments$asDF
    expect_equal(nrow(shown), 12)
    expect_gt(min(nchar(shown$fragment)), 30)
    kept <- unlist(lapply(c("classTable", "treePlot", "peoplePlot"), function(n) a$results[[n]]$state), use.names = FALSE)
    expect_lt(max(nchar(as.character(kept))), 160)
})

test_that("the classes are not formed again when another result is shown", {
    first <- do.call(analyse, column)
    testthat::local_mocked_bindings(.nl_reinert = function(...) stop("formed again"), .package = "NarrativeLab")
    again <- do.call(analyse, c(column, list(showFragments = TRUE, before = function(a)
        a$results$classTable$setState(first$results$classTable$state))))
    expect_equal(again$results$classTable$asDF, first$results$classTable$asDF)
})

test_that("short texts, accents, emojis and more classes than the texts give do not stop it", {
    d <- data.frame(text = c(paste("qu\u00e9 bueno \U0001F600 ma\u00f1ana", rep(c("casa sopa agua", "banco pago deuda"), 30)), "", NA))
    a <- analyse(source = "column", text = "text", minWords = 1, minMembers = 3, classes = 8, data = d)
    expect_match(a$results$classTable$notes[["empty"]]$note, "2 documents", fixed = TRUE)
    expect_lte(a$results$classTable$rowCount, 8)
    expect_error(analyse(source = "column", text = "text", data = data.frame(text = c("casa", "pan"))), "cannot be divided")
    expect_error(analyse(source = "column", text = "text", method = "double", data = data.frame(text = c("casa", "pan"))), "no classes in common")
})

test_that("one person can be analysed, without comparing anyone", {
    d <- interviews()
    d <- d[d$participante %in% c("E01"), ]
    a <- analyse(source = "column", text = "respuesta", docId = "participante", minWords = 5, minMembers = 5, classes = 2, segmentSize = 15,
                 minSegments = 2, data = d)
    expect_false(a$results$groups$visible)
    expect_no_match(a$results$classReading$content, "people speak in it")
})

test_that("the difference of a class between two sides has its t interval", {
    shares <- cbind(c(0.1, 0.2, 0.3, 0.5, 0.6, 0.7), c(0.9, 0.8, 0.7, 0.5, 0.4, 0.3))
    level <- factor(rep(c("a", "b"), each = 3))
    out <- NarrativeLab:::.nl_class_difference(shares, level, 1:6)
    expect_equal(out$difference, c(0.4, -0.4))
    expect_equal(c(out$lower[1], out$upper[1]), c(stats::t.test(shares[4:6, 1], shares[1:3, 1])$conf.int))
    paired <- NarrativeLab:::.nl_class_difference(shares, level, c(1:3, 1:3), within = TRUE)
    expect_equal(paired$difference, c(0.4, -0.4))
})
