# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# The comparison of groups and moments (R/compare.R).
# ES: La comparación de grupos y momentos.
# -----------------------------------------------------------------------------
shuffles <- NarrativeLab:::.nl_shuffles
contrast <- NarrativeLab:::.nl_contrast
compare <- NarrativeLab:::.nl_compare
sparse <- function(y) Matrix::Matrix(y, sparse = TRUE, dimnames = list(NULL, paste0("w", seq_len(ncol(y)))))

# Counts of people who differ in how they talk, without any difference between groups. With `ratio`
# the second side talks that many times more.
# ES: Recuentos de personas que hablan distinto entre sí, sin diferencia entre grupos.
invented <- function(m, words = 40, within = FALSE, ratio = 1, seed = 1) withr::with_seed(seed, {
    level <- if (within) rep(1:2, m) else rep(1:2, each = m)
    people <- if (within) rep(seq_len(m), each = 2) else seq_len(2 * m)
    said <- round(exp(stats::rnorm(2 * m, log(600), 0.4)) * c(1, ratio)[level])
    own <- matrix(stats::rgamma(max(people) * words, 1), ncol = words)[people, ]
    if (within)
        own <- own * matrix(stats::rgamma(2 * m * words, 4, 4), ncol = words)
    base <- exp(stats::rnorm(words, log(0.004), 0.7))
    list(counts = sparse(matrix(stats::rpois(2 * m * words, said * own * rep(base, each = 2 * m)), ncol = words)),
         words = said, people = people, level = level)
})

test_that("few people are shuffled in every possible way, the observed one first", {
    found <- shuffles(c(1, 1, 1, 2, 2), 1:5)
    expect_true(found$exact)
    expect_equal(ncol(found$labels), choose(5, 3))
    expect_equal(found$labels[, 1], c(1, 1, 1, 2, 2))
    expect_equal(anyDuplicated(t(found$labels)), 0)
    pairs <- shuffles(c(1, 2, 2, 1, 1, 2), c(1, 1, 2, 2, 3, 3), within = TRUE)
    expect_equal(ncol(pairs$labels), 2^3)
    expect_equal(pairs$labels[, 1], c(1, 2, 2, 1, 1, 2))
    expect_equal(anyDuplicated(t(pairs$labels)), 0)
    expect_true(all(apply(pairs$labels, 2, function(x) tapply(x, c(1, 1, 2, 2, 3, 3), sum)) == 3))
})

test_that("with many people the shuffles keep the groups, stay within the person and repeat with the seed", {
    level <- rep(1:3, 20)
    a <- shuffles(level, 1:60, n = 199, seed = 5)
    expect_false(a$exact)
    expect_true(all(apply(a$labels, 2, tabulate, 3) == 20))
    expect_identical(a, shuffles(level, 1:60, n = 199, seed = 5))
    people <- rep(1:20, each = 3)
    b <- shuffles(level, people, within = TRUE, n = 199)
    expect_true(all(apply(b$labels, 2, function(x) all(tapply(x, people, function(p) identical(sort(p), 1:3))))))
    before <- withr::with_seed(9, stats::runif(1))
    expect_equal(withr::with_seed(9, { shuffles(level, 1:60, n = 199); stats::runif(1) }), before)
})

test_that("the matrix formulas give what the definition gives, one arrangement at a time", {
    for (within in c(FALSE, TRUE)) {
        d <- invented(5, words = 6, within = within, ratio = 2)
        labels <- shuffles(d$level, d$people, within, n = 30)$labels
        fast <- contrast(d$counts, d$words, d$people, labels == 1, within)
        y <- as.matrix(d$counts)
        for (j in c(1, 7, 20)) for (w in 1:6) {
            here <- labels[, j] == 1
            ra <- sum(y[here, w]) / sum(d$words[here])
            rb <- sum(y[!here, w]) / sum(d$words[!here])
            left <- (y[here, w] - ra * d$words[here]) / sum(d$words[here])
            right <- (y[!here, w] - rb * d$words[!here]) / sum(d$words[!here])
            variance <- if (within) sum((left[order(d$people[here])] - right[order(d$people[!here])])^2) * 5 / 4
                        else sum(left^2) * 5 / 4 + sum(right^2) * 5 / 4
            expect_equal(fast$diff[w, j], ra - rb)
            expect_equal(fast$se[w, j], sqrt(variance))
        }
    }
})

test_that("G2 and chi-square equal quanteda.textstats", {
    texts <- c("casa casa mercado sol", "casa mercado mercado luna sol", "luna luna casa sol sol", "sol luna")
    counts <- quanteda::dfm(quanteda::tokens(texts))
    here <- c(TRUE, TRUE, FALSE, FALSE)
    a <- quanteda::colSums(counts[here, ])
    b <- quanteda::colSums(counts[!here, ])
    ours <- NarrativeLab:::.nl_keyness(a, b, sum(a), sum(b))
    signs <- sign(a / sum(a) - b / sum(b))
    for (measure in c("lr", "chi2")) {
        theirs <- quanteda.textstats::textstat_keyness(counts, here, measure = measure, correction = "none")
        expect_equal(unname(ours[[c(lr = "g2", chi2 = "chi2")[[measure]]]] * signs), theirs[match(names(a), theirs$feature), 2],
                     tolerance = 1e-6)
    }
})

test_that("the log-ratio is the one of the rates, and a zero has no interval", {
    y <- sparse(cbind(c(4, 6, 1, 2), c(3, 2, 0, 0)))
    found <- NarrativeLab:::.nl_ratio(y, rep(100, 4), 1:4, c(TRUE, TRUE, FALSE, FALSE))
    expect_equal(found$ratio, log2(c(10 / 3, 5 / 0.5)))
    expect_true(found$lower[1] < found$ratio[1] && found$upper[1] > found$ratio[1])
    expect_true(is.na(found$lower[2]) && is.na(found$upper[2]))
})

test_that("a clear difference is found, in the right direction, and one talkative person is not one", {
    d <- invented(12)
    y <- as.matrix(d$counts)
    y[, 1] <- ifelse(d$level == 1, 12, 2) + rep(0:2, 8)
    y[, 2] <- c(90, rep(0:1, 5), 0, rep(0:1, 6))
    found <- compare(sparse(y), d$words, d$people, d$level, shuffles = 999)$words
    expect_lt(found$adjusted[found$term == "w1"], 0.05)
    expect_gt(found$ratio[found$term == "w1"], 0)
    talkative <- found[found$term == "w2", ]
    expect_gt(talkative$p, 0.2)
    # The usual keyness would call it very significant.
    # ES: La keyness habitual la daría por muy significativa.
    expect_lt(stats::pchisq(talkative$g2, 1, lower.tail = FALSE), 1e-6)
})

# The closing criterion of phase 2. The long version is validation/compare_false_positives.R.
# ES: El criterio de cierre de la fase 2. La versión larga está en validation/.
test_that("without differences, the false positives stay at the level chosen", {
    for (within in c(FALSE, TRUE)) {
        p <- unlist(lapply(1:40, function(i) {
            d <- invented(10, within = within, seed = i)
            found <- compare(d$counts, d$words, d$people, d$level, within, shuffles = 199, seed = i)$words
            c(found$p <= 0.05, naive = stats::pchisq(found$g2, 1, lower.tail = FALSE) <= 0.05)
        }))
        naive <- startsWith(names(p), "naive")
        expect_lt(mean(p[!naive]), 0.07)
        expect_gt(mean(p[!naive]), 0.02)
        expect_gt(mean(p[naive]), 0.15)
    }
})

test_that("the corrections never lower a p, and the strict one is stricter", {
    d <- invented(10, seed = 3)
    of <- function(adjust) compare(d$counts, d$words, d$people, d$level, adjust = adjust, shuffles = 499)$words
    none <- of("none")
    expect_equal(none$adjusted, none$p)
    expect_equal(of("bh")$adjusted, stats::p.adjust(none$p, "BH"))
    strict <- of("max")$adjusted
    expect_true(all(strict >= none$p))
    expect_true(all(strict >= of("bh")$adjusted - 0.05))
})

test_that("a person who lacks a moment does not enter its comparison", {
    y <- sparse(cbind(rep(5, 8), 1:8))
    people <- c(1, 1, 1, 2, 2, 3, 3, 3)
    level <- c(1, 2, 3, 1, 2, 1, 2, 3)
    found <- compare(y, rep(50, 8), people, level, within = TRUE, min_count = 1, min_people = 1)$words
    third <- found[found$contrast == "3" & found$term == "w1", ]
    expect_equal(c(third$a, third$b), c(10, 20))
    expect_equal(third$people_a, 2)
})

test_that("the lowest p that the people allow is known", {
    smallest <- NarrativeLab:::.nl_smallest_p
    expect_equal(smallest(rep(1:2, each = 3), 1:6, FALSE, 20), 2 / 20)
    expect_equal(smallest(c(1, 1, 2, 2, 2), 1:5, FALSE, 10), 1 / 10)
    expect_equal(smallest(rep(1:2, 5), rep(1:5, each = 2), TRUE, 32), 2 / 32)
    expect_equal(smallest(rep(1:2, each = 50), 1:100, FALSE, 1000), 1 / 1000)
})

test_that("the similarity is the cosine of quanteda and falls when the groups talk of other things", {
    d <- invented(8)
    found <- NarrativeLab:::.nl_similarity(d$counts, d$people, d$level, shuffles = 199)
    sums <- quanteda::as.dfm(rowsum(as.matrix(d$counts), d$level))
    expect_equal(found$cosine, as.matrix(quanteda.textstats::textstat_simil(sums, method = "cosine"))[1, 2])
    apart <- as.matrix(d$counts)
    apart[d$level == 1, 1:20] <- 0
    apart[d$level == 2, 21:40] <- 0
    expect_lt(NarrativeLab:::.nl_similarity(sparse(apart), d$people, d$level, shuffles = 199)$p, 0.02)
})

# -----------------------------------------------------------------------------
# The analysis
# ES: El análisis
# -----------------------------------------------------------------------------
analysis <- function(data = data.frame(), ...) {
    a <- NarrativeLab:::comparegroupsClass$new(options = NarrativeLab:::comparegroupsOptions$new(...), data = data)
    a$init()
    a$run()
    a
}
notices <- function(a) paste(vapply(Filter(function(x) inherits(x, "Notice"), a$results$items), function(x) x$content, ""), collapse = " ")
answers <- data.frame(
    who = sprintf("P%02d", rep(1:10, each = 2)), side = factor(rep(c("campo", "ciudad"), each = 10)),
    text = c(rep(c("La huerta y la lluvia de siempre", "Mi casa junto a la huerta"), 5),
             rep(c("El tr\u00e1fico y el ruido de siempre", "Mi casa junto al ruido"), 5)))

test_that("groups of a column are compared, by person and not by row", {
    a <- analysis(answers, source = "column", text = "text", docId = "who", group = "side")
    expect_equal(a$results$groups$asDF$people, c(5, 5))
    words <- a$results$words$asDF
    expect_setequal(words$term, c("huerta", "lluvia", "tr\u00e1fico", "ruido", "siempre", "casa", "junto"))
    expect_gt(words$ratio[words$term == "huerta"], 0)
    expect_equal(words$ratio[words$term == "casa"], log2((5 / 65) / (5 / 60)), tolerance = 0.05)
    expect_equal(words$p[words$term == "huerta"], 2 / choose(10, 5))
    expect_match(a$results$keySummary$content, "More in campo: huerta")
    expect_false(a$results$similarityPlot$visible)
})

test_that("the groups of the box come from the data, through the codes", {
    data <- data.frame(id = sprintf("P%d", 1:6), side = factor(rep(c("a", "b"), 3)))
    box <- paste(sprintf("### P%d\nE: \u00bfY?\nP: %s", 1:6, rep(c("sol sol casa", "luna casa casa"), 3)), collapse = "\n")
    a <- analysis(data, transcripts = box, docId = "id", group = "side", minCount = 1)
    expect_equal(a$results$groups$asDF$words, c(9, 9))
    expect_match(notices(a), "lowest possible p is 0.100")
    expect_no_match(paste(a$results$reproducibilityCode$content, a$asSource()), "luna")
})

test_that("two moments: positive is an increase, and people with one moment are left out", {
    box <- paste(c(sprintf("### P%d | antes\nP: miedo miedo calma", 1:6), sprintf("### P%d | despu\u00e9s\nP: miedo calma calma", 1:6),
                   "### P7 | antes\nP: miedo"), collapse = "\n")
    a <- analysis(compare = "moments", transcripts = box, minCount = 1)
    words <- a$results$words$asDF
    expect_equal(words$ratio[words$term == "calma"], 1)
    expect_equal(words$p[words$term == "calma"], 2 / 2^6)
    expect_match(notices(a), "1 person\\(s\\) have one moment only")
    expect_no_match(notices(a), "not independent")
})

test_that("what is missing is asked for, and what cannot be compared is explained", {
    intro <- function(..., data = answers) {
        a <- NarrativeLab:::comparegroupsClass$new(options = NarrativeLab:::comparegroupsOptions$new(...), data = data)
        a$init()
        a$results$start$content
    }
    expect_match(intro(data = data.frame()), "Paste your interviews")
    expect_match(intro(source = "column", text = "text"), "to Group")
    expect_match(intro(transcripts = "### P01\nP: a", group = "side"), "codes of the people")
    expect_match(intro(source = "column", text = "text", compare = "moments"), "Interview or Moment")
    one <- transform(answers, side = factor("campo"))
    expect_error(analysis(one, source = "column", text = "text", docId = "who", group = "side"), "nothing to compare")
    expect_error(analysis(compare = "moments", transcripts = "### P1 | 1\nP: a\n### P2 | 2\nP: b"), "nothing to compare")
})

test_that("a group with one person, rows without a group and no common words do not stop the analysis", {
    data <- rbind(answers, data.frame(who = c("P11", "P12"), side = c("isla", NA), text = "Una barca"))
    a <- analysis(data, source = "column", text = "text", docId = "who", group = "side")
    expect_match(notices(a), "isla")
    expect_match(notices(a), "1 person\\(s\\) have no group")
    expect_equal(nrow(a$results$groups$asDF), 2)
    b <- analysis(answers, source = "column", text = "text", docId = "who", group = "side", minCount = 500)
    expect_false(b$results$ratioPlot$visible)
    expect_match(b$results$keySummary$content, "No word is used at least 500 times")
})

test_that("the equivalent R code gives the table", {
    a <- analysis(answers, source = "column", text = "text", docId = "who", group = "side")
    env <- new.env(parent = globalenv())
    env$data <- answers
    lines <- strsplit(a$results$reproducibilityCode$content, "\n")[[1]]
    code <- parse(text = lines)
    for (e in utils::head(code, -2)) eval(e, env)
    found <- eval(code[[length(code) - 1]], env)
    table <- a$results$words$asDF
    expect_equal(table$p, found$p[match(table$term, found$term)])
    expect_equal(table$ratio, found$ratio[match(table$term, found$term)])
})

# -----------------------------------------------------------------------------
# What the test of 0.3.0 in jamovi 28.21 showed
# ES: Lo que mostró la prueba de la 0.3.0 en jamovi 28.21
# -----------------------------------------------------------------------------

people_with <- function(k, per = 4) data.frame(
    side = factor(rep(letters[seq_len(k)], each = per)),
    text = paste(rep(c("mar", "sol", "luz", "pan", "sal", "voz")[seq_len(k)], each = per), "casa grande", rep(c("hoy", "ayer"), length.out = k * per)),
    stringsAsFactors = FALSE)
compare_with <- function(data, ..., before = identity) {
    ns <- asNamespace("NarrativeLab")
    a <- ns$comparegroupsClass$new(options = ns$comparegroupsOptions$new(source = "column", text = "text", minCount = 1, minPeople = 1,
                                                                         shuffles = 199, ...), data = data)
    a$init()
    before(a)
    a$run()
    a
}

test_that("the plots grow with the number of groups", {
    height <- function(k) compare_with(people_with(k), group = "side", plotEffect = TRUE)$results
    expect_gt(height(5)$ratioPlot$height, height(3)$ratioPlot$height)
    expect_gt(height(5)$effectPlot$height, height(2)$effectPlot$height)
})

test_that("what is already in the table is not shuffled again when another result is shown", {
    data <- people_with(3)
    first <- compare_with(data, group = "side")
    testthat::local_mocked_bindings(.nl_compare = function(...) stop("shuffled again"),
                                    .nl_similarity = function(...) stop("shuffled again"), .package = "NarrativeLab")
    again <- compare_with(data, group = "side", plotSimilarity = TRUE, before = function(a)
        for (name in c("words", "similarity"))
            a$results[[name]]$setState(first$results[[name]]$state))
    expect_equal(again$results$words$asDF, first$results$words$asDF)
    expect_false(is.null(again$results$similarityPlot$state))
})

test_that("the texts left out are said, and the moments go in their order", {
    data <- rbind(people_with(2), data.frame(side = "a", text = ""))
    a <- compare_with(data, group = "side")
    expect_match(a$results$groups$notes[["empty"]]$note, "1 document(s) have no text", fixed = TRUE)
    data <- data.frame(id = rep(1:4, each = 2), when = factor(rep(1:2, 4)), text = c("mar casa", "sol casa"))
    a <- compare_with(data, compare = "moments", docId = "id", moment = "when")
    expect_equal(a$results$words$getColumn("rate_a")$title, "1")
    row <- a$results$words$asDF[a$results$words$asDF$term == "sol", ]
    expect_equal(c(row$rate_a, row$rate_b), c(0, 500))
    expect_gt(row$ratio, 0)    # positive is still an increase
})

test_that("the passages are of people of each group, with the clearest words of that group", {
    a <- compare_with(answers, group = "side", showPassages = TRUE)
    rows <- a$results$passages$asDF
    expect_setequal(rows$group, levels(factor(answers$side)))
    expect_true(all(table(rows$group) <= 5))
    side <- as.character(answers$side)[as.integer(gsub("\\D", "", rows$doc))]
    expect_equal(as.character(rows$group), side)
})
