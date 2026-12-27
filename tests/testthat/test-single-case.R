# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# Single Case: the sessions are put in order, the effects are the ones of SingleCaseES and scan, and the analysis says what each design allows.
# ES: Caso único: las sesiones se ordenan, los efectos son los de SingleCaseES y scan, y el análisis dice lo que cada diseño permite.
# -----------------------------------------------------------------------------

ns <- asNamespace("NarrativeLab")
data <- utils::read.csv(test_path("..", "..", "data", "narrativelab_sesiones_es.csv"), fileEncoding = "UTF-8-BOM", stringsAsFactors = TRUE)
words <- "agobi*, insomnio, ansiedad, angusti*, cansancio, agotamiento, miedo, preocup*, llor*"

test_that("the sessions of each person are ordered by their number, their date or the data", {
    made <- ns$.nl_sessions(rep("a", 4), c("10", "2", "1", "3"), c("B", "A", "A", "A"))
    expect_equal(made$sessions$label, c("1", "2", "3", "10"))
    expect_equal(made$sessions$run, c(1, 1, 1, 2))
    expect_equal(made$row, c(4, 2, 1, 3))
    dates <- ns$.nl_sessions(rep("a", 3), c("2026-03-10", "2026-03-01", "2026-03-20"), c("A", "A", "B"))
    expect_equal(dates$sessions$time[2] - dates$sessions$time[1], 9)
    again <- ns$.nl_sessions(rep("a", 6), c(1:3, 1:3), rep(c("A", "B"), each = 3))
    expect_equal(again$within, "a")
    expect_equal(again$sessions$time, 1:6)
    # Two rows of one session are one session; a row without a phase is left out and counted.
    # ES: Dos filas de una sesión son una sesión; una fila sin fase queda fuera y se cuenta.
    joined <- ns$.nl_sessions(rep("a", 4), c(1, 1, 2, 3), c("A", "A", "B", ""))
    expect_equal(nrow(joined$sessions), 2)
    expect_equal(joined$no_phase, 1)
})

test_that("a phase is compared with the baseline before it, also when the baseline comes back", {
    s <- ns$.nl_sessions(rep("a", 12), 1:12, rep(c("A", "B", "A", "B"), each = 3))$sessions
    s$value <- c(5, 6, 5, 2, 3, 2, 5, 5, 6, 1, 2, 1)
    p <- ns$.nl_case_phases(s)
    expect_equal(p$name, c("A 1", "B 1", "A 2", "B 2"))
    expect_equal(p$with, c(NA, 1, NA, 3))
    expect_equal(ns$.nl_case_design(p)$kind, "reversal")
})

test_that("the effects are the ones of SingleCaseES and the regression the one of scan", {
    s <- ns$.nl_sessions(data$caso, data$semana, data$fase)$sessions
    s$value <- data$malestar
    p <- ns$.nl_case_phases(s)
    e <- ns$.nl_case_effects(s, p, "down")
    a <- data$malestar[data$caso == "C03" & data$fase == "A"]
    b <- data$malestar[data$caso == "C03" & data$fase == "B"]
    expect_equal(e$nap[3], SingleCaseES::NAP(a, b, improvement = "decrease")$Est)
    expect_equal(e$tau[3], SingleCaseES::Tau_BC(a, b, improvement = "decrease")$Est)
    expect_equal(e$smd[3], SingleCaseES::SMD(a, b)$Est)
    expect_equal(e$percent[3], 100 * (exp(SingleCaseES::LRRi(a, b, scale = "other")$Est) - 1))
    r <- ns$.nl_case_regression(s, p)
    one <- data[data$caso == "C01", ]
    fit <- scan::plm(scan::scdf(one$malestar, mt = one$semana, phase_design = c(A = sum(one$fase == "A"), B = sum(one$fase == "B"))))$full.model
    expect_equal(r$estimate[r$person == "C01"], unname(stats::coef(fit)[c("mt", "phaseB", "interB")]))
    expect_equal(ns$.nl_case_design(p)$kind, "staggered")
})

test_that("the draw counts every start and never needs more than the sessions allow", {
    s <- ns$.nl_sessions(rep("a", 10), 1:10, rep(c("A", "B"), each = 5))$sessions
    s$value <- c(1, 2, 1, 2, 1, 8, 9, 8, 9, 8)
    p <- ns$.nl_case_phases(s)
    r <- ns$.nl_case_random(s, p, "up", limit = 3)
    expect_equal(r$arrangements, 5)
    expect_equal(r$p, 1 / 5)
    expect_equal(r$smallest, 1 / 5)
    expect_equal(ns$.nl_case_random(s, p, "up", limit = 6), "limit")
    s3 <- ns$.nl_sessions(rep("a", 9), 1:9, rep(c("A", "B", "A"), each = 3))$sessions
    s3$value <- 1:9
    expect_equal(ns$.nl_case_random(s3, ns$.nl_case_phases(s3)), "phases")
})

test_that("with no variation or too few sessions nothing is invented", {
    s <- ns$.nl_sessions(rep("a", 5), 1:5, c("A", "A", "B", "B", "B"))$sessions
    s$value <- c(0, 0, 0, 0, 0)
    e <- ns$.nl_case_effects(s, ns$.nl_case_phases(s))
    expect_true(all(is.na(e[c("percent", "smd", "nap", "tau")])))
    expect_equal(e$difference, 0)
    expect_null(ns$.nl_case_regression(s, ns$.nl_case_phases(s)))
})

# -----------------------------------------------------------------------------
# The analysis
# ES: El análisis
# -----------------------------------------------------------------------------
analysis <- function(..., data = get("data", parent.env(environment()))) {
    args <- utils::modifyList(list(source = "column", text = "diario", docId = "caso", moment = "semana", phase = "fase", categoryName = "Malestar",
                                   categoryWords = words, direction = "down"), list(...))
    a <- ns$singlecaseClass$new(options = do.call(ns$singlecaseOptions$new, args), data = data)
    a$init()
    a$run()
    a
}
notices <- function(a) paste(vapply(Filter(function(x) inherits(x, "Notice"), a$results$items), function(x) x$content, ""), collapse = "\n")

test_that("the change put in the example diaries comes out, and the report says what the design allows", {
    a <- analysis(randomStart = TRUE, showSessions = TRUE)
    e <- a$results$changeTable$asDF
    expect_true(all(e$percent < 0))
    expect_true(all(a$results$overlapTable$asDF$nap[1:2] > 0.9))
    expect_lt(a$results$random$asDF$p, 0.05)
    expect_match(a$results$effectsReading$content, "different moments", fixed = TRUE)
    expect_match(a$results$conclusion$content, "not a diagnosis", fixed = TRUE)
    expect_false(grepl("missing text", paste(vapply(Filter(function(x) x$visible && inherits(x, "Text"), a$results$items), function(x) x$content, ""), collapse = "")))
    states <- lapply(Filter(function(x) !is.null(x$state), a$results$items), function(x) x$state)
    said <- utils::capture.output(utils::str(states, nchar.max = 1e6, vec.len = 1e4, list.len = 1e4))
    expect_false(any(grepl("oficina", said, fixed = TRUE)))
})

test_that("the code of the record gives the effects of the report", {
    a <- analysis()
    env <- new.env(parent = globalenv())
    env$data <- data
    out <- withr::with_preserve_seed(eval(parse(text = a$results$reproducibilityCode$content), env))
    expect_equal(out$nap, a$results$overlapTable$asDF$nap)
    expect_equal(out$difference, a$results$changeTable$asDF$difference)
})

test_that("a long list of words is cut into lines that give the same words", {
    long <- paste(sprintf("palabra%02d*", 1:30), collapse = ", ")
    cut <- ns$.nl_code_text(long)
    expect_true(all(nchar(strsplit(cut, "\n")[[1]]) <= 90))
    expect_equal(eval(parse(text = cut)), long)
})

test_that("a score of the data set needs no texts, and one person changes once", {
    a <- analysis(measure = "score", score = "malestar", text = NULL, data = data[data$caso == "C01", ], docId = NULL)
    expect_false(a$results$words$visible)
    expect_match(a$results$keySummary$content, "does not say what caused it", fixed = TRUE)
})

test_that("the box with phases gives the same sessions as the column", {
    box <- paste(sprintf("### %s | %d | %s\nP: %s", data$caso, data$semana, data$fase, data$diario), collapse = "\n")
    a <- analysis()
    b <- ns$singlecaseClass$new(options = ns$singlecaseOptions$new(source = "box", transcripts = box, categoryName = "Malestar", categoryWords = words, direction = "down"),
                                data = data.frame())
    b$init()
    b$run()
    expect_equal(b$results$changeTable$asDF$difference, a$results$changeTable$asDF$difference)
})

test_that("what is missing is said, and one phase has nothing to compare", {
    expect_match(analysis(phase = NULL)$results$start$content, "Phase", fixed = TRUE)
    expect_match(analysis(categoryWords = "")$results$start$content, "Its words", fixed = TRUE)
    expect_error(analysis(categoryWords = "zzzz"), "None of the words")
    expect_error(analysis(data = data[data$fase == "A", ]), "one phase")
    expect_match(notices(analysis(data = data[data$semana %in% c(4:7), ], direction = "none")), "three|session", ignore.case = TRUE)
})
