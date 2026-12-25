# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# Installation Check: the libraries of the module, with known answers.
# ES: Comprobación de la instalación: las librerías del módulo, con respuestas
# conocidas.
# -----------------------------------------------------------------------------

run_check <- function(...) {
    a <- NarrativeLab:::libcheckClass$new(options = NarrativeLab:::libcheckOptions$new(...), data = data.frame())
    a$init()
    a$run()
    a
}

test_that("every library gives its known answer", {
    a <- run_check()
    table <- a$results$libraries$asDF
    expect_equal(table$library, names(NarrativeLab:::.nl_library_checks()))
    expect_equal(table$status, rep("Works", nrow(table)),
                 info = paste(utils::capture.output(print(a$results$libraries)), collapse = "\n"))
    expect_true(all(nzchar(table$version)))
    expect_match(a$results$keySummary$content, "8 libraries load")
})

test_that("a library that fails keeps its row, with the reason", {
    checks <- NarrativeLab:::.nl_library_checks()
    checks$stm <- function() stop("the DLL was not found")
    checks$rainette <- function() FALSE
    testthat::local_mocked_bindings(.nl_library_checks = function() checks, .package = "NarrativeLab")
    a <- run_check()
    table <- a$results$libraries$asDF
    expect_equal(table$library[table$status != "Works"], c("rainette", "stm"))
    shown <- gsub("[[:space:]]+", " ", paste(utils::capture.output(print(a$results$libraries)), collapse = " "))
    expect_match(shown, "the DLL was not found")
    expect_match(shown, "not the expected one")
    expect_match(a$results$keySummary$content, "rainette, stm")
})

test_that("the test plot has the words of the language chosen, with their accents", {
    expect_true("m\u00e9dico" %in% run_check()$results$plot$state$nodes$word)
    expect_true("doctor" %in% run_check(language = "en")$results$plot$state$nodes$word)
})

test_that("the comparison of classes ignores their numbers and rejects a merge", {
    same <- NarrativeLab:::.nl_same_classes
    expect_true(same(c(2, 2, 1), c(1, 1, 2)))
    expect_false(same(c(1, 1, 1), c(1, 1, 2)))
    expect_false(same(c(1, 2, NA), c(1, 2, 2)))
})

test_that("a fixed seed does not change the random numbers of the session", {
    set.seed(8)
    expected <- stats::runif(3)
    set.seed(8)
    first <- NarrativeLab:::.nl_with_seed(1, stats::runif(2))
    expect_equal(stats::runif(3), expected)
    expect_equal(NarrativeLab:::.nl_with_seed(1, stats::runif(2)), first)
})
