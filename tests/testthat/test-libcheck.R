# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# The libraries of the module, with known answers.
# ES: Las librerías del módulo, con respuestas conocidas.
# -----------------------------------------------------------------------------

test_that("every library gives its known answer", {
    for (name in names(NarrativeLab:::.nl_library_checks()))
        expect_true(isTRUE(suppressWarnings(NarrativeLab:::.nl_library_checks()[[name]]())), info = name)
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
