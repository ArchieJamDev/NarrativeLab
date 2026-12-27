# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# The portrait of each side, checked against counts whose answer is known by hand.
# ES: El retrato de cada lado, comprobado con recuentos cuya respuesta se conoce a mano.
# -----------------------------------------------------------------------------

ns <- asNamespace("NarrativeLab")
# Ten people. In group a, people 1 to 4 say sol and mar, and 5 says pan; everybody says casa.
# ES: Diez personas. En el grupo a, de la 1 a la 4 dicen sol y mar, y la 5 dice pan; todas dicen casa.
counts <- Matrix::Matrix(cbind(sol = c(1, 1, 1, 1, 0, 0, 0, 0, 0, 0), mar = c(2, 1, 1, 1, 0, 0, 0, 0, 0, 0),
                               pan = c(0, 0, 0, 0, 3, 0, 0, 0, 0, 0), casa = 1), sparse = TRUE)
people <- 1:10
level <- factor(rep(c("a", "b"), each = 5))
words <- data.frame(contrast = "a", term = c("sol", "mar", "pan", "casa"), ratio = c(3, 3, 2, 0), adjusted = c(0.01, 0.01, 0.2, 1),
                    p = c(0.01, 0.01, 0.2, 1), lower = c(NA, NA, NA, -0.2), upper = c(NA, NA, NA, 0.2), rate_a = 5, rate_b = c(0, 0, 0, 5))

test_that("words that the same people say go together, and a word of everyone joins nothing", {
    found <- ns$.nl_bundles(ns$.nl_said_by(counts[1:5, ], 1:5, c("sol", "mar", "pan", "casa")))
    expect_length(found, 1)
    expect_setequal(found[[1]]$terms, c("sol", "mar"))
    expect_equal(found[[1]]$people, 4)
    expect_length(ns$.nl_bundles(ns$.nl_said_by(counts, people, "sol")), 0)
})

test_that("each side has its words and the people they reach", {
    found <- ns$.nl_portraits(counts, people, level, words)
    expect_equal(found[[1]]$more$term, c("sol", "mar"))
    expect_equal(c(found[[1]]$reach, found[[1]]$people, found[[1]]$reach_others, found[[1]]$others), c(4, 5, 0, 5))
    expect_equal(nrow(found[[2]]$more), 0)
    # Between moments the contrast is the last level, and the sides are still the right ones.
    # ES: Entre momentos el contraste es el último nivel, y los lados siguen siendo los correctos.
    turned <- transform(words, contrast = "b", ratio = -ratio)
    expect_equal(ns$.nl_portraits(counts, people, level, turned)[[1]]$more$term, c("sol", "mar"))
})

test_that("to be used alike needs a narrow interval, and not only no difference", {
    expect_equal(ns$.nl_alike(words), "casa")
    expect_length(ns$.nl_alike(transform(words, upper = 1.5)), 0)
})

test_that("the distance is shared out among the words exactly", {
    total <- as.matrix(rowsum(as.matrix(counts), level))
    cosine <- sum(total[1, ] * total[2, ]) / sqrt(sum(total[1, ]^2) * sum(total[2, ]^2))
    unit <- total / sqrt(rowSums(total^2))
    expect_equal(sum((unit[1, ] - unit[2, ])^2) / 2, 1 - cosine)
    expect_equal(ns$.nl_distance_words(quanteda::as.dfm(counts), level)[1], "mar")
})

test_that("the similarity of a person with themselves", {
    same <- ns$.nl_own_similarity(counts[c(1, 5, 1, 6), ], c(1, 2, 1, 2), factor(c("x", "x", "y", "y")))
    expect_equal(same$cosine, c(1, 1 / sqrt(10)))
})
