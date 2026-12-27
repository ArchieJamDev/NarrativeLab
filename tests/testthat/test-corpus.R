# -----------------------------------------------------------------------------
# NarrativeLab
# A jamovi module for the quantitative analysis of texts as a research
# strategy.
#
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
#
# This file is part of NarrativeLab.
#
# NarrativeLab is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 3 of the License,
# or (at your option) any later version.
#
# NarrativeLab is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
# See the GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with NarrativeLab.
# If not, see https://www.gnu.org/licenses/.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# Preparation of the corpus (R/corpus.R).
# ES: Preparación del corpus (R/corpus.R).
# -----------------------------------------------------------------------------
clean <- NarrativeLab:::.nl_clean_text
documents <- NarrativeLab:::.nl_documents
tokens <- NarrativeLab:::.nl_tokens
to_rows <- NarrativeLab:::.nl_to_rows

test_that("invisible characters, line breaks and missing cells are cleaned", {
    expect_equal(clean("\uFEFFca\u200Bsa\u00A0azul"), "casa azul")
    expect_equal(clean("uno\r\ndos\u2028tres\ttap\u00ADa"), "uno dos tres tapa")
    expect_equal(clean(c(NA, "  ", "a")), c("", "", "a"))
    expect_equal(clean(factor(c("b", "a"))), c("b", "a"))
    expect_equal(clean(character()), character())
})

test_that("text that is not valid UTF-8 is read as Windows-1252", {
    out <- clean("caf\xe9 \x93ok\x94")
    expect_true(validUTF8(out))
    expect_equal(out, "caf\u00e9 \u201cok\u201d")
})

test_that("without an identifier every row is a document and empty rows are counted", {
    d <- documents(c("uno", NA, "dos", " "))
    expect_equal(unname(d$text), c("uno", "dos"))
    expect_equal(d$row_doc, c(1L, NA, 2L, NA))
    expect_equal(d$empty, 2L)
    expect_equal(d$no_id, 0L)
})

test_that("the rows of a participant are joined in the order of the data", {
    d <- documents(c("b1", "a1", "b2", "", "a2"), c("B", "A", "B", "C", "A"))
    expect_equal(unname(d$text), c("b1 \u00b6 b2", "a1 \u00b6 a2"))
    expect_equal(d$row_doc, c(1L, 2L, 1L, NA, 2L))
    expect_equal(d$empty, 1L)
})

test_that("rows without an identifier stay apart and are counted", {
    d <- documents(c("x", "y", "z", ""), c(NA, "", "A", NA))
    expect_equal(unname(d$text), c("x", "y", "z"))
    expect_equal(d$no_id, 2L)
})

test_that("an identifier that looks like an internal key is not confused with one", {
    d <- documents(c("x", "y"), c("row2", NA))
    expect_equal(length(d$text), 2L)
})

test_that("an empty data set gives no documents", {
    d <- documents(character(), character())
    expect_equal(length(d$text), 0L)
    expect_equal(length(d$row_doc), 0L)
})

test_that("a saved value goes once per participant", {
    expect_equal(to_rows(c(10, 20), c(1L, 2L, 1L, NA, 2L)), c(10, 20, NA, NA, NA))
})

test_that("words are split in the same way with accents, capitals and numbers", {
    t1 <- as.list(tokens(c(d1 = "\u00bfQu\u00e9 pas\u00f3? El ni\u00f1o, de 8 a\u00f1os, llor\u00f3."), TRUE))$d1
    expect_equal(t1, c("qu\u00e9", "pas\u00f3", "el", "ni\u00f1o", "de", "a\u00f1os", "llor\u00f3"))
    expect_true("8" %in% as.list(tokens(c(d1 = "de 8 a\u00f1os"), FALSE))$d1)
})

test_that("every language of the panel has stop words, and the user can change them", {
    langs <- vapply(yaml::read_yaml(test_path("..", "..", "jamovi", "textdesc.a.yaml"), readLines.warn = FALSE)$options,
                    function(o) if (identical(o$name, "language")) paste(vapply(o$options, `[[`, "", "name"), collapse = " ") else "", "")
    for (l in strsplit(langs[nzchar(langs)], " ")[[1]])
        expect_gt(length(NarrativeLab:::.nl_stopwords(l)), 100)
    for (l in names(NarrativeLab:::.nl_stopword_lists))
        expect_equal(NarrativeLab:::.nl_stopword_lists[[l]], stopwords::stopwords(l, source = "snowball"), info = l)
    expect_true(all(c("if", "each") %in% NarrativeLab:::.nl_stopwords("en")))
    expect_true(all(c("si", "cada") %in% NarrativeLab:::.nl_stopwords("es")))
    expect_false("si" %in% NarrativeLab:::.nl_stopwords("es", keep = "si"))
    words <- NarrativeLab:::.nl_stopwords("es", extra = "Bueno, pues", keep = "yo; no")
    expect_true(all(c("bueno", "pues") %in% words))
    expect_false(any(c("yo", "no") %in% words))
    expect_true(all(c("yo", "no") %in% NarrativeLab:::.nl_stopwords("es")))
})
