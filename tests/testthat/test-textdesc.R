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
# The Text Description analysis, from the data to the results.
# ES: El análisis de Descripción de los textos, de los datos a los resultados.
# -----------------------------------------------------------------------------
stories <- data.frame(
    id = c("P1", "P2", "P1", "P3", "P4"),
    story = c("Mi madre trabajaba en el mercado y yo la ayudaba.",
              "No quise volver a la escuela.",
              "Despu\u00e9s nos mudamos a la ciudad.",
              "",
              "Yo no ten\u00eda miedo, ten\u00eda 8 a\u00f1os."),
    stringsAsFactors = FALSE)

run <- function(data = stories, ..., source = "column") {
    opts <- NarrativeLab:::textdescOptions$new(..., source = source)
    a <- NarrativeLab:::textdescClass$new(options = opts, data = data)
    a$init()
    a$run()
    a
}
row1 <- function(table) as.list(table$asDF[1, ])

test_that("the tables hold the counts of the corpus", {
    a <- run(text = "story")
    corpus <- row1(a$results$corpus)
    expect_equal(corpus$docs, 4)
    expect_equal(corpus$empty, 1)
    expect_equal(corpus$words, 10 + 6 + 6 + 6)
    expect_lt(corpus$kept, corpus$words)
    len <- row1(a$results$length)
    expect_equal(len$mean, 7)
    expect_equal(len$max, 10)
})

test_that("the rows of a participant count as one document", {
    a <- run(text = "story", docId = "id")
    expect_equal(row1(a$results$corpus)$docs, 3)
    expect_equal(row1(a$results$length)$max, 16)
})

test_that("a column without text or without words stops with a message", {
    empty <- transform(stories, story = "")
    expect_error(run(empty, text = "story"), "no text to analyse")
    digits <- transform(stories, story = "12 34 !!")
    expect_error(run(digits, text = "story"), "No words are left")
    expect_equal(row1(run(digits, text = "story", removeNumbers = FALSE)$results$corpus)$words, 10)
})

test_that("a corpus made only of stop words gives a notice and a zero", {
    a <- run(data.frame(story = c("yo no", "de la")), text = "story")
    expect_equal(row1(a$results$corpus)$kept, 0)
    notices <- Filter(function(x) inherits(x, "Notice"), a$results$items)
    expect_equal(length(notices), 2)
    expect_match(paste(vapply(notices, function(x) x$content, ""), collapse = " "), "Each of the 2 rows with text counts as a different person", fixed = TRUE)
})

test_that("one document has no standard deviation and does not fail", {
    a <- run(stories[1, ], text = "story")
    expect_equal(a$results$length$getCell(rowNo = 1, col = "sd")$value, "")
})

test_that("nothing is computed until a column is chosen", {
    a <- run(data.frame())
    expect_match(a$results$start$content, "Choose a column")
    expect_false(a$results$keySummary$visible)
    expect_equal(nrow(a$readDataset(TRUE)), 0)
})

test_that("the header without rows that jamovi sends to .init() does not fail", {
    a <- NarrativeLab:::textdescClass$new(
        options = NarrativeLab:::textdescOptions$new(source = "column", text = "story", docId = "id"), data = stories[0, ])
    expect_no_error(a$init())
})

test_that("the number of words is saved once per participant, on the rows of the data", {
    data <- stories
    rownames(data) <- c(1, 2, 4, 5, 9)      # a filter leaves gaps in the row numbers
    opts <- NarrativeLab:::textdescOptions$new(source = "column", text = "story", docId = "id")
    # jamovi switches an Output option on from the panel, not from the R constructor.
    # ES: jamovi activa una opción Output desde el panel, no desde el constructor de R.
    opts$.__enclos_env__$private$..wordsOV$value <- list(value = TRUE, synced = FALSE)
    a <- NarrativeLab:::textdescClass$new(options = opts, data = data)
    a$init()
    a$run()
    # The values and the row numbers that jamovi receives are private in jmvcore.
    # ES: Los valores y números de fila que recibe jamovi son privados en jmvcore.
    saved <- a$results$wordsOV$.__enclos_env__$private
    expect_equal(saved$.rowNums, c(1, 2, 4, 5, 9))
    expect_equal(saved$.values[[1]], c(16, 6, NA, NA, 6))
})

test_that("the equivalent R code gives the numbers of the table and holds no text", {
    a <- run(text = "story", docId = "id", extraStop = "madre", keepWords = "yo no")
    code <- a$results$reproducibilityCode$content
    for (piece in c("mercado", "escuela", "P1"))
        expect_false(grepl(piece, code, fixed = TRUE))
    env <- new.env(parent = globalenv())
    env$data <- stories
    lines <- strsplit(code, "\n")[[1]]
    lines <- lines[seq_len(grep("^summary", lines) - 1)]
    counts <- eval(parse(text = lines), env)
    corpus <- row1(a$results$corpus)
    expect_equal(unname(counts), unname(unlist(corpus[c("docs", "words", "types", "kept", "keptTypes")])))
})

test_that("every text key used by the analysis exists", {
    src <- readLines(test_path("..", "..", "R", "textdesc.b.R"), encoding = "UTF-8")
    keys <- unique(unlist(regmatches(src, gregexpr("(?<=txt\\(\")[a-z_]+", src, perl = TRUE))))
    table <- NarrativeLab:::.nl_text_table(identity)
    expect_true(all(keys %in% unlist(lapply(table, names))))
})

test_that("every string has a Spanish translation, with the same placeholders", {
    po <- readLines(test_path("..", "..", "jamovi", "i18n", "es.po"), encoding = "UTF-8")
    join <- function(i) {
        out <- sub('^msg(id|str) ', "", po[i])
        while (i < length(po) && startsWith(po[i + 1], '"')) { i <- i + 1; out <- c(out, po[i]) }
        paste(gsub('^"|"$', "", out), collapse = "")
    }
    ids <- vapply(grep("^msgid ", po), join, "")
    strs <- vapply(grep("^msgstr ", po), join, "")
    expect_equal(length(ids), length(strs))
    expect_equal(ids[!nzchar(strs)], character())
    holders <- function(x) lapply(regmatches(x, gregexpr("%([0-9]\\$)?[sd]", x)), sort)
    expect_equal(holders(strs[nzchar(ids)]), holders(ids[nzchar(ids)]))
    report <- unlist(NarrativeLab:::.nl_text_table(identity))
    expect_true(all(gsub('"', '\\\\"', report) %in% ids))
})
