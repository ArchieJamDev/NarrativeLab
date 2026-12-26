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
# NarrativeLab - synthetic example texts of the Data Library (data/*.csv).
#
# Every file is registered, says that it is synthetic and is the one that
# data-raw/make_example_texts.R writes; both languages share one design; and what
# data/README.md says was put in on purpose is there.
#
# ES: Textos sintéticos de ejemplo de la biblioteca de datos: cada archivo está
# registrado, dice que es sintético y es el que escribe el generador; los dos idiomas
# comparten el diseño; y lo que data/README.md dice que se introdujo está ahí.
# -----------------------------------------------------------------------------

root <- function(...) testthat::test_path("..", "..", ...)
read_example <- function(name)
    utils::read.csv(root("data", name), fileEncoding = "UTF-8-BOM", na.strings = "", check.names = FALSE)
utf8_lines <- function(path) paste(readLines(path, encoding = "UTF-8", warn = FALSE), collapse = "\n")

datasets <- yaml::read_yaml(root("jamovi", "0000.yaml"))$datasets
files <- vapply(datasets, `[[`, "", "path")

test_that("every file of data/ is registered and documented in both languages", {
    expect_setequal(files, list.files(root("data"), pattern = "[.]csv$"))
    for (readme in c(root("data", "README.md"), root("docs", "ayuda", "datos-de-ejemplo.md"))) {
        text <- utf8_lines(readme)
        for (file in files)
            expect_true(grepl(file, text, fixed = TRUE), info = file)
    }
})

test_that("every data set says that it is synthetic, in jamovi and in each row", {
    for (d in datasets) {
        expect_match(d$name, "^Synthetic")
        expect_match(d$description, "SYNTHETIC TEXTS")
        expect_true(all(read_example(d$path)[[1]] %in% c("synthetic text", "texto sint\u00e9tico")), info = d$path)
    }
})

generator <- new.env()
sys.source(root("data-raw", "make_example_texts.R"), envir = generator)
made <- generator$make_example_texts(root("data-raw", "example-texts"))

test_that("the files are the ones the generator writes", {
    expect_setequal(names(made), files)
    for (file in files)
        expect_equal(read_example(file), made[[file]], ignore_attr = TRUE, info = file)
})

test_that("the generator leaves the random numbers of the session as they were", {
    set.seed(1)
    before <- .Random.seed
    generator$make_example_texts(root("data-raw", "example-texts"))
    expect_identical(.Random.seed, before)
})

test_that("the files start with the byte order mark that tells jamovi the encoding", {
    for (file in files)
        expect_identical(readBin(root("data", file), "raw", 3L), as.raw(c(0xEF, 0xBB, 0xBF)), info = file)
})

test_that("interviews: four worlds of 16 answers, in different proportions by group", {
    d <- read_example("narrativelab_interviews_en.csv")
    count <- table(d$lives_with, d$planted_world)
    expect_equal(as.vector(count["yes", c("routine", "feelings", "health care", "work")]), c(12, 12, 4, 4))
    expect_equal(as.vector(count["no", c("routine", "feelings", "health care", "work")]), c(4, 4, 12, 12))
    expect_length(NarrativeLab:::.nl_documents(d$answer, d$participant)$text, 8L)
})

test_that("open answers: the planted effects, the empty texts and the repeated word", {
    d <- read_example("narrativelab_respuestas_es.csv")
    expect_equal(d$id[is.na(d$respuesta)], c("R041", "R118", "R203", "R266"))
    rate <- function(topic, group) tapply(d$tema_introducido == topic, group, mean, na.rm = TRUE)
    expect_gt(diff(rate("familia", d$hijos == "s\u00ed")), 0.15)
    expect_gt(diff(rate("aislamiento", d$modalidad == "remoto")), 0.1)
    says <- lengths(regmatches(d$respuesta, gregexpr("impresora", tolower(d$respuesta), fixed = TRUE)))
    expect_equal(sum(says[!is.na(d$respuesta)] > 0), 1L)
    expect_equal(says[d$id == "R137"], 12L)
    # jamovi's CSV reader takes whole numbers with fewer than 50 values as nominal.
    # ES: El lector de CSV de jamovi toma como nominales los enteros con menos de 50 valores.
    expect_gte(length(unique(d$edad)), 50L)
    expect_gte(length(unique(d$satisfaccion)), 50L)
})

test_that("stories: balanced design and wellbeing related to the path", {
    d <- read_example("narrativelab_stories_en.csv")
    expect_equal(as.vector(table(d$path)), c(60, 60))
    expect_equal(as.vector(table(d$planted_resource)), c(40, 40, 40))
    expect_equal(sum(d$negated_emotion == "yes"), 40)
    fit <- stats::coef(stats::lm(wellbeing ~ path + resource_sentences, d))
    expect_lt(fit[["pathworsens"]], -0.8)
    expect_gt(fit[["resource_sentences"]], 0.2)
})

test_that("sessions: three people who begin at different weeks, with less distress in two of them", {
    d <- read_example("narrativelab_sesiones_es.csv")
    expect_equal(as.vector(table(d$caso)), c(14, 14, 14))
    expect_equal(unname(vapply(split(d, d$caso), function(x) min(x$semana[x$fase == "B"]), 0)), c(6, 8, 10))
    means <- tapply(d$frases_malestar, list(d$caso, d$fase), mean)
    expect_true(all(means[1:2, "A"] - means[1:2, "B"] > 2))
    expect_lt(means[3, "A"] - means[3, "B"], 1.5)
    # jamovi takes whole numbers with fewer than 50 values as nominal: the score has decimals.
    # ES: jamovi toma como nominales los enteros con menos de 50 valores: la puntuación lleva decimales.
    expect_true(any(d$malestar != round(d$malestar)))
})
