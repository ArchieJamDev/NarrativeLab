# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# Emotions and Categories: a dictionary is read in its four forms, all its words are found with their accents, the counts are the ones of
# quanteda, what is denied is told apart, and the change put in the example stories comes out.
# ES: Emociones y categorías: se lee un diccionario en sus cuatro formas, se hallan todas sus palabras con sus tildes, las cuentas son las de
# quanteda, lo negado se separa, y el cambio puesto en los relatos de ejemplo aparece.
# -----------------------------------------------------------------------------

ns <- asNamespace("NarrativeLab")
data <- utils::read.csv(test_path("..", "..", "data", "narrativelab_relatos_es.csv"), fileEncoding = "UTF-8-BOM", stringsAsFactors = TRUE)
written <- "Tristeza (-): tristeza, llor*, pena\nMiedo (-): miedo*, angusti*, ansiedad\nAlegr\u00eda (+): alegr*, felic*\nCalma (+): calma, tranquil*, paz"
tokens <- function(x) ns$.nl_tokens(stats::setNames(ns$.nl_clean_text(x), paste0("d", seq_along(x))), padding = TRUE)
find <- function(text, entries, ..., language = "es") {
    entries <- data.frame(class = 1L, entry = entries, stringsAsFactors = FALSE)
    ns$.nl_find_entries(tokens(text), entries, ns$.nl_negators[[language]], ns$.nl_not_negated[[language]], ...)
}

test_that("a dictionary is read in its four forms", {
    entries <- data.frame(class = c(1L, 1L, 1L, 2L, 2L), entry = c("trist*", "me siento mal", "llor*", "feliz", "alegr*"), stringsAsFactors = FALSE)
    names <- data.frame(name = c("Tristeza", "Alegr\u00eda"), sign = c(-1L, 1L), stringsAsFactors = FALSE)
    lines <- ns$.nl_read_dictionary("Tristeza (-): Trist*, me  siento mal; llor*\n\nAlegr\u00eda (+): feliz, alegr*, feliz")
    expect_equal(lines$entries, entries)
    expect_equal(lines$categories, names)
    expect_equal(ns$.nl_read_dictionary("# Tristeza (\u2212)\ntrist*\nme siento mal, llor*\n# Alegr\u00eda (+)\nfeliz\nalegr*")[1:2], lines[1:2])
    sheet <- "Palabra\tCategor\u00eda\ntrist*\tTristeza (-)\t1\nme siento mal\tTristeza\t1\nllor*\ttristeza\t1\nrisa\tTristeza\t0\nfeliz\tAlegr\u00eda (+)\nalegr*\tAlegr\u00eda (+)"
    expect_equal(ns$.nl_read_dictionary(sheet)[1:2], lines[1:2])
    liwc <- ns$.nl_read_dictionary("%\n1\tPosemo\n2\tNegemo\n%\nhappy*\t1\nsad\t2\nbittersweet\t1\t2")
    expect_equal(liwc$categories$name, c("Posemo", "Negemo"))
    expect_equal(liwc$entries$entry, c("happy*", "bittersweet", "sad", "bittersweet"))
    expect_equal(liwc$repeated, "bittersweet")
})

test_that("what cannot be placed in the dictionary is told, and nothing is read from nothing", {
    read <- ns$.nl_read_dictionary("suelta\nMiedo: miedo\nVac\u00eda:")
    expect_equal(read$lost, "suelta")
    expect_equal(read$empty, "Vac\u00eda")
    expect_equal(read$categories$name, "Miedo")
    expect_equal(nrow(ns$.nl_read_dictionary("")$entries), 0)
})

test_that("every word of the dictionary is found with its accents, written in either way", {
    words <- c("\u00e1nimo", "canci\u00f3n", "coraz\u00f3n", "d\u00e9bil", "ag\u00fcero", "ni\u00f1ez", "p\u00e1nico", "raz\u00f3n", "t\u00fa", "\u00daltimo")
    expect_equal(sort(unique(find(paste(words, collapse = " . "), tolower(words))$entry)), seq_along(words))
    apart <- stringi::stri_trans_nfd(words)
    expect_false(any(apart[-1] == words[-1]))
    expect_equal(sort(unique(find(paste(apart, collapse = " . "), tolower(words))$entry)), seq_along(words))
    # An accent changes the word, unless the user asks to ignore it.
    # ES: Una tilde cambia la palabra, salvo que el usuario pida no mirarla.
    expect_equal(nrow(find("panico y corazon", c("p\u00e1nico", "coraz\u00f3n"))), 0)
    expect_equal(nrow(find("panico y corazon", c("p\u00e1nico", "coraz\u00f3n"), no_accents = TRUE)), 2)
    expect_equal(nrow(find("ano y a\u00f1o", "ano", no_accents = TRUE)), 1)
})

test_that("the counts are the ones of quanteda, with asterisks, expressions and words in several categories", {
    padded <- tokens(as.character(data$relato))
    entries <- data.frame(class = c(1, 1, 1, 1, 2, 2, 2, 2), entry = c("me*", "me invad\u00eda", "invad\u00eda", "la tristeza", "mi", "mi primer a\u00f1o", "primer", "a*"))
    hits <- ns$.nl_find_entries(padded, entries, window = 0)
    own <- as.matrix(quanteda::dfm(quanteda::tokens_lookup(padded, quanteda::dictionary(split(entries$entry, entries$class)), nested_scope = "key")))
    expect_equal(unname(table(factor(hits$doc, seq_along(padded)), hits$class) |> unclass()), unname(own), ignore_attr = TRUE)
    words <- quanteda::ntoken(padded, remove_padding = TRUE)
    expect_equal(ns$.nl_dictionary_scores(hits, words, c(0, 0))$percent, unname(100 * own / words), ignore_attr = TRUE)
})

test_that("a word is denied only when the negation reaches it", {
    denied <- function(text, entry, ...) find(text, entry, ...)$negated
    expect_true(denied("no tengo mucho miedo", "miedo"))
    expect_false(denied("no tengo por qu\u00e9 sentir miedo", "miedo"))
    expect_true(denied("no tengo por qu\u00e9 sentir miedo", "miedo", window = 5))
    expect_false(denied("no, estoy feliz", "feliz"))
    expect_false(denied("sin embargo feliz", "feliz"))
    expect_false(denied("vivo sin ganas", "sin ganas"))
    expect_false(denied("no tengo miedo", "miedo", window = 0))
    expect_true(denied("I didn't feel sad", "sad", language = "en"))
    expect_true(denied("I didn\u2019t feel sad", "sad", language = "en"))
    expect_equal(nrow(find(c("no", "miedo"), "miedo")), 1)
    expect_false(find(c("no", "miedo"), "miedo")$negated)
})

test_that("the three ways to treat what is denied", {
    entries <- data.frame(class = 1:2, entry = c("feliz", "triste"))
    hits <- ns$.nl_find_entries(tokens("no estoy triste . feliz feliz siempre"), entries, "no")
    score <- function(negation) ns$.nl_dictionary_scores(hits, 6, c(1, -1), negation)
    expect_equal(score("apart")$percent, 100 * cbind(2, 0) / 6)
    expect_equal(score("apart")$balance, 100 * 2 / 6)
    expect_equal(score("turn")$balance, 100 * 3 / 6)
    expect_equal(score("count")$balance, 100 * 1 / 6)
    expect_null(ns$.nl_dictionary_scores(hits, 6, c(1, 0))$balance)
    expect_true(is.na(ns$.nl_dictionary_scores(hits, 0, c(1, -1))$balance))
})

test_that("the coverage counts each word once, and the parts of a text add up to it", {
    entries <- data.frame(class = c(1, 2, 2), entry = c("me siento mal", "mal", "sol"))
    padded <- tokens(c("me siento mal con el sol", "luna luna , mar"))
    hits <- ns$.nl_find_entries(padded, entries)
    made <- ns$.nl_dictionary_coverage(padded, hits, 1:2, c("me", "con", "el"))
    expect_equal(made$rows$known, c(4, 3))
    expect_equal(made$rows$said, c(9, 6))
    expect_equal(made$each, c(100 * 4 / 6, 0))
    expect_equal(made$missing$term, c("luna", "mar"))
    padded <- tokens(as.character(data$relato))
    hits <- ns$.nl_find_entries(padded, ns$.nl_read_dictionary(written)$entries, window = 0)
    words <- quanteda::ntoken(padded, remove_padding = TRUE)
    parts <- ns$.nl_trajectory(padded, hits, c(-1, -1, 1, 1), 4, least = 1)
    whole <- ns$.nl_dictionary_scores(hits, words, c(-1, -1, 1, 1))
    # The parts differ in one word at most.
    # ES: Las partes difieren en una palabra como mucho.
    expect_lt(max(abs(rowsum(parts$scores[, 1], parts$unit)[, 1] / 4 - whole$percent[, 1])), 0.15)
})

# -----------------------------------------------------------------------------
# The analysis
# ES: El análisis
# -----------------------------------------------------------------------------
analysis <- function(..., save = FALSE, dictionary = written, data = get("data", parent.env(environment()))) {
    opts <- ns$emotionsOptions$new(source = "column", text = "relato", dictionary = dictionary, language = "es", shuffles = 499, ...)
    if (save)
        opts$.__enclos_env__$private$..scoresOV$value <- list(value = TRUE, synced = FALSE)
    a <- ns$emotionsClass$new(options = opts, data = data)
    a$init()
    a$run()
    a
}
notices <- function(a) paste(vapply(Filter(function(x) inherits(x, "Notice"), a$results$items), function(x) x$content, ""), collapse = "\n")

test_that("the stories that get better and the ones that get worse change in opposite ways, and the state holds no passages", {
    a <- analysis(group = "trayectoria", docId = "id", save = TRUE, showPassages = TRUE)
    rows <- a$results$withinGroups$asDF
    expect_equal(nrow(rows), 5)
    expect_true(all(rows$adjusted < 0.05))
    balance <- rows$estimate[5]
    better <- startsWith(rows$contrast[1], "mejora")
    expect_gt(if (better) balance else -balance, 15)
    expect_match(a$results$withinPlotReading$content, "The test confirms that the groups change in a different way", fixed = TRUE)
    # The categories of the balance.
    # ES: Las categorías del balance.
    saved <- a$results$scoresOV$.__enclos_env__$private
    expect_equal(saved$.titles, c("Tristeza", "Miedo", "Alegr\u00eda", "Calma", "Balance", "Recognised (%)"))
    value <- function(i) saved$.values[[i]]
    expect_equal(value(5), value(3) + value(4) - value(1) - value(2))
    states <- lapply(Filter(function(x) !is.null(x$state), a$results$items), function(x) x$state)
    said <- utils::capture.output(utils::str(states, nchar.max = 1e6, vec.len = 1e4, list.len = 1e4))
    passage <- gsub("[][]", "", a$results$passages$asDF$fragment[1])
    expect_false(any(grepl(passage, said, fixed = TRUE)))
})

test_that("the code of the record gives the scores of the report", {
    a <- analysis(group = "trayectoria", docId = "id", save = TRUE, negation = "turn", extraNegators = "apenas")
    env <- new.env(parent = globalenv())
    env$data <- data
    folder <- withr::local_tempdir()
    writeLines(enc2utf8(written), file.path(folder, "dictionary.txt"), useBytes = TRUE)
    withr::local_dir(folder)
    withr::with_preserve_seed({ kind <- RNGkind(); out <- eval(parse(text = a$results$reproducibilityCode$content), env); do.call(RNGkind, as.list(kind)) })
    expect_equal(env$scores[, 5], a$results$scoresOV$.__enclos_env__$private$.values[[5]])
    expect_equal(out$estimate, a$results$effects$asDF$estimate)
})

test_that("what is missing or doubtful is said, and nothing is calculated without a dictionary", {
    a <- analysis(dictionary = "")
    expect_match(a$results$start$content, "ictionary", fixed = TRUE)
    expect_false(a$results$categoryTable$visible)
    expect_error(analysis(dictionary = "A: zzzz"), "None|none")
    said <- notices(analysis(dictionary = "suelta\nMiedo: miedo*, alegria\nAlegr\u00eda: alegr*, miedo*\nNada: zzzz\nVac\u00eda:"))
    expect_match(said, "suelta", fixed = TRUE)
    expect_match(said, "Vac\u00eda", fixed = TRUE)
    expect_match(said, "Nada", fixed = TRUE)
    expect_match(said, "alegria", fixed = TRUE)
    expect_match(said, "miedo*", fixed = TRUE)
    # Without signs there is no balance, and without groups no comparison.
    # ES: Sin signos no hay balance, y sin grupos no hay comparación.
    plain <- analysis(dictionary = "Miedo: miedo*")
    expect_equal(nrow(plain$results$within$asDF), 1)
    expect_false(plain$results$withinGroups$visible)
    expect_false(plain$results$effects$visible)
    expect_false(grepl("balance", plain$results$conclusion$content))
})

test_that("few people and short texts are described without a test", {
    a <- analysis(data = data[1:3, ], group = "trayectoria", docId = "id")
    expect_true(all(is.na(a$results$within$asDF$p)))
    short <- analysis(data = transform(data[1:20, ], relato = substr(as.character(relato), 1, 90)), dictionary = "A: a*, m*")
    expect_false(short$results$withinPlot$visible)
    expect_match(notices(short), "words", fixed = TRUE)
})

test_that("a category without a single use is left out of the calculation", {
    ns <- asNamespace("NarrativeLab")
    dictionary <- ns$.nl_read_dictionary("Nada (+): zzzz\nAlegria (+): feliz, alegr*\nPena (-): triste*")
    padded <- ns$.nl_tokens(c("estoy feliz y triste", "alegre"), padding = TRUE)
    out <- ns$.nl_drop_unfound(dictionary, ns$.nl_find_entries(padded, dictionary$entries))
    expect_identical(out$dictionary$categories$name, c("Alegria", "Pena"))
    expect_identical(out$lost$name, "Nada")
    expect_identical(sort(unique(out$dictionary$entries$class)), 1:2)
})
