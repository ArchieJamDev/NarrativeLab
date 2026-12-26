# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# Frequencies, context and network (R/frequencies.R, R/context.R), against quanteda.
# ES: Frecuencias, contexto y red, contra quanteda.
# -----------------------------------------------------------------------------
interviews <- utils::read.csv(test_path("..", "..", "data", "narrativelab_entrevistas_es.csv"),
                              fileEncoding = "UTF-8-BOM", encoding = "UTF-8")
docs <- NarrativeLab:::.nl_documents(interviews$respuesta, interviews$participante)
toks <- NarrativeLab:::.nl_tokens(docs$text)
padded <- NarrativeLab:::.nl_tokens(docs$text, padding = TRUE)
words <- unname(quanteda::ntoken(toks))
people <- NarrativeLab:::.nl_people(docs)
stop_words <- NarrativeLab:::.nl_stopwords("es")
small <- function(text, ...) NarrativeLab:::.nl_tokens(stats::setNames(text, paste0("d", seq_along(text))), padding = TRUE, ...)

test_that("the frequencies are the ones of quanteda, by group too", {
    group <- factor(rep(c("a", "b"), 4))
    ours <- NarrativeLab:::.nl_frequencies(NarrativeLab:::.nl_ngrams(padded, 1, stop_words), words, people, group, top = 30)
    counts <- quanteda::dfm(quanteda::tokens_remove(toks, stop_words, valuetype = "fixed"))
    theirs <- quanteda.textstats::textstat_frequency(counts)
    theirs <- theirs[match(ours$term, theirs$feature), ]
    expect_equal(ours$count, theirs$frequency)
    expect_equal(ours$people, theirs$docfreq)
    expect_equal(ours$rate, 1000 * theirs$frequency / sum(words))
    by_group <- as.matrix(quanteda::dfm_group(counts, group))[, ours$term]
    expect_equal(ours$rate_1, unname(1000 * by_group["a", ] / sum(words[group == "a"])))
    expect_equal(ours$share, unname(100 * apply(as.matrix(counts)[, ours$term], 2, max) / ours$count))
})

test_that("groups of words never cross a sentence, a turn or a removed number", {
    text <- paste("Quiero volver. Casa grande", NarrativeLab:::.nl_turn, "madre de familia, 3 hijos")
    grams <- function(n) quanteda::types(NarrativeLab:::.nl_ngrams(small(text), n, c("de")))
    expect_setequal(grams(2), c("quiero volver", "casa grande"))
    expect_setequal(grams(3), "madre de familia")
    expect_setequal(grams(1), c("quiero", "volver", "casa", "grande", "madre", "familia", "hijos"))
})

test_that("two interviews of a person count as one person", {
    d <- NarrativeLab:::.nl_documents(c("casa", "casa", "casa"), c("A", "A", "B"), c("1", "2", "1"), "interview")
    found <- NarrativeLab:::.nl_frequencies(NarrativeLab:::.nl_ngrams(small(d$text), 1), c(1, 1, 1), NarrativeLab:::.nl_people(d))
    expect_equal(found$people, 2)
    expect_equal(found$share, 200 / 3)
})

test_that("a document takes the group of its rows, and a mixed one is reported", {
    found <- NarrativeLab:::.nl_doc_groups(c("x", "x", "y", NA, "y"), list(c(1, 1, 2, 3, 1)), 3)
    expect_equal(as.character(found$group), c("x", "y", NA))
    expect_equal(found$mixed, 1)
})

test_that("the words near another are the ones of the co-occurrence matrix of quanteda", {
    hits <- NarrativeLab:::.nl_find(padded, "madre")
    near <- NarrativeLab:::.nl_neighbours(padded, hits, people, window = 5)
    matrix <- quanteda::fcm(padded, context = "window", window = 5, count = "frequency", tri = FALSE)
    theirs <- as.matrix(matrix["madre", ])[1, ]
    theirs <- theirs[theirs > 0 & !names(theirs) %in% c("", "madre")]
    expect_equal(stats::setNames(near$together, near$term)[names(theirs)], theirs)
    # What is near and what is expected add up to the same words.
    # ES: Lo que está cerca y lo esperado suman las mismas palabras.
    ids <- unlist(as.list(toks))
    expect_equal(near$expected, near$total * sum(near$together) / sum(ids != "madre"))
    expect_equal(near$strength, log2(near$together / near$expected))
})

test_that("a place near two of the searched words counts once", {
    toks <- small("sol casa luna")
    near <- NarrativeLab:::.nl_neighbours(toks, NarrativeLab:::.nl_find(toks, c("sol", "luna")), 1, window = 5)
    expect_equal(near$together, 1)
})

test_that("a search takes accents, endings and phrases, and never everything", {
    toks <- small(c("Mi casa, mis casas y el caso.", "Mi casa est\u00e1 lejos."))
    terms <- NarrativeLab:::.nl_search_terms(" Casa*, \u00abmi casa\u00bb ; *, est\u00e1, casa*")
    expect_equal(terms, c("casa*", "mi casa", "est\u00e1"))
    hits <- NarrativeLab:::.nl_find(toks, terms)
    expect_equal(as.vector(table(hits$term)), c(3, 2, 1))
    expect_equal(NarrativeLab:::.nl_forms(toks, hits, 1), c("casa", "casas"))
    expect_equal(nrow(NarrativeLab:::.nl_find(toks, "nada")), 0)
})

test_that("the passages keep the text as it is, and are spread along the corpus", {
    text <- c(d1 = "Yo, en mi Casa, dorm\u00eda.", d2 = "\u00bfLa casa? No.")
    found <- NarrativeLab:::.nl_passages(text, "casa", window = 3, most = 10)
    expect_equal(found$before, c(", en mi", "\u00bfLa"))
    expect_equal(found$term, c("Casa", "casa"))
    expect_equal(found$after, c(", dorm\u00eda.", "? No."))
    many <- stats::setNames(rep("casa casa casa", 10), paste0("d", 1:10))
    expect_equal(range(NarrativeLab:::.nl_passages(many, "casa", 1, 5)$doc), c(1, 10))
})

test_that("the words that go together are the ones of quanteda.textstats", {
    ours <- NarrativeLab:::.nl_collocations(padded, stop_words, people, size = 2, min_count = 2)
    theirs <- quanteda.textstats::textstat_collocations(
        quanteda::tokens_remove(padded, stop_words, valuetype = "fixed", padding = TRUE), size = 2, min_count = 2)
    theirs <- theirs[match(ours$term, theirs$collocation), ]
    expect_equal(ours$z, theirs$z)
    expect_equal(ours$lambda, theirs$lambda)
    expect_equal(ours$count, theirs$count)
    expect_true(all(ours$people <= ours$count & ours$people >= 1))
    expect_equal(nrow(NarrativeLab:::.nl_collocations(small("uno dos tres"), character(), 1)), 0)
    expect_equal(nrow(NarrativeLab:::.nl_collocations(small("uno"), character(), 1)), 0)
})

test_that("the network is always the same, and its numbers are the ones of igraph", {
    net <- NarrativeLab:::.nl_word_network(padded, stop_words, window = 5, size = 40, min_link = 2)
    expect_identical(net, NarrativeLab:::.nl_word_network(padded, stop_words, window = 5, size = 40, min_link = 2))
    expect_true(all(net$links$weight >= 2))
    graph <- igraph::graph_from_data_frame(net$links, directed = FALSE, vertices = data.frame(name = seq_len(nrow(net$nodes))))
    expect_equal(net$nodes$links, unname(igraph::degree(graph)))
    expect_equal(net$nodes$weight, unname(igraph::strength(graph, weights = net$links$weight)))
    expect_true(all(net$nodes$between >= 0 & net$nodes$between <= 1))
    sizes <- as.vector(table(net$nodes$community))
    expect_false(is.unsorted(rev(sizes)))
    expect_equal(nrow(NarrativeLab:::.nl_word_network(small("uno. dos."), character(), 1, 10, 5)$nodes), 0)
})

test_that("a word that is not in the texts does not stop the analysis", {
    toks <- NarrativeLab:::.nl_tokens(c(D1 = "el mar azul"), padding = TRUE)
    hits <- NarrativeLab:::.nl_find(toks, c("mar", "nube"))
    expect_equal(NarrativeLab:::.nl_forms(toks, hits, 1), "mar")
    expect_equal(NarrativeLab:::.nl_forms(toks, hits, 2), character())
})
