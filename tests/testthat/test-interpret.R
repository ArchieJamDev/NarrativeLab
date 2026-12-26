# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# The interpretations: each sentence is checked against data whose answer is known by hand.
# ES: Las interpretaciones: cada frase se comprueba con datos cuya respuesta se conoce a mano.
# -----------------------------------------------------------------------------

lang <- list2env(list(tr = identity), parent = emptyenv())
say <- NarrativeLab:::.nl_say(lang)
ns <- asNamespace("NarrativeLab")
text <- function(...) paste(c(...), collapse = "\n")
# The keys of the sentences that a call writes.
# ES: Las claves de las frases que escribe una llamada.
keys <- function(f, ...) {
    used <- character()
    f(function(key, ...) {
        used <<- c(used, key)
        say(key, ...)
    }, ...)
    used
}

test_that("the corpus: who dominates, the lengths and the words that appear once", {
    size <- function(words, people = seq_along(words), ...)
        text(ns$.nl_read_size(say, lang, words, people, paste0("D", seq_along(words)), paste0("P", people), ...))
    even <- size(c(100, 110, 90))
    expect_match(even, "Nobody dominates the corpus: P2, who speaks most, says 36.7% of the words", fixed = TRUE)
    expect_match(even, "similar length, from 90 to 110", fixed = TRUE)
    leaning <- size(c(800, 50, 50, 100))
    expect_match(leaning, "P1 says 80.0% of all the words; if everyone spoke the same it would be 25.0%", fixed = TRUE)
    expect_match(leaning, "from 50 words (D2) to 800 (D1). One use of a word is 20.0 per 1000 in the shortest and 1.2", fixed = TRUE)
    # The documents of one person are added.
    # ES: Los documentos de una persona se suman.
    expect_match(size(c(100, 100, 100, 100, 100), c(1, 1, 1, 1, 2)), "P1, who speaks most, says 80.0%", fixed = TRUE)
    expect_match(size(c(100, 90), c(1, 1)), "The 2 documents come from one person", fixed = TRUE)
    expect_match(size(100), "one document, of 100 words", fixed = TRUE)
    expect_match(size(c(10, 10), kept = c(a = 5, b = 1, c = 2)), "8 words remain (40% of what was said), 3 of them distinct. 1 are said only once: any pattern has to come from the other 2", fixed = TRUE)
    expect_match(size(c(10, 10), asked = c(5, 20), said = c(10, 10), codes = c("P1", "P2")), "in 1 of the 2 interviews (P2)", fixed = TRUE)
})

test_that("the frequent words: shared, of one person, and the largest gap between groups", {
    terms <- data.frame(term = c("casa", "mar", "pan"), count = c(10, 8, 4), rate = c(10, 8, 4), people = c(6, 2, 4),
                        share = c(20, 75, 30), rate_1 = c(10, 1, 4), rate_2 = c(9, 9, NA))
    out <- text(ns$.nl_read_terms(say, lang, terms, 10, c("a", "b")))
    expect_match(out, "'casa' is the most used: 10 times, 10.0 per 1000 words, by 6 of the 10 people", fixed = TRUE)
    expect_match(out, "Of the first 3 of the table, 1 are used by at least half of the people: casa.", fixed = TRUE)
    expect_match(out, "at least half of their uses: mar (75%).", fixed = TRUE)
    expect_match(out, "'mar': 9.0 per 1000 words in 'b' and 1.0 in 'a'", fixed = TRUE)
    expect_match(text(ns$.nl_read_terms(say, lang, terms, 20)), "None of the first 3", fixed = TRUE)
    expect_null(ns$.nl_read_terms(say, lang, terms[0, ], 10))
    expect_equal(keys(ns$.nl_read_terms, lang, terms, 1), "first_term")
})

test_that("vocabulary and readability: what is missing, the groups and the change of each person", {
    values <- data.frame(words = c(200, 100, 60, 32, 300), ttr = c(0.4, 0.5, 0.6, 0.7, 0.3), mattr = c(0.7, 0.8, 0.6, NA, 0.72),
                         readability = c(60, 70, 80, 90, 50), sentence_length = 45)
    read <- function(people, moments, group = NULL, ...) ns$.nl_read_measures(
        say, values, paste0("D", 1:5), people, moments, group, 50, function(v) "easy", list(mattr = "MATTR", readability = "Reading"), ...)
    out <- text(read(1:5, rep("", 5), factor(c("a", "a", "b", "b", "b")), TRUE, TRUE))
    expect_match(out, "of every 50 words in a row about 36 are distinct (MATTR 0.71). MATTR goes from 0.60 in D3 to 0.80 in D2", fixed = TRUE)
    expect_match(out, "1 of the 5 documents are shorter than the window of 50 words", fixed = TRUE)
    expect_match(out, "With a window of 30 words, 5 of the 5", fixed = TRUE)
    expect_match(out, "rank correlation of -1.00", fixed = TRUE)
    expect_match(out, "The sentences have 45 words", fixed = TRUE)
    expect_match(out, "MATTR, median of each group: 'a' 0.75 (2 documents), 'b' 0.66 (2 documents)", fixed = TRUE)
    expect_match(out, "the smaller group has 2 documents.*t test")
    # Person 1: 60 to 70. Person 2: 80 to 90. Person 3 has one interview only.
    # ES: Persona 1: de 60 a 70. Persona 2: de 80 a 90. La persona 3 solo tiene una entrevista.
    out <- text(read(c(1, 1, 2, 2, 3), c("before", "after", "before", "after", "before"), NULL, FALSE, TRUE))
    expect_match(out, "Reading, from 'before' to 'after': it goes up in 2 of the 2 people with both and down in 0", fixed = TRUE)
    expect_match(out, "in these 2 people, save the measure as columns and use a repeated measures ANOVA", fixed = TRUE)
    expect_no_match(out, "MATTR", fixed = TRUE)
})

test_that("the words looked for: who says them, where, and what goes with them", {
    hits <- data.frame(term = c(rep(1, 8), 2), doc = c(1, 1, 1, 1, 1, 1, 2, 2, 3), from = c(95, 96, 97, 98, 99, 100, 10, 90, 1))
    near <- data.frame(term = c("mar", "sal"), together = c(6, 3), expected = c(1.5, 1), strength = c(2, 1.6), people = c(2, 1))
    out <- text(ns$.nl_read_search(say, lang, c("sol", "luna", "nube"), hits, 1:4, paste0("P", 1:4), rep(100, 4), near))
    expect_match(out, "'sol' appears 8 times and is used by 2 of the 4 people. P1 says 6 of them (75%)", fixed = TRUE)
    expect_match(out, "7 of the 8 uses are in the last third", fixed = TRUE)
    expect_match(out, "'luna' appears 1 times and is used by 1 of the 4 people.", fixed = TRUE)
    expect_match(out, "Not in the texts: nube.", fixed = TRUE)
    expect_match(out, "'mar': it is near 6 times, when 1.5 would be expected, and 2 people", fixed = TRUE)
    # Seen in jamovi with 0.3.1: 0.0467 was written as 0.0.
    # ES: Visto en jamovi con la 0.3.1: 0,0467 se escribía 0.0.
    expect_equal(vapply(c(0.0467, 0.0012, 0.4, 3), ns$.nl_small, ""), c("0.05", "0.001", "0.4", "3.0"))
    expect_match(out, "Only one person says these near them: sal.", fixed = TRUE)
    expect_no_match(out, "take it as a clue", fixed = TRUE)
    expect_in("none_shared", keys(ns$.nl_read_search, lang, "sol", hits[1:8, ], 1:4, paste0("P", 1:4), rep(100, 4), near[2, ]))
})

test_that("the network: its communities, the word that joins them and its separate pieces", {
    nodes <- data.frame(term = c("a", "b", "c", "d", "e", "f"), count = 6:1, between = c(0, 0.5, 0.4, 0, 0, 0), community = c(1, 1, 2, 2, 3, 3))
    links <- data.frame(from = c(1, 2, 3, 5), to = c(2, 3, 4, 6), weight = 3)
    read <- function(nodes, links) text(ns$.nl_read_together(say, lang, NULL, list(nodes = nodes, links = links), 5, 5, 2))
    out <- read(nodes, links)
    expect_match(out, "The 6 words of the network fall into 3 communities", fixed = TRUE)
    expect_match(out, "Community 2 (2 words): c, d.", fixed = TRUE)
    expect_match(out, "'b' joins words of 2 communities", fixed = TRUE)
    expect_match(out, "2 separate pieces", fixed = TRUE)
    expect_match(read(transform(nodes[1:2, ], community = 1), links[1, ]), "single community", fixed = TRUE)
})

compared <- function(...) {
    base <- data.frame(contrast = "x", term = c("uno", "dos", "tres"), a = 20, b = 5, rate_a = c(4, 1, 3), rate_b = c(1, 4, 0),
                       people_a = c(8, 2, 3), people_b = c(2, 6, 0), ratio = c(2, -2, 3), lower = c(1, -3, NA), upper = c(3, -1, NA),
                       p = 0.001, adjusted = 0.01, g2 = 20, stringsAsFactors = FALSE)
    utils::modifyList(base, list(...))
}
size <- data.frame(contrast = "x", a = 10, b = 10)

test_that("the words that differ are told from the side that says them more", {
    out <- text(ns$.nl_read_words(say, lang, compared(), c("x", "y"), size, "bh"))
    expect_match(out, "'uno' is said 4.0 times more in 'x' than in 'y': 4.0 against 1.0 per 1000 words, by 8 of 10 people against 2 of 10", fixed = TRUE)
    expect_match(out, "a difference from 2.0 to 8.0 times", fixed = TRUE)
    expect_match(out, "'dos' is said 4.0 times more in 'y' than in 'x': 4.0 against 1.0 per 1000 words, by 6 of 10 people against 2 of 10", fixed = TRUE)
    expect_match(out, "'tres' is only said in 'x', not in 'y': 3.0 per 1000 words, by 3 of 10 people", fixed = TRUE)
    expect_match(out, "one side never uses them: tres.", fixed = TRUE)
    expect_match(out, "fewer than half of the people of the side that says them more use them: tres.", fixed = TRUE)
    expect_no_match(out, "has none of its own|closest|G\u00b2")
    # With more than two groups, each one against the rest.
    # ES: Con más de dos grupos, cada uno frente al resto.
    expect_match(text(ns$.nl_read_words(say, lang, compared()[1, ], NULL, size, "bh")), "more in 'x' than in the rest", fixed = TRUE)
    all_x <- compared(ratio = c(2, 2, 3), lower = c(1, 1, NA), upper = c(3, 3, NA))
    expect_match(text(ns$.nl_read_words(say, lang, all_x, c("x", "y"), size, "bh")), "more in 'x': 'y' has none", fixed = TRUE)
})

test_that("when no word differs, it says which came closest and what could go unseen", {
    none <- compared(adjusted = c(0.4, 0.2, 0.9), p = c(0.04, 0.02, 0.5), g2 = c(20, 1, 1))
    out <- text(ns$.nl_read_words(say, lang, none, c("x", "y"), size, "bh"))
    expect_match(out, "with a corrected p of .200: 'dos'", fixed = TRUE)
    expect_match(out, "2 of the 3 comparisons have p \u2264 .05, and about 0 would", fixed = TRUE)
    expect_match(out, "at least 2.0 times above or below", fixed = TRUE)
    expect_match(out, "would also mark 1 words that the test by people does not support. For example, 'uno': 25 uses by 10 people", fixed = TRUE)
    wide <- text(ns$.nl_read_words(say, lang, compared(adjusted = 0.5, lower = -1, upper = 3)[1, ], c("x", "y"), size, "bh"))
    expect_match(wide, "from 2.0 times less to 8.0 times more", fixed = TRUE)
})

test_that("the whole is read together with the words", {
    found <- function(p, n = 1) data.frame(one = c("a", "a", "b")[1:n], two = c("b", "c", "c")[1:n], cosine = c(0.5, 0.7, 0.9)[1:n],
                                           shuffled = 0.8, p = p)
    read <- function(...) keys(ns$.nl_read_similarity, lang, ...)
    expect_in(c("less_alike", "both_levels"), read(found(0.01), "casa"))
    expect_in(c("less_alike", "spread_difference"), read(found(0.01), character()))
    expect_in(c("as_alike", "few_words"), read(found(0.4), "casa"))
    expect_in(c("as_alike", "no_level"), read(found(0.4), character()))
    out <- text(ns$.nl_read_similarity(say, lang, found(c(0.01, 0.2, 0.3), 3), character()))
    expect_match(out, "1 of the 3 pairs are less alike than chance gives: 'a' with 'b'", fixed = TRUE)
    expect_match(out, "The least alike are 'a' and 'b' (0.50), and the most alike, 'b' and 'c' (0.90)", fixed = TRUE)
})

test_that("the sentences for a report give the numbers of the table", {
    sizes <- table(factor(rep(c("x", "y"), c(10, 9))))
    out <- ns$.nl_report_compare(say, compared(), TRUE, sizes, FALSE, 19, "bh", 95)
    expect_match(out, "The rates of 3 words were compared between 'x' (n = 10) and 'y' (n = 9)", fixed = TRUE)
    expect_match(out, "3 differed: 'tres' (log-ratio = 3.00, p = .010); 'uno' (log-ratio = 2.00, 95% CI [1.00, 3.00], p = .010)", fixed = TRUE)
    expect_match(ns$.nl_report_compare(say, compared(adjusted = 0.3), TRUE, sizes, TRUE, 10, "max", 95), "in 10 people.*Westfall-Young.*None differed \\(lowest p: \\.300\\)")
})

test_that("the interpretations change with the data: no sentence without a value is in all of them", {
    read_all <- function(answers, side) {
        d <- data.frame(id = sprintf("P%02d", seq_along(answers)), side = factor(side), text = answers, stringsAsFactors = FALSE)
        run <- function(name, ...) {
            a <- ns[[paste0(name, "Class")]]$new(options = ns[[paste0(name, "Options")]]$new(source = "column", text = "text",
                                                                                              docId = "id", ...), data = d)
            a$init()
            a$run()
            blocks <- Filter(function(it) grepl("Reading$", it$name) && it$visible, a$results$items)
            # Without the title of the block, its first line.
            # ES: Sin el título del bloque, su primera línea.
            unlist(lapply(blocks, function(it) strsplit(it$content, "\n\n", fixed = TRUE)[[1]][-1]))
        }
        c(run("textdesc", group = "side", showReading = TRUE, minCount = 1), run("wordcontext", search = "mar", minNear = 1, minLink = 1),
          run("comparegroups", group = "side", minCount = 1, minPeople = 1, shuffles = 199))
    }
    one <- read_all(rep(c("El mar azul trae sal y viento a la playa vieja.", "La casa grande tiene pan, mesa y mar cerca."), 6), rep(c("a", "b"), 6))
    two <- read_all(c(paste(rep("Mi madre mira el mar y calla. Nadie dijo nada del barco ni del puerto.", 12), collapse = " "),
                      rep("Trabajo, mar y silencio en casa.", 3), "Ayer fui al puerto.", "Hoy no hay mar.", "Quiero volver al barco."),
                    c("a", "a", "a", "a", "b", "b", "b"))
    expect_gt(length(one), 8)
    expect_gt(length(two), 8)
    expect_equal(intersect(one, two), character(), info = paste(intersect(one, two), collapse = "\n"))
})
