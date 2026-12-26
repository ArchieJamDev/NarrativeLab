# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# How a word is used and which words go with it.
# ES: Cómo se usa una palabra y qué palabras la acompañan.
#
# Everything here starts from .nl_tokens(padding = TRUE): what was removed leaves a gap, so
# the distance between two words is the one of the text. This file does not depend on
# jmvcore.
#
# ES: Todo parte de .nl_tokens(padding = TRUE): lo que se quitó deja un hueco, así que la
# distancia entre dos palabras es la del texto. Este archivo no depende de jmvcore.
#
# Workflow
# 1. .nl_search_terms(), .nl_find()   what the user wrote -> where it appears
# 2. .nl_passages()                   -> the passages around it
# 3. .nl_neighbours()                 -> the words that go with it
# 4. .nl_collocations()               corpus -> words that go together
# 5. .nl_word_network()               corpus -> network, centrality and communities
#
# ES: Flujo: lo que escribió el usuario y dónde aparece; los pasajes; las palabras que lo
# acompañan; las palabras que van juntas en el corpus; y la red.
# -----------------------------------------------------------------------------

# The words to look for, separated by commas: "madre, trabaj*, mi casa". An asterisk stands
# for any ending; a space joins words said in a row.
# ES: Las palabras que se buscan, separadas por comas. Un asterisco vale por cualquier
# terminación; un espacio une palabras seguidas.
.nl_search_terms <- function(x) {
    terms <- unlist(strsplit(tolower(.nl_clean_text(x)), "[,;]+"))
    terms <- trimws(gsub("[\"\u00ab\u00bb\u201c\u201d]", "", terms))
    # A term made only of asterisks would find every word.
    # ES: Un término hecho solo de asteriscos encontraría todas las palabras.
    unique(terms[grepl("[\\p{L}\\p{N}]", terms, perl = TRUE)])
}

# -----------------------------------------------------------------------------
# .nl_find()
# Output: one row per appearance: term (its position in `terms`), doc, from, to.
# ES: Una fila por aparición: término, documento, desde y hasta qué palabra.
# -----------------------------------------------------------------------------
.nl_find <- function(toks, terms) {
    found <- lapply(seq_along(terms), function(i) {
        at <- quanteda::index(toks, quanteda::phrase(terms[i]), valuetype = "glob")
        data.frame(term = rep(i, nrow(at)), doc = match(at$docname, quanteda::docnames(toks)),
                   from = at$from, to = at$to)
    })
    out <- do.call(rbind, c(list(data.frame(term = integer(), doc = integer(), from = integer(), to = integer())), found))
    out[order(out$doc, out$from, out$term), ]
}

# The forms of the corpus that a term found, the most used first.
# ES: Las formas del corpus que encontró un término, primero las más usadas.
.nl_forms <- function(toks, hits, term) {
    words <- as.list(toks)
    hits <- hits[hits$term == term, ]
    forms <- vapply(seq_len(nrow(hits)), function(i)
        paste(words[[hits$doc[i]]][hits$from[i]:hits$to[i]], collapse = " "), "")
    if (length(forms) == 0)
        return(character())
    counts <- table(forms)
    names(counts)[order(-counts, names(counts))]
}

# -----------------------------------------------------------------------------
# .nl_passages()
#
# Input: text - the texts of .nl_documents(); terms; window - words at each side; most.
# Output: doc, before, term, after, with the capitals and punctuation of the text. When there are more
#   than `most`, they are taken at equal steps along the corpus, not the first ones, which
#   would all be of the same people.
# ES: Los pasajes, con las mayúsculas y la puntuación del texto. Si hay más de los pedidos, se
# toman a pasos iguales a lo largo del corpus y no los primeros, que serían todos de las
# mismas personas.
# -----------------------------------------------------------------------------
.nl_passages <- function(text, terms, window, most) {
    toks <- quanteda::tokens(gsub(.nl_turn, "/", text, fixed = TRUE))
    found <- quanteda::kwic(toks, quanteda::phrase(terms), window = window, valuetype = "glob",
                            case_insensitive = TRUE)
    total <- nrow(found)
    # Two terms can find the same place.
    # ES: Dos términos pueden encontrar el mismo lugar.
    found <- found[!duplicated(data.frame(found$docname, found$from, found$to)), ]
    if (nrow(found) > most)
        found <- found[unique(round(seq(1, nrow(found), length.out = most))), ]
    tidy <- function(x) gsub(" ([.,;:!?\u2026)\\]\u00bb])", "\\1", gsub("([(\\[\u00a1\u00bf\u00ab]) ", "\\1", x, perl = TRUE), perl = TRUE)
    data.frame(doc = match(found$docname, names(text)), before = tidy(found$pre),
               term = as.character(found$keyword), after = tidy(found$post), stringsAsFactors = FALSE)
}

# -----------------------------------------------------------------------------
# .nl_neighbours()
#
# Input: toks; hits - .nl_find(); people - .nl_people(); window; stop_words; min_count; top; by -
#   "strength" or "count".
# Output: for each word near the searched ones: together (its uses within the window), total,
#   expected (the uses that would fall there if it were spread evenly along the corpus),
#   strength = log2(together / expected), people (who say it there). A place near two
#   searched words counts once.
#
# There is no test: the uses of a word by one person are not independent, and a p value
# would count them as if they were.
#
# ES: Para cada palabra cercana a las buscadas: usos dentro de la ventana, usos en total, los
# que caerían ahí si estuviera repartida por igual en el corpus, la fuerza (logaritmo en base 2
# de la razón) y cuántas personas la dicen ahí. No hay prueba: los usos de una palabra por
# una misma persona no son independientes, y un valor p los contaría como si lo fueran.
# -----------------------------------------------------------------------------
.nl_neighbours <- function(toks, hits, people, window, stop_words = character(), min_count = 1, top = Inf,
                           by = "strength") {
    types <- quanteda::types(toks)
    ids <- lapply(unclass(toks), as.integer)
    length_of <- lengths(ids)
    all_ids <- unlist(ids, use.names = FALSE)
    doc_of <- rep(seq_along(ids), length_of)
    start <- cumsum(c(0, length_of))[hits$doc]
    end <- start + length_of[hits$doc]
    node <- near <- logical(length(all_ids))
    for (i in seq_len(nrow(hits))) {
        node[start[i] + hits$from[i]:hits$to[i]] <- TRUE
        near[max(start[i] + 1, start[i] + hits$from[i] - window):min(end[i], start[i] + hits$to[i] + window)] <- TRUE
    }
    rest <- !node & all_ids > 0
    near <- near & rest
    together <- tabulate(all_ids[near], length(types))
    total <- tabulate(all_ids[rest], length(types))
    expected <- total * sum(near) / max(1, sum(rest))
    said_by <- unique(data.frame(id = all_ids[near], person = people[doc_of[near]]))
    out <- data.frame(term = types, together = together, total = total, expected = expected,
                      strength = log2(together / expected), people = tabulate(said_by$id, length(types)),
                      stringsAsFactors = FALSE)
    out <- out[out$together >= max(1, min_count) & !out$term %in% stop_words, ]
    main <- if (by == "count") -out$together else -out$strength
    other <- if (by == "count") -out$strength else -out$together
    utils::head(out[order(main, other, out$term), ], top)
}

# -----------------------------------------------------------------------------
# .nl_collocations()
#
# Input: toks; stop_words; people; size - 2 or 3; min_count; top.
# Output: the groups of words that follow each other more than their separate frequencies
#   explain: term, count, people, lambda and z of Blaheta & Johnson (2001), as
#   quanteda.textstats calculates them, from the largest z to the smallest.
# ES: Los grupos de palabras que se siguen más de lo que explican sus frecuencias por
# separado, con la lambda y la z de Blaheta y Johnson, tal como las calcula
# quanteda.textstats.
# -----------------------------------------------------------------------------
.nl_collocations <- function(toks, stop_words, people, size = 2, min_count = 2, top = Inf) {
    size <- as.integer(size)
    kept <- quanteda::tokens_remove(toks, stop_words, valuetype = "fixed", padding = TRUE)
    empty <- data.frame(term = character(), count = integer(), people = integer(), lambda = numeric(), z = numeric())
    groups <- quanteda::tokens_ngrams(kept, n = size, concatenator = " ")
    if (sum(quanteda::ntoken(groups)) == 0 || max(quanteda::colSums(quanteda::dfm(groups, tolower = FALSE))) < min_count)
        return(empty)
    found <- as.data.frame(quanteda.textstats::textstat_collocations(kept, size = size, min_count = min_count,
                                                                     tolower = FALSE))
    if (nrow(found) == 0)
        return(empty)
    found <- utils::head(found[order(-found$z, found$collocation), ], top)
    counts <- quanteda::dfm_match(quanteda::dfm(groups, tolower = FALSE), found$collocation)
    who <- colSums(rowsum(as.matrix(counts), people) > 0)
    data.frame(term = found$collocation, count = found$count, people = unname(who),
               lambda = found$lambda, z = found$z, stringsAsFactors = FALSE)
}

# -----------------------------------------------------------------------------
# .nl_word_network()
#
# Input: toks; stop_words; window; size - how many of the most used words; min_link - times
#   that two words must appear near each other to be joined.
# Output: list(nodes, links). nodes: term, count, links (words joined to it), weight (times
#   near them), between (the share of shortest paths that pass through it, 0 to 1),
#   community, x, y; links: from, to, weight. Words without a link are left out.
#
# The communities come from the greedy modularity algorithm (Clauset et al., 2004), which
# has no random step: the same texts always give the same groups. The two strongest traits
# of a word, being joined to many and lying between groups, are different things.
#
# ES: Los nodos y los enlaces de la red de las palabras más usadas. Las comunidades salen del
# algoritmo voraz de modularidad, que no tiene ningún paso al azar: los mismos textos dan
# siempre los mismos grupos. Estar unida a muchas palabras y quedar entre dos grupos son
# cosas distintas.
# -----------------------------------------------------------------------------
.nl_word_network <- function(toks, stop_words, window, size, min_link) {
    kept <- quanteda::tokens_remove(toks, stop_words, valuetype = "fixed", padding = TRUE)
    counts <- quanteda::colSums(quanteda::dfm(quanteda::tokens_remove(kept, ""), tolower = FALSE))
    words <- names(counts)[utils::head(order(-counts, names(counts)), size)]
    empty <- list(nodes = data.frame(), links = data.frame())
    if (length(words) < 2)
        return(empty)
    near <- quanteda::fcm(quanteda::tokens_select(kept, words, valuetype = "fixed", padding = TRUE),
                          context = "window", window = window, count = "frequency", tri = FALSE)
    near <- as.matrix(near)[words, words]
    diag(near) <- 0
    near[near < min_link] <- 0
    joined <- rowSums(near) > 0
    if (!any(joined))
        return(empty)
    near <- near[joined, joined]
    graph <- igraph::graph_from_adjacency_matrix(near, mode = "undirected", weighted = TRUE)
    weight <- igraph::E(graph)$weight
    position <- .nl_with_seed(1, igraph::layout_with_fr(graph, weights = sqrt(weight)))
    ends <- igraph::as_edgelist(graph, names = FALSE)
    community <- as.integer(igraph::membership(igraph::cluster_fast_greedy(graph, weights = weight)))
    # Numbered by size, so that community 1 is always the largest.
    # ES: Numeradas por tamaño: la comunidad 1 es siempre la mayor.
    community <- match(community, as.integer(names(sort(-table(community)))))
    list(nodes = data.frame(
             term = rownames(near), count = unname(counts[rownames(near)]),
             links = unname(igraph::degree(graph)), weight = unname(igraph::strength(graph)),
             between = unname(igraph::betweenness(graph, weights = 1 / weight, normalized = TRUE)),
             community = community, x = position[, 1], y = position[, 2], stringsAsFactors = FALSE),
         links = data.frame(from = ends[, 1], to = ends[, 2], weight = weight))
}
