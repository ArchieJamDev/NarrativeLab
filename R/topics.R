# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# Topics: what many texts speak of, with stm.
# ES: Temas: de qué hablan muchos textos, con stm.
#
# A topic is a group of words that appear together. Each text has a part of every topic. stm finds both things, and
# nothing of its calculation is changed here. The variables of the people do not enter the model: when they do, stm pulls the
# scores of each person towards their group, and then the difference between groups is partly made by the model
# (validation/topic_false_positives.R). They are tested afterwards, by people, in R/effects.R.
# ES: Un tema es un grupo de palabras que aparecen juntas, y cada texto tiene una parte de cada tema. stm halla ambas
# cosas, y aquí no se cambia nada de su cálculo. Las variables de las personas no entran en el modelo: si entran, stm
# acerca las puntuaciones de cada persona a su grupo, y la diferencia entre grupos la hace en parte el modelo.
# Se prueban después, por personas, en R/effects.R.
#
# None of these functions depends on jmvcore.
# ES: Ninguna de estas funciones depende de jmvcore.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# .nl_pieces()
# The texts whole or cut into segments: with long interviews, one text speaks of everything and the topics cannot be told apart.
# Output: list(text, doc), as .nl_segments().
# ES: Los textos enteros o cortados en segmentos: en una entrevista larga se habla de todo, y los temas no se
# pueden separar.
# -----------------------------------------------------------------------------
.nl_pieces <- function(docs, cut = FALSE, size = 40, checkpoint = function() NULL) {
    if (cut) .nl_segments(docs, size, checkpoint) else list(text = unname(docs), doc = seq_along(docs))
}

# -----------------------------------------------------------------------------
# .nl_topics()
#
# Input: counts - pieces by words (.nl_segment_counts()); k - topics; seed; checkpoint - called every five steps of stm; most -
#   steps, as in stm.
# Output: list(share: pieces by topics, NA for a piece without words; word: topics by words, the probability of
#   each word; steps; settled; model, texts), or NULL when stm cannot make k topics with these texts.
# ES: La parte de cada tema en cada trozo (NA sin palabras), la probabilidad de cada palabra en cada tema, los pasos dados y
# si llegó a un resultado estable. NULL si stm no puede formar k temas con estos textos.
# -----------------------------------------------------------------------------
.nl_topics <- function(counts, k, seed = 1234, checkpoint = function() NULL, most = 500) {
    used <- which(quanteda::rowSums(counts) > 0)
    if (length(used) <= k || ncol(counts) <= k)
        return(NULL)
    texts <- quanteda::convert(counts[used, ], to = "stm")
    # A few steps at a time, each run going on from the last one, so that jamovi can stop it: the result is the one of a single run.
    # ES: Unos pocos pasos cada vez, y cada tanda sigue donde quedó la anterior, para que jamovi pueda detenerlo: el resultado es el de
    # una sola ejecución.
    made <- NULL
    repeat {
        checkpoint()
        made <- tryCatch(.nl_with_seed(seed, suppressWarnings(stm::stm(
            texts$documents, texts$vocab, K = k, init.type = "Spectral", seed = seed, verbose = FALSE, model = made,
            max.em.its = 5 + if (is.null(made)) 0 else made$convergence$its))), error = function(e) {
                .nl_keep_restart(e)
                NULL
            })
        if (is.null(made))
            return(NULL)
        if (isTRUE(made$convergence$converged) || made$convergence$its >= most)
            break
    }
    share <- matrix(NA_real_, nrow(counts), k)
    share[used, ] <- made$theta
    word <- exp(made$beta$logbeta[[1]])
    colnames(word) <- made$vocab
    list(share = share, word = word[, quanteda::featnames(counts), drop = FALSE], steps = made$convergence$its,
         settled = isTRUE(made$convergence$converged), model = made, texts = texts$documents)
}

# The score of each unit (document, person): the mean of its pieces, each one by its number of words.
# ES: La puntuación de cada unidad (documento o persona): la media de sus trozos, cada uno según sus palabras.
.nl_unit_scores <- function(share, words, unit, n) {
    known <- !is.na(share[, 1])
    size <- c(Matrix::rowSums(Matrix::sparseMatrix(unit[known], seq_len(sum(known)), x = words[known], dims = c(n, sum(known)))))
    sums <- matrix(0, n, ncol(share))
    totals <- rowsum(share[known, , drop = FALSE] * words[known], unit[known])
    sums[as.integer(rownames(totals)), ] <- totals
    sums / ifelse(size > 0, size, NA)
}

# -----------------------------------------------------------------------------
# .nl_topic_words()
#
# Output: a row per topic and word, the first `top` of each topic: percent (of what is said in the topic), own (how much of
#   the use of the word is of this topic, %) and people (who say it in a text whose main topic is this one).
#   order - "often", the most probable words, or "own", stm's FREX, which weighs how probable and how exclusive they are.
# ES: Una fila por tema y palabra: qué parte ocupa de lo dicho en el tema, qué parte de su uso es de este tema y
# cuántas personas la dicen en un texto cuyo tema principal es este. order: las más probables, o FREX de stm, que
# pondera lo probable y lo exclusivo.
# -----------------------------------------------------------------------------
.nl_topic_words <- function(found, counts, people, top = 10, order = "often") {
    k <- nrow(found$word)
    size <- quanteda::rowSums(counts)
    use <- found$word * colSums(found$share * size, na.rm = TRUE)
    own <- 100 * use / rep(colSums(use), each = k)
    frex <- if (order == "own") stm::calcfrex(log(found$word), 0.5, quanteda::colSums(counts))
    main <- .nl_main_class(found$share)
    present <- quanteda::dfm_weight(counts, scheme = "boolean")
    do.call(rbind, lapply(seq_len(k), function(topic) {
        best <- utils::head(if (is.null(frex)) order(-found$word[topic, ]) else frex[, topic], top)
        here <- which(main == topic)
        said <- vapply(best, function(w) length(unique(people[here[as.numeric(present[here, w]) > 0]])), 0L)
        data.frame(class = topic, word = best, term = colnames(found$word)[best], percent = 100 * found$word[topic, best], own = own[topic, best],
                   people = said, stringsAsFactors = FALSE)
    }))
}

# -----------------------------------------------------------------------------
# .nl_topic_table()
# Output: a row per topic: percent (of all that was said), people (those who give it at least 1/k of what they say, an equal
#   part), share (the largest part of the topic that is of one person, %), who, coherence and exclusivity, as stm.
# ES: Una fila por tema: qué parte es de todo lo dicho, a cuántas personas les ocupa al menos una parte igual (1/k), qué parte
# es de una sola persona, quién, y la coherencia y la exclusividad de stm.
# -----------------------------------------------------------------------------
.nl_topic_table <- function(found, words, people) {
    k <- ncol(found$share)
    said <- ifelse(is.na(found$share), 0, found$share) * words
    by_person <- rowsum(said, people)
    scores <- .nl_unit_scores(found$share, words, people, max(people))
    data.frame(class = seq_len(k), percent = 100 * colSums(said) / sum(said), people = as.integer(colSums(scores >= 1 / k, na.rm = TRUE)),
               share = 100 * apply(by_person, 2, max) / colSums(said), who = as.integer(rownames(by_person)[apply(by_person, 2, which.max)]),
               coherence = .nl_topic_coherence(found), exclusivity = stm::exclusivity(found$model, M = .nl_topic_m(found)), row.names = NULL)
}
.nl_topic_m <- function(found) min(10, ncol(found$word))
.nl_topic_coherence <- function(found) as.numeric(stm::semanticCoherence(found$model, found$texts, M = .nl_topic_m(found)))

# -----------------------------------------------------------------------------
# .nl_topic_steady()
#
# How much each topic depends on who is in the sample. The topics are made again `times` times without one person in five, and
# each new topic is paired with the one that it resembles most. Output: how many of its 10 first words return, as a mean; NULL
#   with fewer than 10 people or if none of the repetitions can be made.
# ES: Cuánto depende cada tema de quién está en la muestra. Los temas se forman otra vez sin una de cada cinco personas y
# cada tema nuevo se empareja con el que más se le parece. Salida: cuántas de sus 10 primeras palabras vuelven, en
# promedio; NULL con menos de 10 personas o si no se puede repetir.
# -----------------------------------------------------------------------------
.nl_topic_steady <- function(found, counts, people, times = 10, seed = 1234, checkpoint = function() NULL) {
    ids <- unique(people)
    k <- nrow(found$word)
    if (length(ids) < 10 || times < 1)
        return(NULL)
    first <- function(word) apply(word, 1, function(x) order(-x)[seq_len(min(10, length(x)))])
    mine <- first(found$word)
    drawn <- .nl_with_seed(seed, lapply(seq_len(times), function(i) sample(ids, ceiling(0.8 * length(ids)))))
    again <- lapply(drawn, function(some) {
        checkpoint()
        part <- counts[people %in% some, ]
        keep <- which(quanteda::colSums(part) > 0)
        new <- .nl_topics(part[, keep], k, seed, checkpoint)
        if (is.null(new))
            return(NULL)
        other <- matrix(keep[first(new$word)], ncol = k)
        shared <- vapply(seq_len(k), function(b) vapply(seq_len(k), function(a) length(intersect(mine[, a], other[, b])), 0L), integer(k))
        .nl_pair_up(shared)
    })
    again <- do.call(rbind, again)
    if (is.null(again)) NULL else colMeans(again) * 10 / nrow(mine)
}

# Pairs rows and columns so that the total is the largest. Output: the value of the pair of each row.
# ES: Empareja filas y columnas para que el total sea el mayor. Salida: el valor de la pareja de cada fila.
.nl_pair_up <- function(value) {
    k <- nrow(value)
    graph <- igraph::make_bipartite_graph(rep(c(FALSE, TRUE), each = k), c(rbind(rep(seq_len(k), k), k + rep(seq_len(k), each = k))))
    best <- igraph::max_bipartite_match(graph, weights = c(value) + 0.001)$matching[seq_len(k)] - k
    value[cbind(seq_len(k), best)]
}

# -----------------------------------------------------------------------------
# .nl_topic_choice()
# The same for several numbers of topics. Output: k, coherence, exclusivity (means) and steady (mean of the words that return).
# ES: Lo mismo con varios números de temas: medias de coherencia, exclusividad y palabras que vuelven.
# -----------------------------------------------------------------------------
.nl_topic_choice <- function(counts, people, ks, times = 10, seed = 1234, checkpoint = function() NULL) {
    do.call(rbind, lapply(ks, function(k) {
        found <- .nl_topics(counts, k, seed, checkpoint)
        if (is.null(found))
            return(NULL)
        steady <- .nl_topic_steady(found, counts, people, times, seed, checkpoint)
        data.frame(k = k, coherence = mean(.nl_topic_coherence(found)), exclusivity = mean(stm::exclusivity(found$model, M = .nl_topic_m(found))),
                   steady = if (is.null(steady)) NA_real_ else mean(steady))
    }))
}

# -----------------------------------------------------------------------------
# .nl_topic_texts()
# The pieces where each topic takes most room, one per person first. Output: class, piece, percent.
# ES: Los trozos donde cada tema ocupa más, primero uno por persona.
# -----------------------------------------------------------------------------
.nl_topic_texts <- function(share, people, top = 3) do.call(rbind, lapply(seq_len(ncol(share)), function(topic) {
    here <- which(.nl_main_class(share) == topic)
    if (length(here) == 0)
        return(NULL)
    turn <- stats::ave(-share[here, topic], people[here], FUN = function(x) rank(x, ties.method = "first"))
    best <- utils::head(here[order(turn, -share[here, topic])], top)
    data.frame(class = topic, piece = best, percent = 100 * share[best, topic])
}))
