# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------


# -----------------------------------------------------------------------------
# The portrait of each side of a comparison: what its words say together.
# ES: El retrato de cada lado de una comparación: lo que sus palabras dicen juntas.
#
# The table of Compare Groups goes word by word. These functions put the words together, for the
# interpretation: which ones the same people say, how many people they reach, which ones both sides
# use alike and which ones make the distance between the sides. None depends on jmvcore.
# ES: La tabla de Comparar grupos va palabra a palabra. Estas funciones las juntan para la interpretación:
# cuáles dicen las mismas personas, a cuántas alcanzan, cuáles usan igual ambos lados y cuáles
# hacen la distancia entre ellos. Ninguna depende de jmvcore.
# -----------------------------------------------------------------------------

# People by words: does each person say each word?
# ES: Personas por palabras: ¿dice cada persona cada palabra?
.nl_said_by <- function(counts, people, terms) {
    x <- as.matrix(counts[, terms, drop = FALSE])
    rowsum((x > 0) + 0, people) > 0
}

# -----------------------------------------------------------------------------
# .nl_bundles()
#
# Words that the same people tend to say: they may be one subject.
# Input: said - .nl_said_by() of one side; least - people who have to say two words to join them.
# Output: a list, from the bundle of most people to the one of fewest, of list(terms, people): people is
#   how many say at least two of its words. Two words are joined when their correlation between people is
#   0.2 or more, and the bundles are the communities of that network.
# ES: Palabras que suelen decir las mismas personas: pueden ser un mismo asunto. Dos palabras se unen si su
# correlación entre personas es 0,2 o más, y los grupos son las comunidades de esa red. `people` es cuántas
# personas dicen al menos dos de sus palabras.
# -----------------------------------------------------------------------------
.nl_bundles <- function(said, least = 3, limit = 0.2) {
    varies <- colSums(said) > 0 & colSums(said) < nrow(said)
    said <- said[, varies, drop = FALSE]
    if (ncol(said) < 2)
        return(list())
    together <- crossprod(said)
    pairs <- which(upper.tri(together) & together >= least & stats::cor(said) >= limit, arr.ind = TRUE)
    if (nrow(pairs) == 0)
        return(list())
    graph <- igraph::make_graph(c(t(pairs)), n = ncol(said), directed = FALSE)
    community <- igraph::membership(igraph::cluster_fast_greedy(graph, weights = stats::cor(said)[pairs]))
    out <- lapply(which(table(community) > 1), function(i) {
        own <- which(community == i)
        list(terms = colnames(said)[own], people = sum(rowSums(said[, own, drop = FALSE]) > 1))
    })
    unname(out[order(-vapply(out, `[[`, 0, "people"))])
}

# -----------------------------------------------------------------------------
# .nl_portraits()
#
# Input: counts, people, level - as .nl_compare(); words - its table; first - how many words of each side
#   are looked at together.
# Output: per level, list(name, people, others, more, less, reach, reach_others, looked, bundles). `more` and
#   `less` are the rows of the words that differ, from the clearest; reach is how many people of the side say at
#   least one of the first `looked` words, and reach_others, how many of the rest.
# ES: Por nivel, las palabras que difieren de más a menos claras, cuántas personas de su lado y del resto
# dicen al menos una de las primeras, y cuáles van juntas.
# -----------------------------------------------------------------------------
.nl_portraits <- function(counts, people, level, words, first = 10) {
    level <- droplevels(as.factor(level))
    differ <- words[words$adjusted <= 0.05, ]
    differ <- differ[order(differ$adjusted, differ$p, -abs(differ$ratio)), ]
    two <- nlevels(level) == 2
    lapply(levels(level), function(l) {
        # With two levels there is one contrast, and what is less in one is more in the other.
        # ES: Con dos niveles hay un contraste, y lo que es menos en uno es más en el otro.
        up <- if (two) (differ$contrast == l) == (differ$ratio > 0) else differ$contrast == l & differ$ratio > 0
        more <- differ[up, ]
        here <- level == l
        looked <- utils::head(more$term, first)
        reach <- function(rows) if (length(looked) == 0) 0L
            else sum(rowSums(.nl_said_by(counts[rows, ], people[rows], looked)) > 0)
        list(name = l, people = length(unique(people[here])), others = length(unique(people[!here])), more = more,
             less = if (!two) differ[differ$contrast == l & differ$ratio < 0, ], reach = reach(here), reach_others = reach(!here),
             looked = length(looked),
             bundles = .nl_bundles(.nl_said_by(counts[here, ], people[here], utils::head(more$term, 30))))
    })
}

# -----------------------------------------------------------------------------
# .nl_alike()
# The words of which it can be said that every side uses them about the same: their whole interval is inside
# half and double. Not to differ is not enough, because few people leave wide intervals.
# ES: Las palabras de las que se puede decir que todos los lados las usan más o menos igual: su intervalo entero
# está entre la mitad y el doble. No diferir no basta, porque con pocas personas los intervalos son anchos.
# -----------------------------------------------------------------------------
.nl_alike <- function(words) {
    inside <- !is.na(words$lower) & words$lower > -1 & words$upper < 1
    terms <- words$term[!words$term %in% words$term[!inside]]
    rate <- tapply(words$rate_a + words$rate_b, words$term, max)
    unique(terms[order(-rate[terms])])
}

# -----------------------------------------------------------------------------
# .nl_distance_words()
# The words that make half of the distance between two groups. The similarity is a cosine, so 1 minus it
# is half the sum of the squared differences of the two profiles: the part of each word is exact.
# ES: Las palabras que hacen la mitad de la distancia entre dos grupos. La similitud es un coseno, así que 1
# menos ella es la mitad de la suma de las diferencias al cuadrado de los dos perfiles: la parte de cada palabra es
# exacta.
# -----------------------------------------------------------------------------
.nl_distance_words <- function(counts, level) {
    profile <- function(l) {
        x <- quanteda::colSums(counts[level == l, ])
        x / sqrt(sum(x^2))
    }
    part <- (profile(levels(level)[1]) - profile(levels(level)[2]))^2
    part <- sort(part, decreasing = TRUE)
    if (sum(part) == 0)
        return(character())
    names(part)[seq_len(which(cumsum(part) >= sum(part) / 2 - 1e-12)[1])]
}

# The similarity of each person with themselves between two moments.
# ES: La similitud de cada persona consigo misma entre dos momentos.
.nl_own_similarity <- function(counts, people, level) {
    person <- unique(people)
    x <- as.matrix(counts[level == levels(level)[1], ])[match(person, people[level == levels(level)[1]]), , drop = FALSE]
    y <- as.matrix(counts[level == levels(level)[2], ])[match(person, people[level == levels(level)[2]]), , drop = FALSE]
    data.frame(person = person, cosine = unname(rowSums(x * y) / sqrt(rowSums(x^2) * rowSums(y^2))))
}
