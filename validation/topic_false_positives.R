# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# False positives of the test of topics and variables when no topic depends on the group.
# ES: Falsos positivos de la prueba de temas y variables cuando ningún tema depende del grupo.
#
# Each person has their own mixture of four topics, and their texts resemble it. Four ways to test the group:
#   usual      stm with the group in the model and estimateEffect(), one row per text
#   blind      estimateEffect() after a model without the group
#   guided     people shuffled, with the scores of the model that had the group
#   people     people shuffled, with the scores of the model without the group: what NarrativeLab does
# The share of topics with p <= 0.05 has to be about 0.05 or less.
# ES: Cada persona tiene su mezcla de cuatro temas y sus textos se le parecen. «people» es lo que hace NarrativeLab. La
# proporción de temas con p <= 0,05 tiene que ser 0,05 o menos.
#
# Run from the root, with the module installed: Rscript validation/topic_false_positives.R [repeats]
# ES: Se ejecuta desde la raíz, con el módulo instalado.
# -----------------------------------------------------------------------------
repeats <- as.integer(c(commandArgs(TRUE), 200)[1])
k <- 4

simulate <- function(people, texts, size, seed) {
    set.seed(seed)
    mixture <- function(n, a) { x <- matrix(stats::rgamma(n * length(a), a), n, byrow = TRUE); x / rowSums(x) }
    beta <- mixture(k, rep(0.08, 150))
    own <- mixture(people, rep(0.5, k))
    who <- rep(seq_len(people), each = texts)
    theta <- t(vapply(who, function(p) { x <- stats::rgamma(k, 6 * own[p, ] + 0.05); x / sum(x) }, numeric(k)))
    counts <- t(vapply(seq_along(who), function(i) stats::rmultinom(1, size, theta[i, ] %*% beta)[, 1], numeric(150)))
    colnames(counts) <- sprintf("w%03d", 1:150)
    counts <- quanteda::as.dfm(counts[, colSums(counts > 0) >= 3])
    group <- factor(rep(c("a", "b"), length.out = people))[who]
    data <- data.frame(group = group)
    corpus <- quanteda::convert(counts, to = "stm")
    fit <- function(formula) suppressWarnings(stm::stm(corpus$documents, corpus$vocab, k, prevalence = formula, data = data, verbose = FALSE))
    blind <- fit(NULL)
    guided <- fit(~group)
    usual <- function(m) mean(vapply(summary(stm::estimateEffect(1:k ~ group, m, data))$tables, function(t) t[2, 4], 0) <= 0.05)
    ours <- function(m) mean(NarrativeLab:::.nl_effects(100 * m$theta, who, data, shuffles = 499, seed = seed)$rows$p <= 0.05)
    c(usual = usual(guided), blind = usual(blind), guided = ours(guided), people = ours(blind))
}

cases <- expand.grid(texts = c(1, 4), people = c(20, 60), size = c(15, 60))
cores <- if (.Platform$OS.type == "unix") parallel::detectCores() else 1L
found <- parallel::mclapply(seq_len(nrow(cases)), function(i) rowMeans(vapply(seq_len(repeats), function(r)
    simulate(cases$people[i], cases$texts[i], cases$size[i], 1000 * i + r), numeric(4))), mc.cores = cores)
out <- cbind(cases[c("people", "texts", "size")], round(do.call(rbind, found), 3))
print(out, row.names = FALSE)
utils::write.csv(out, "validation/topic_false_positives.csv", row.names = FALSE)
