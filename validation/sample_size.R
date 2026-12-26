# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# How many texts, and how long, the models of NarrativeLab need to find what is there. The limits of the warnings and of the Method Guide come from
# here.
# ES: Cuántos textos, y de qué longitud, necesitan los modelos de NarrativeLab para hallar lo que hay. De aquí salen los límites de los avisos y de la
# Guía de métodos.
#
# Texts are made from known topics: 4 of them, each with 30 words of its own and 80 words that all share (half of what is said).
#   topics      stm: share of the 4 topics found (cosine of the words >= 0.8) and share of runs that find all four
#   constructs  seededlda with 3 seed words for each of 3 topics: mean correlation of the score with the true part of the topic
#   reinert     rainette with 4 classes, each segment of one class: share of the segments put together as they were made
# ES: Los textos salen de temas conocidos: 4, cada uno con 30 palabras propias y 80 comunes (la mitad de lo que se dice).
#
# Run from the root, with the module installed: Rscript validation/sample_size.R [repeats]
# ES: Se ejecuta desde la raíz, con el módulo instalado.
# -----------------------------------------------------------------------------
repeats <- as.integer(c(commandArgs(TRUE), 30)[1])
ns <- asNamespace("NarrativeLab")

k <- 4
own <- 30
common <- 80
vocabulary <- sprintf("w%03d", seq_len(k * own + common))
# Word probabilities of each topic: a few words said much and many said little.
# ES: Las palabras de cada tema: unas pocas muy dichas y muchas poco.
topics <- t(vapply(seq_len(k), function(t) {
    p <- numeric(length(vocabulary))
    p[(t - 1) * own + seq_len(own)] <- 0.5 * (1 / seq_len(own)) / sum(1 / seq_len(own))
    p[k * own + seq_len(common)] <- 0.5 * (1 / seq_len(common)) / sum(1 / seq_len(common))
    p
}, numeric(length(vocabulary))))

make <- function(texts, words, mixed) {
    theta <- if (mixed) { g <- matrix(stats::rgamma(texts * k, 0.3), texts); g / rowSums(g) } else diag(k)[sample(rep_len(seq_len(k), texts)), ]
    counts <- t(vapply(seq_len(texts), function(i) stats::rmultinom(1, words, theta[i, ] %*% topics)[, 1], integer(length(vocabulary))))
    dimnames(counts) <- list(paste0("t", seq_len(texts)), vocabulary)
    list(counts = quanteda::as.dfm(counts), theta = theta)
}
cosine <- function(a, b) (a / sqrt(rowSums(a^2))) %*% t(b / sqrt(rowSums(b^2)))

run <- list(
    topics = function(texts, words) {
        x <- make(texts, words, TRUE)
        counts <- x$counts[, quanteda::colSums(x$counts) > 0]
        made <- ns$.nl_topics(counts, k, seed = 1)
        if (is.null(made)) return(c(0, 0))
        same <- cosine(made$word, topics[, match(quanteda::featnames(counts), vocabulary)])
        found <- 0
        while (max(same) >= 0.8) {
            at <- which(same == max(same), arr.ind = TRUE)[1, ]
            found <- found + 1
            same[at[1], ] <- 0
            same[, at[2]] <- 0
        }
        c(found / k, as.numeric(found == k))
    },
    constructs = function(texts, words) {
        x <- make(texts, words, TRUE)
        seeds <- lapply(1:3, function(t) vocabulary[(t - 1) * own + 1:3])
        made <- ns$.nl_constructs(x$counts[, quanteda::colSums(x$counts) > 0], seeds, residual = 1, seed = 1)
        if (is.null(made)) return(c(0, 0))
        r <- vapply(1:3, function(t) suppressWarnings(stats::cor(made$share[, t], x$theta[, t])), 0)
        r[is.na(r)] <- 0
        c(mean(r), as.numeric(all(r >= 0.7)))
    },
    reinert = function(segments, words) {
        x <- make(segments, words, FALSE)
        counts <- x$counts[, quanteda::colSums(x$counts) >= 3]
        quanteda::docvars(counts, "segment_source") <- seq_len(segments)
        made <- ns$.nl_reinert(counts, k, min_words = 1, min_members = 10)
        if (is.null(made)) return(c(0, 0))
        group <- made$group
        share <- ns$.nl_agreement(group, max.col(x$theta)) / 100
        c(share, as.numeric(share >= 0.8))
    })

cases <- rbind(expand.grid(method = c("topics", "constructs"), texts = c(25, 50, 100, 200, 400), words = c(15, 40, 120), stringsAsFactors = FALSE),
               expand.grid(method = "reinert", texts = c(50, 100, 200, 400, 800), words = c(8, 15, 30), stringsAsFactors = FALSE))
cores <- if (.Platform$OS.type == "unix") parallel::detectCores() else 1L
rates <- parallel::mclapply(seq_len(nrow(cases)), function(i) {
    x <- vapply(seq_len(repeats), function(j) {
        set.seed(1000 * i + j)
        suppressWarnings(suppressMessages(run[[cases$method[i]]](cases$texts[i], cases$words[i])))
    }, numeric(2))
    rowMeans(x)
}, mc.cores = cores, mc.preschedule = FALSE)
bad <- vapply(rates, inherits, TRUE, "try-error")
if (any(bad)) stop(rates[[which(bad)[1]]])
out <- cbind(cases, stats::setNames(as.data.frame(round(do.call(rbind, rates), 2)), c("found", "good")))
print(out, row.names = FALSE)
utils::write.csv(out, "validation/sample_size.csv", row.names = FALSE)
