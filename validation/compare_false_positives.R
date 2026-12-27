# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# False positives of Compare Groups when no group and no moment differs.
# ES: Falsos positivos de Comparar grupos cuando ningún grupo ni momento difiere.
#
# People talk in their own way: the rate of each word varies between them (gamma, coefficient of
# variation 1) and, between two interviews of one person, less (0.5). In half of the cases one
# side talks three times more. The share of words with p <= 0.05 has to be 0.05 or less.
# ES: Cada persona habla a su manera: la tasa de cada palabra varía entre ellas y, menos, entre dos
# entrevistas de una misma persona. En la mitad de los casos un lado habla el triple. La
# proporción de palabras con p <= 0,05 tiene que ser 0,05 o menos.
#
# Run from the root, with the module installed: Rscript validation/compare_false_positives.R [repeats]
# ES: Se ejecuta desde la raíz, con el módulo instalado.
# -----------------------------------------------------------------------------
repeats <- as.integer(c(commandArgs(TRUE), 300)[1])
words <- 120

simulate <- function(within, m, ratio, seed) {
    set.seed(seed)
    level <- if (within) rep(1:2, m) else rep(1:2, each = m)
    people <- if (within) rep(seq_len(m), each = 2) else seq_len(2 * m)
    said <- round(exp(stats::rnorm(2 * m, log(700), 0.5)) * c(1, ratio)[level])
    way <- matrix(stats::rgamma(max(people) * words, 1, 1), ncol = words)[people, ]
    if (within)
        way <- way * matrix(stats::rgamma(2 * m * words, 4, 4), ncol = words)
    base <- exp(stats::rnorm(words, log(0.002), 1))
    counts <- matrix(stats::rpois(2 * m * words, said * way * rep(base, each = 2 * m)), ncol = words)
    colnames(counts) <- paste0("w", seq_len(words))
    counts <- Matrix::Matrix(counts, sparse = TRUE)
    of <- function(adjust) NarrativeLab:::.nl_compare(counts, said, people, level, within, adjust = adjust, shuffles = 499,
                                                      seed = seed)$words
    bh <- of("bh")
    known <- !is.na(bh$lower)
    c(p = mean(bh$p <= 0.05), any_bh = any(bh$adjusted <= 0.05), any_strict = any(of("max")$adjusted <= 0.05),
      G2 = mean(stats::pchisq(bh$g2, 1, lower.tail = FALSE) <= 0.05),
      interval = mean(bh$lower[known] <= 0 & bh$upper[known] >= 0),
      similarity = NarrativeLab:::.nl_similarity(counts, people, level, within, 199, seed)$p <= 0.05)
}

cases <- expand.grid(ratio = c(1, 3), people = c(4, 6, 10, 25), compare = c("groups", "moments"), stringsAsFactors = FALSE)
cores <- if (.Platform$OS.type == "unix") parallel::detectCores() else 1L
found <- parallel::mclapply(seq_len(nrow(cases)), function(i) rowMeans(vapply(seq_len(repeats), function(r)
    simulate(cases$compare[i] == "moments", cases$people[i], cases$ratio[i], 1000 * i + r), numeric(6))), mc.cores = cores)
out <- cbind(cases[c("compare", "people", "ratio")], round(do.call(rbind, found), 3))
print(out, row.names = FALSE)
utils::write.csv(out, "validation/compare_false_positives.csv", row.names = FALSE)
