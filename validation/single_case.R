# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# False changes of the regression by phases of Single Case when nothing changes between the phases.
# ES: Cambios falsos de la regresión por fases de Caso único cuando nada cambia entre las fases.
#
# One person, a series with no change at all, in which neighbouring sessions resemble each other with an autocorrelation r. Two ways:
#   ordinary   the regression of scan::plm(), what NarrativeLab shows by default
#   alike      the same with an AR(1) error, the option "Neighbouring sessions resemble each other"
# For each, the share of series with p <= 0.05 in the change of level and in the change of slope. It has to be about 0.05.
# ES: Una persona, una serie sin ningún cambio, en la que las sesiones vecinas se parecen con una autocorrelación r. Se cuenta la proporción de series
# con p <= 0,05 en el cambio de nivel y en el de pendiente, que debería rondar 0,05.
#
# Run from the root, with the module installed: Rscript validation/single_case.R [repeats]
# ES: Se ejecuta desde la raíz, con el módulo instalado.
# -----------------------------------------------------------------------------
repeats <- as.integer(c(commandArgs(TRUE), 1000)[1])
ns <- asNamespace("NarrativeLab")

found <- function(before, during, r, ar, seed) {
    set.seed(seed)
    n <- before + during
    value <- 10 + if (r == 0) stats::rnorm(n) else as.numeric(stats::arima.sim(list(ar = r), n))
    s <- ns$.nl_sessions(rep("a", n), seq_len(n), rep(c("A", "B"), c(before, during)))$sessions
    s$value <- value
    fit <- ns$.nl_case_regression(s, ns$.nl_case_phases(s), ar = ar)
    if (is.null(fit))
        return(c(level = NA, slope = NA))
    stats::setNames(fit$p[match(c("level", "slope"), fit$term)] <= 0.05, c("level", "slope"))
}

cases <- expand.grid(r = c(0, 0.3, 0.5), sessions = c("5+7", "8+12", "15+15", "30+30"), model = c("ordinary", "alike"), stringsAsFactors = FALSE)
cores <- if (.Platform$OS.type == "unix") parallel::detectCores() else 1L
rates <- parallel::mclapply(seq_len(nrow(cases)), function(i) {
    size <- as.integer(strsplit(cases$sessions[i], "+", fixed = TRUE)[[1]])
    x <- vapply(seq_len(repeats), function(j) found(size[1], size[2], cases$r[i], as.integer(cases$model[i] == "alike"), 1000 * i + j), logical(2))
    c(rowMeans(x, na.rm = TRUE), failed = mean(is.na(x[1, ])))
}, mc.cores = cores)
out <- cbind(cases, round(do.call(rbind, rates), 3))
print(out, row.names = FALSE)
utils::write.csv(out, "validation/single_case.csv", row.names = FALSE)
