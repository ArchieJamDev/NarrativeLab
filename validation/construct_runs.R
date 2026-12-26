# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# How often a run of seededlda loses a construct, and how often the run that Guided Constructs keeps does.
# ES: Cuántas veces pierde un constructo una ejecución de seededlda, y cuántas la que conserva Constructos guiados.
#
# The example stories have three constructs put in on purpose. The model is fitted 220 times with other random numbers, in 20 groups
# of 11: the runs one by one, and the one of each group that most resembles the others (.nl_construct_runs()). A construct is lost when its
# score hardly follows its seed words (correlation below 0.20). truth is the lowest correlation between the scores and the construct put in
# each story, as a mean of the runs.
# ES: Los relatos de ejemplo tienen tres constructos puestos a propósito. El modelo se ajusta 220 veces, en 20 grupos de 11: las
# ejecuciones una a una, y la de cada grupo que más se parece a las demás. Un constructo se pierde cuando su puntuación apenas sigue a
# sus palabras semilla. truth: la correlación más baja con el constructo puesto en cada relato, en promedio.
#
# Rscript validation/construct_runs.R (about ten minutes) writes validation/construct_runs.csv.
# -----------------------------------------------------------------------------
ns <- asNamespace("NarrativeLab")
data <- utils::read.csv("data/narrativelab_relatos_es.csv", fileEncoding = "UTF-8-BOM")
docs <- ns$.nl_documents(data$relato)
seeds <- list(A = c("decid*", "elegir", "independencia", "reglas", "decisi\u00f3n"), C = c("aprend*", "logr*", "practi*", "habilidad"),
              V = c("amig*", "vecin*", "hermana", "compa\u00f1\u00eda"))
put <- outer(data$recurso_introducido, c("autonom\u00eda", "competencia", "v\u00ednculo"), "==")

one <- function(cut, residual) {
    pieces <- ns$.nl_pieces(docs$text, cut, 15)
    counts <- ns$.nl_construct_counts(pieces, seeds, ns$.nl_stopwords("es"))
    at <- ns$.nl_seed_words(seeds, colnames(counts))
    judge <- function(run) c(lost = min(ns$.nl_construct_table(run, counts, at, pieces$doc, pieces$doc)$direct[1:3]) < 0.2,
                             truth = min(diag(stats::cor(run$scores[, 1:3], put))))
    kept <- vapply(0:19, function(group) judge(ns$.nl_construct_runs(counts, seeds, residual, 0, 0.01, pieces$doc, nrow(data), 10, 1 + 11 * group)), c(lost = 0, truth = 0))
    size <- quanteda::rowSums(counts)
    single <- vapply(1:220, function(seed) {
        run <- ns$.nl_constructs(counts, seeds, residual, 0, 0.01, seed)
        judge(c(run, list(scores = 100 * ns$.nl_unit_scores(run$share, size, pieces$doc, nrow(data)))))
    }, c(lost = 0, truth = 0))
    data.frame(cut = cut, free_topics = residual, lost_one_run = 100 * mean(single["lost", ]), lost_kept_run = 100 * mean(kept["lost", ]),
               truth_one_run = round(mean(single["truth", ]), 2), truth_kept_run = round(mean(kept["truth", ]), 2),
               truth_worst_one = round(min(single["truth", ]), 2), truth_worst_kept = round(min(kept["truth", ]), 2))
}
found <- do.call(rbind, parallel::mcmapply(one, c(FALSE, TRUE, FALSE, TRUE), c(1, 1, 2, 2), SIMPLIFY = FALSE, mc.cores = 4))
utils::write.csv(found, "validation/construct_runs.csv", row.names = FALSE)
print(found)
