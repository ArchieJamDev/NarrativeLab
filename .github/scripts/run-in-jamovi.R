# -----------------------------------------------------------------------------
# NarrativeLab
# A jamovi module for the quantitative analysis of texts as a research
# strategy.
#
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
#
# This file is part of NarrativeLab.
#
# NarrativeLab is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 3 of the License,
# or (at your option) any later version.
#
# NarrativeLab is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
# See the GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with NarrativeLab.
# If not, see https://www.gnu.org/licenses/.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# Runs each analysis with the example data and the R that jamovi bundles, as its engine does: the results are written as
# jamovi writes them, each plot is drawn to a file, the state is saved, and all of it is read and made again.
# ES: Ejecuta cada análisis con los datos de ejemplo y el R que trae jamovi, como hace su motor: los resultados se
# escriben como los escribe jamovi, cada gráfico se dibuja en un archivo, el estado se guarda y todo se lee y se hace otra vez.
#
# Usage: <jamovi's Rscript> --vanilla run-in-jamovi.R <module>/R <jamovi home> <analysis>
# One process per analysis: when a native library stops the process, the last line says where.
# ES: Un proceso por análisis: si una librería nativa detiene el proceso, la última línea dice dónde.
# -----------------------------------------------------------------------------

args <- commandArgs(trailingOnly = TRUE)
module <- normalizePath(args[1], winslash = "/")
bundled <- file.path(list.dirs(file.path(normalizePath(args[2], winslash = "/"), "Resources", "modules"), recursive = FALSE), "R")
.libPaths(c(module, bundled[dir.exists(bundled)]), include.site = FALSE)
name <- args[3]
# A plot that cannot be drawn stops this check, and is not replaced by a message.
# ES: Un gráfico que no se puede dibujar detiene esta comprobación, y no se cambia por un mensaje.
Sys.setenv(NARRATIVELAB_CHECK = "1")
started <- proc.time()[["elapsed"]]
step <- function(what) {
    used <- sum(gc()[, 6])
    cat(sprintf("%-14s %-34s %6.1f s  %5.0f MB at most in R\n", name, what, proc.time()[["elapsed"]] - started, used))
    flush(stdout())
}

read <- function(file) {
    data <- utils::read.csv(file.path("data", file), fileEncoding = "UTF-8-BOM", encoding = "UTF-8", stringsAsFactors = FALSE)
    for (column in setdiff(names(data), c("respuesta", "relato", "diario", "id")))
        if (is.character(data[[column]])) data[[column]] <- factor(data[[column]])
    data
}
answers <- list(source = "column", text = "respuesta", docId = "id", language = "es")
cases <- list(
    textdesc = list("narrativelab_respuestas_es.csv", c(answers, group = "modalidad", perDoc = TRUE)),
    wordcontext = list("narrativelab_respuestas_es.csv", c(answers, search = "casa, jefe", showPassages = TRUE)),
    comparegroups = list("narrativelab_respuestas_es.csv", c(answers, group = "modalidad", plotRatio = TRUE, plotEffect = TRUE)),
    lexicalworlds = list("narrativelab_entrevistas_es.csv", utils::modifyList(answers, list(docId = "participante"))),
    topics = list("narrativelab_respuestas_es.csv", c(answers, list(covs = c("hijos", "modalidad"), topics = 5, plotLinks = TRUE, showChoice = TRUE,
                                                                    toTopics = 5, repeats = 3))),
    constructs = list("narrativelab_relatos_es.csv", utils::modifyList(answers, list(text = "relato", covs = c("trayectoria"),
        constructs = list(list(name = "Autonom\u00eda", words = "decid*, elegir, independencia, reglas"),
                          list(name = "Competencia", words = "aprend*, logr*, practi*, habilidad"))))),
    emotions = list("narrativelab_relatos_es.csv", utils::modifyList(answers, list(text = "relato", group = "trayectoria", showPassages = TRUE,
        showPeople = TRUE, dictionary = "Tristeza (-): tristeza, llor*, pena\nMiedo (-): miedo*, angusti*\nAlegr\u00eda (+): alegr*, felic*"))),
    methodguide = list("narrativelab_respuestas_es.csv", list(source = "column", text = "respuesta", docId = "id", language = "es", question = "topics")),
    singlecase = list("narrativelab_sesiones_es.csv", list(source = "column", text = "diario", docId = "caso", moment = "semana", phase = "fase",
        language = "es", categoryName = "Malestar", categoryWords = "agobi*, insomnio, ansiedad, angusti*, cansancio, miedo", direction = "down",
        randomStart = TRUE, showSessions = TRUE, plotTrend = TRUE)))
case <- cases[[name]]
data <- read(case[[1]])
class <- getFromNamespace(paste0(name, "Class"), "NarrativeLab")
options <- do.call(getFromNamespace(paste0(name, "Options"), "NarrativeLab")$new, case[[2]])
folder <- tempfile("jamovi")
dir.create(folder)

for (turn in c("first run", "with the saved state")) {
    analysis <- class$new(options = options, data = data, analysisId = 1, revision = 1)
    analysis$.setStatePathSource(function() file.path(folder, "state"))
    analysis$.setResourcesPathSource(function(name, suffix) list(rootPath = folder, relPath = paste0(name, ".", suffix)))
    analysis$init()
    if (turn != "first run")
        analysis$.load()
    step(paste0(turn, ": init"))
    analysis$run(noThrow = TRUE)
    step(paste0(turn, ": run"))
    if (analysis$errored)
        stop(analysis$.__enclos_env__$private$.error)
    size <- length(jmvcore:::RProtoBuf_serialize(analysis$asProtoBuf(), NULL))
    cat("  results:", size, "bytes\n")
    # jamovi's engine loses a message of more than 1 MB.
    # ES: El motor de jamovi pierde un mensaje de más de 1 MB.
    stopifnot(size < 1e6)
    analysis$.createImages(noThrow = TRUE)
    step(paste0(turn, ": plots"))
    if (analysis$errored)
        stop("a plot could not be drawn")
    analysis$.save()
    stopifnot(file.size(file.path(folder, "state")) > 0)
    step(paste0(turn, ": saved"))
}
if (name != "methodguide")  # the guide draws nothing
    stopifnot(length(list.files(folder, "png$")) > 0)
cat(name, "works, with", length(list.files(folder, "png$")), "plots.\n")
