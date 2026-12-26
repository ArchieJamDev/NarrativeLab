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
# Single Case analysis.
# ES: Análisis de Caso único.
#
# One person, or a few, measured session after session, from a baseline to the phases that come after it (R/single-case.R). What is measured
# comes from the texts (the words of a category, how many words, the variety of the vocabulary) or is a score of the data set.
# ES: Una persona, o unas pocas, medida sesión tras sesión, de una línea base a las fases que la siguen. Lo que se mide sale de los textos
# (las palabras de una categoría, cuántas palabras, la variedad del vocabulario) o es una puntuación de los datos.
#
# Workflow
# 1. Lay out the tables from the options and, with the box, from the headers of the sessions
# 2. Put the sessions of each person in order and measure each one
# 3. Describe the phases, and compare each one with its baseline: size of the change, regression and, when the start was drawn, the draw
# 4. Find the words that change most, when there are texts
# 5. Say what the design allows to conclude, and write the report text and the reproducibility record
#
# ES: Flujo: disponer las tablas; ordenar las sesiones de cada persona y medir cada una; describir las fases y comparar cada una con su línea
# base; hallar las palabras que más cambian; y decir qué permite concluir el diseño y escribir el informe.
# -----------------------------------------------------------------------------
singlecaseClass <- if (requireNamespace("jmvcore", quietly = TRUE)) R6::R6Class(
    "singlecaseClass",
    inherit = singlecaseBase,
    public = list(
        # Before a column is chosen no variable is required, and jmvcore fails to read a
        # data set without columns (found in ItemSemanticLab): an empty one is returned.
        # ES: Antes de elegir una columna no se requiere ninguna variable, y jmvcore falla
        # al leer un conjunto de datos sin columnas (visto en ItemSemanticLab): se
        # devuelve uno vacío.
        readDataset = function(headerOnly = FALSE) {
            if (length(self$options$varsRequired) == 0)
                return(data.frame())
            super$readDataset(headerOnly)
        },
        # jamovi's syntax mode writes the value of every option: the interviews are left out,
        # so that copying the syntax never copies them.
        # ES: El modo sintaxis de jamovi escribe el valor de cada opción: se quitan las
        # entrevistas, para que copiar la sintaxis nunca las copie.
        asSource = function() {
            source <- super$asSource()
            option <- self$options$option("transcripts")
            if (!nzchar(option$value))
                return(source)
            sub(option$valueAsSource, "\"...\"", source, fixed = TRUE)
        }
    ),
    private = list(

        .init = function() {
            o <- self$options
            lang <- .nl_lang(o)
            res <- self$results
            .nl_show_guides(res, lang, "singlecase", list(
                guidePhases = c("guide_phases_title", "guide_baseline", "guide_trend", "guide_how_many", "guide_mistake", "guide_matter", "guide_report"),
                guideEffects = if (isTRUE(o$showEffects)) c("guide_effects_title", "guide_nap", "guide_tau", "guide_percent", "guide_smd", "guide_none"),
                guideRegression = if (isTRUE(o$showRegression)) c("guide_regression_title", "guide_terms", "guide_alike", "guide_p"),
                guideRandom = if (isTRUE(o$randomStart)) c("guide_random_title", "guide_draw", "guide_least", "guide_smallest")))
            text <- o$measure != "score"
            missing <- if (!text && is.null(o$score)) .nl_text(lang, "singlecase", "choose_score")
                else if (text && !.nl_has_texts(o)) .nl_text(lang, "singlecase", if (o$source == "box") "choose_box" else "choose")
                else if (o$measure == "category" && length(.nl_entries(o$categoryWords)) == 0) .nl_text(lang, "singlecase", "choose_words")
                else if (!private$.boxed() && is.null(o$phase)) .nl_text(lang, "singlecase", "choose_phase")
            .nl_set_text(res$start, missing)
            private$.ready <- is.null(missing)
            if (!private$.ready) {
                for (item in res$items)
                    if (!item$name %in% c("start", "intro"))
                        item$setVisible(FALSE)
                return()
            }
            private$.layOut(lang)
        },

        .run = function() {
            if (!private$.ready)
                return()
            o <- self$options
            lang <- .nl_lang(o)
            say <- .nl_say(lang)
            made <- private$.measure(lang)
            s <- made$sessions
            phases <- .nl_case_phases(s)
            if (all(is.na(phases$with)))
                jmvcore::reject(.nl_text(lang, "singlecase", "one_phase"))
            if (all(is.na(s$value)))
                jmvcore::reject(.nl_text(lang, "singlecase", if (o$measure == "mattr") "none_window" else "none_value"))
            phases$compared <- ifelse(is.na(phases$with), "", sprintf(.nl_text(lang, "singlecase", "against"), phases$name, phases$name[phases$with]))
            effects <- .nl_case_effects(s, phases, o$direction, o$ciWidth)
            effects$compared <- phases$compared[effects$j]
            case <- list(sessions = s, phases = phases, effects = effects, alike = .nl_case_alike(s), design = .nl_case_design(phases), direction = o$direction,
                         width = o$ciWidth, words = made$words, name = private$.named(say), digits = if (o$measure == "mattr") 2L else 1L, corpus = made$corpus,
                         box = private$.boxed(), measure = o$measure)
            private$.checkpoint()
            private$.fillPhases(lang, case)
            private$.fillEffects(lang, case)
            case$regression <- private$.fillRegression(lang, case)
            private$.checkpoint()
            case$random <- private$.fillRandom(lang, case)
            case$changed <- private$.fillWords(lang, case)
            private$.fillReading(lang, say, case)
            .nl_insert_notices(self$results, o, c(made$notices, private$.warnings(lang, case)))
            private$.fillReport(lang, say, case)
        },

        .ready = FALSE,
        .boxed = function() self$options$source == "box" && self$options$measure != "score",
        # The sessions of the box, read once per run: a session is a code, a moment and a phase.
        # ES: Las sesiones de la caja, leídas una vez: una sesión es un código, un momento y una fase.
        .box = NULL,
        .readBox = function(lang) {
            if (!private$.boxed())
                return(NULL)
            if (is.null(private$.box))
                private$.box <- .nl_read_box(self$options, lang, by_phase = TRUE)
            private$.box
        },

        # How what is measured is called inside a sentence.
        # ES: Cómo se llama dentro de una frase lo que se mide.
        .named = function(say) {
            o <- self$options
            switch(o$measure, words = say("case_named_words"), mattr = say("case_named_mattr"), score = say("quoted", o$score),
                   say("quoted", if (nzchar(trimws(o$categoryName))) trimws(o$categoryName) else .nl_enumerate(.nl_entries(o$categoryWords), .nl_lang(o), 2L)))
        },

        # ---------------------------------------------------------------------
        # The rows that the options, the header of the data and the box already tell. A phase that comes back adds rows in the run.
        # ES: Las filas que ya se saben por las opciones, la cabecera de los datos y la caja. Una fase que vuelve añade filas al ejecutar.
        # ---------------------------------------------------------------------
        .layOut = function(lang) {
            o <- self$options
            res <- self$results
            if (private$.boxed()) {
                x <- private$.readBox(lang)$interviews
                made <- .nl_sessions(x$code, x$moment, x$phase)$sessions
                blocks <- if (is.null(made)) data.frame(person = "", run = 1) else unique(made[c("person", "run")])
                people <- length(unique(blocks$person))
                rows <- nrow(blocks)
            } else {
                people <- if (is.null(o$docId)) 1 else max(1, nlevels(self$data[[o$docId]]))
                rows <- people * max(2, nlevels(as.factor(self$data[[o$phase]])))
            }
            pairs <- max(1, rows - people)
            .nl_lay_rows(res$phaseTable, rows)
            # With a column the number of sessions is only known once the data are read.
            # ES: Con una columna, cuántas sesiones hay solo se sabe al leer los datos.
            if (private$.boxed()) .nl_lay_rows(res$sessions, NROW(made))
            .nl_lay_rows(res$changeTable, pairs)
            .nl_lay_rows(res$overlapTable, pairs)
            .nl_lay_rows(res$regression, 3 * pairs)
            .nl_lay_rows(res$random, 1)
            .nl_lay_rows(res$words, o$topWords)
            interval <- sprintf(.nl_text(lang, "compare", "interval"), format(o$ciWidth))
            titled <- function(table, first, title) for (side in c("_lower", "_upper"))
                table$getColumn(paste0(first, side))$setSuperTitle(sprintf(.nl_text(lang, "singlecase", "interval_of"), interval, title))
            titled(res$changeTable, "percent", "%")
            titled(res$changeTable, "smd", "SMD")
            titled(res$overlapTable, "nap", "NAP")
            titled(res$overlapTable, "tau", "Tau-BC")
            for (side in c("lower", "upper"))
                res$regression$getColumn(side)$setSuperTitle(interval)
            if (o$measure == "score")
                for (name in c("words", "wordsPlot", "wordsPlotReading"))
                    res[[name]]$setVisible(FALSE)
            if (o$measure == "score")
                res$sessions$getColumn("words")$setVisible(FALSE)
        },

        # ---------------------------------------------------------------------
        # The sessions in order, with their value. Output: list(sessions: .nl_sessions() with value; words: of each session, NULL without texts;
        #   corpus: NULL without texts; toks: the words of each session that are not stop words; notices).
        # ES: Las sesiones en orden, con su valor.
        # ---------------------------------------------------------------------
        .measure = function(lang) {
            o <- self$options
            txt <- function(key, ...) .nl_filled(.nl_text(lang, "singlecase", key), ...)
            box <- private$.readBox(lang)
            one <- txt("one_case")
            if (is.null(box)) {
                person <- if (is.null(o$docId)) rep(one, nrow(self$data)) else as.character(self$data[[o$docId]])
                moment <- if (is.null(o$moment)) NULL else as.character(self$data[[o$moment]])
                phase <- as.character(self$data[[o$phase]])
            } else {
                person <- box$interviews$code
                moment <- box$interviews$moment
                phase <- box$interviews$phase
            }
            read <- .nl_sessions(person, moment, phase)
            if (is.null(read$sessions))
                jmvcore::reject(txt(if (is.null(box)) "no_phases" else "no_phases_box"))
            sessions <- read$sessions
            notices <- c(if (read$no_phase > 0) txt("no_phase", read$no_phase),
                         if (length(read$within) > 0) txt("numbered_again", .nl_enumerate(read$within, lang)))
            if (o$measure == "score") {
                value <- jmvcore::toNumeric(self$data[[o$score]])
                known <- !is.na(value) & !is.na(read$row)
                sessions$value <- vapply(seq_len(nrow(sessions)), function(i) { x <- value[known & read$row == i]; if (length(x) > 0) mean(x) else NA_real_ }, 0)
                return(list(sessions = sessions, notices = notices))
            }
            # The documents are the sessions: they go through the same door as in the other analyses.
            # ES: Los documentos son las sesiones: entran por la misma puerta que en los demás análisis.
            place <- as.character(read$row)
            corpus_options <- .nl_case_corpus(o)
            if (is.null(box)) {
                data <- data.frame(text = self$data[[o$text]], person = person, session = place, stringsAsFactors = FALSE)[!is.na(read$row), ]
                names(data)[1] <- o$text
                corpus_options$docId <- setdiff(c("person", "person "), o$text)[1]
                corpus_options$moment <- setdiff(c("session", "session "), o$text)[1]
                names(data)[2:3] <- c(corpus_options$docId, corpus_options$moment)
            } else {
                data <- self$data
                box$interviews <- box$interviews[!is.na(read$row), ]
                box$interviews$moment <- place[!is.na(read$row)]
            }
            corpus <- .nl_prepare_corpus(corpus_options, data, lang, box, paired = TRUE)
            corpus$docs$unit <- "session"
            at <- as.integer(corpus$docs$moment)
            order <- order(at)
            sessions$value <- NA_real_
            words <- rep(0L, nrow(sessions))
            words[at] <- corpus$words
            sessions$value[at] <- switch(o$measure,
                words = corpus$words,
                mattr = vapply(unclass(corpus$toks), .nl_mattr, 0, window = o$window, USE.NAMES = FALSE),
                private$.category(lang, corpus))
            list(sessions = sessions, words = words, notices = c(notices, corpus$notices), corpus = c(corpus, list(at = at)))
        },
        # The percentage of the words of each document that are of the category.
        # ES: El porcentaje de las palabras de cada documento que son de la categoría.
        .category = function(lang, corpus) {
            o <- self$options
            entries <- data.frame(class = 1L, entry = .nl_entries(o$categoryWords), stringsAsFactors = FALSE)
            hits <- .nl_find_entries(corpus$padded, entries, .nl_negators[[o$language]], .nl_not_negated[[o$language]], if (isTRUE(o$skipDenied)) 3 else 0)
            if (nrow(hits) == 0)
                jmvcore::reject(.nl_text(lang, "singlecase", "none_words"))
            private$.found <- list(used = .nl_dictionary_table(hits, !hits$negated, entries, 1, corpus$words, corpus$people), entries = entries, negated = sum(hits$negated))
            .nl_dictionary_scores(hits, corpus$words, 0)$percent[, 1]
        },
        .found = NULL,

        .fillPhases = function(lang, case) {
            o <- self$options
            res <- self$results
            txt <- function(key, ...) .nl_filled(.nl_text(lang, "singlecase", key), ...)
            shown <- case$phases
            shown$count <- shown$n
            .nl_fill_rows(res$phaseTable, shown)
            res$phaseTable$setNote("measure", txt(paste0("note_", o$measure), if (o$measure == "mattr") o$window else if (o$measure == "score") o$score))
            res$phaseTable$setNote("columns", txt("phases_note"))
            if (isTRUE(o$showSessions)) {
                values <- case$sessions
                values$number <- stats::ave(seq_len(nrow(values)), values$person, FUN = seq_along)
                # Labels that are only numbers say nothing more than the number.
                # ES: Los nombres que son solo números no dicen más que el número.
                if (!anyNA(suppressWarnings(as.numeric(values$label))))
                    res$sessions$getColumn("label")$setVisible(FALSE)
                if (!is.null(case$words)) values$words <- case$words
                .nl_fill_rows(res$sessions, values)
            }
            label <- txt(paste0("axis_", o$measure), if (o$measure == "category") gsub("^[\u00ab']|[\u00bb']$", "", case$name) else if (o$measure == "score") o$score)
            state <- .nl_case_state(case$sessions, case$phases, list(x = txt("session_axis"), y = label, mean = txt("mean_line"), trend = txt("trend_line")), isTRUE(o$plotTrend))
            people <- length(state$people)
            if (isTRUE(o$plotEvolution)) {
                res$evolutionPlot$setSize(640, 110 + people * if (people == 1) 330 else 185)
                res$evolutionPlot$setState(state)
            }
            if (isTRUE(o$plotPhases)) {
                res$phasesPlot$setSize(640, 100 + 44 * nrow(state$phases) + 26 * people)
                res$phasesPlot$setState(state)
            }
        },

        .fillEffects = function(lang, case) {
            o <- self$options
            if (!isTRUE(o$showEffects))
                return()
            res <- self$results
            txt <- function(key, ...) .nl_filled(.nl_text(lang, "singlecase", key), ...)
            for (table in list(res$changeTable, res$overlapTable))
                .nl_fill_rows(table, case$effects)
            res$changeTable$setNote("percent", txt("percent_note"))
            res$changeTable$setNote("smd", txt("smd_note"))
            res$overlapTable$setNote("nap", txt(paste0("nap_note_", if (o$direction == "down") "down" else "up")))
            res$overlapTable$setNote("tau", txt("tau_note"))
            if (anyNA(case$effects$nap_lower[!is.na(case$effects$nap)]))
                res$overlapTable$setNote("limit", txt("limit_note"))
            if (any(pmin(case$effects$na, case$effects$nb) < 3))
                for (table in list(res$changeTable, res$overlapTable))
                    table$setNote("few", txt("few_note"))
        },

        .fillRegression = function(lang, case) {
            o <- self$options
            res <- self$results$regression
            if (!isTRUE(o$showRegression))
                return(NULL)
            txt <- function(key, ...) .nl_filled(.nl_text(lang, "singlecase", key), ...)
            rows <- .nl_case_regression(case$sessions, case$phases, if (isTRUE(o$autocorrelation)) 1 else 0, o$ciWidth)
            if (is.null(rows)) {
                for (name in c("regression", "regressionReading", "guideRegression"))
                    self$results[[name]]$setVisible(FALSE)
                return(NULL)
            }
            shown <- rows
            shown$term <- vapply(paste0("term_", rows$term), txt, "")
            shown$compared <- sprintf(txt("against"), rows$phase, rows$base)
            .nl_fill_rows(res, shown)
            res$setNote("terms", txt("terms_note"))
            res$setNote("alike", txt(if (isTRUE(o$autocorrelation)) "alike_note" else "independent_note"))
            rows
        },

        .fillRandom = function(lang, case) {
            o <- self$options
            res <- self$results
            if (!isTRUE(o$randomStart))
                return(NULL)
            txt <- function(key, ...) .nl_filled(.nl_text(lang, "singlecase", key), ...)
            made <- res$random$state
            if (is.null(made)) {
                made <- .nl_case_random(case$sessions, case$phases, o$direction, o$minPhase, o$shuffles, o$seed)
                res$random$setState(made)
            }
            if (is.character(made)) {
                for (name in c("random", "randomPlot", "randomPlotReading", "guideRandom"))
                    res[[name]]$setVisible(FALSE)
                private$.why <- txt(paste0("random_", made), as.integer(o$minPhase))
                return(NULL)
            }
            .nl_fill_rows(res$random, data.frame(statistic = txt(paste0("statistic_", o$direction)), made[c("observed", "arrangements", "smallest", "p")], stringsAsFactors = FALSE))
            res$random$setNote("draw", txt(if (made$exact) "draw_exact" else "draw_some", o$minPhase, made$draws))
            res$random$setNote("smallest", txt("smallest_note"))
            if (isTRUE(o$plotRandom))
                res$randomPlot$setState(c(made[c("values", "times", "observed")], list(labels = list(x = txt(paste0("statistic_", o$direction)), y = txt("draws_axis"), seen = txt("seen_line")))))
            made
        },
        .why = NULL,

        .fillWords = function(lang, case) {
            o <- self$options
            res <- self$results
            if (is.null(case$corpus) || !(isTRUE(o$showWords) || isTRUE(o$plotWords)))
                return(NULL)
            at <- case$corpus$at
            rows <- .nl_case_words(.nl_drop_stop(case$corpus$toks, case$corpus$stop_words), case$corpus$words, case$sessions[at, ], case$phases, o$topWords)
            if (is.null(rows) || nrow(rows) == 0) {
                for (name in c("words", "wordsPlot", "wordsPlotReading"))
                    res[[name]]$setVisible(FALSE)
                return(NULL)
            }
            shown <- rows
            shown$same <- paste(rows$same, rows$people, sep = "/")
            .nl_fill_rows(res$words, shown)
            res$words$setNote("chosen", .nl_text(lang, "singlecase", "words_note"))
            if (isTRUE(o$plotWords)) {
                res$wordsPlot$setSize(640, 130 + 30 * nrow(rows))
                res$wordsPlot$setState(list(rows = rows[c("term", "before", "after")], labels = list(
                    x = .nl_text(lang, "singlecase", "per_1000"), before = .nl_text(lang, "singlecase", "baseline"), after = .nl_text(lang, "singlecase", "after"))))
            }
            rows
        },

        # What these sessions do not allow, or what makes the change doubtful.
        # ES: Lo que estas sesiones no permiten, o lo que hace dudar del cambio.
        .warnings = function(lang, case) {
            o <- self$options
            txt <- function(key, ...) .nl_filled(.nl_text(lang, "singlecase", key), ...)
            s <- case$sessions
            e <- case$effects
            lost <- s[is.na(s$value), ]
            alone <- setdiff(s$person, e$person)
            fewest <- min(case$phases$n[c(e$i, e$j)])
            c(private$.why,
              if (nrow(lost) > 0) txt(paste0("lost_", if (o$measure %in% c("score", "mattr")) o$measure else "text"), .nl_enumerate(paste(lost$person, lost$label, sep = " | "), lang)),
              if (length(alone) > 0) txt("alone", .nl_enumerate(alone, lang)),
              if (fewest < 3) txt("very_few", as.integer(fewest)) else if (fewest < 5) txt("few", as.integer(fewest)),
              if (isTRUE(o$autocorrelation) && isTRUE(o$showRegression) && !is.null(case$regression)) txt("alike_warning"),
              if (length(unique(s$person)) > 8) txt("many_people", length(unique(s$person))),
              if (o$measure == "category") {
                  middle <- stats::median(case$words[case$words > 0])
                  if (middle < 100) txt("short", middle, 100 / middle)
              })
        },

        .fillReading = function(lang, say, case) {
            o <- self$options
            res <- self$results
            if (!isTRUE(o$showInterpretation))
                return()
            if (isTRUE(o$plotEvolution)) .nl_set_text(res$evolutionPlotReading, .nl_read_evolution(say, case))
            if (isTRUE(o$plotPhases)) .nl_set_text(res$phasesPlotReading, .nl_read_phases_plot(say, case))
            if (isTRUE(o$showEffects)) .nl_set_text(res$effectsReading, .nl_read_case_change(say, lang, case))
            if (!is.null(case$regression)) .nl_set_text(res$regressionReading, .nl_read_regression(say, case))
            if (!is.null(case$random) && isTRUE(o$plotRandom)) .nl_set_text(res$randomPlotReading, .nl_read_random(say, case))
            if (!is.null(case$changed) && isTRUE(o$plotWords)) .nl_set_text(res$wordsPlotReading, .nl_read_case_words(say, lang, case))
        },

        .fillReport = function(lang, say, case) {
            o <- self$options
            txt <- function(key, ...) .nl_filled(.nl_text(lang, "singlecase", key), ...)
            show <- .nl_case_number(case)
            e <- case$effects
            .nl_write(self$results$keySummary, .nl_guide_md(items = c(
                txt("key_size", nrow(case$sessions), length(unique(case$sessions$person))),
                if (o$measure == "category") txt("key_category", case$name, private$.found$used$rows$times, private$.found$used$rows$found, private$.found$used$rows$wrote, private$.found$negated),
                vapply(seq_len(min(8, nrow(e))), function(i) {
                    said <- list(e$person[i], e$compared[i], show(case$phases$mean[e$i[i]]), show(case$phases$mean[e$j[i]]))
                    do.call(txt, c(if (is.na(e$nap[i])) "key_change_only" else "key_change", said, if (!is.na(e$nap[i])) sprintf("%.2f", e$nap[i])))
                }, ""),
                if (!is.null(case$random)) txt("key_random", .nl_p(case$random$p, say)),
                txt(paste0("key_design_", case$design$kind)))))
            .nl_close(self$results, say, .nl_conclude_case(say, case), .nl_report_case(say, case),
                      .nl_method_case(say, lang, o, case, private$.found))
            .nl_show_choices(self$results, lang, .nl_singlecase_choices(o, case$corpus, lang))
            .nl_write(self$results$reproducibility, .nl_versions(list(source = if (private$.boxed()) "box" else "column"), lang))
            self$results$reproducibilityCode$setContent(.nl_case_code(o, case))
        },

        .plotEvolution = function(image, ggtheme, theme, ...) {
            if (is.null(image$state)) return(FALSE)
            .nl_safe_plot(self, .nl_plot_evolution(image$state, ggtheme, theme))
        },
        .plotPhases = function(image, ggtheme, theme, ...) {
            if (is.null(image$state)) return(FALSE)
            .nl_safe_plot(self, .nl_plot_phases(image$state, ggtheme, theme))
        },
        .plotRandom = function(image, ggtheme, theme, ...) {
            if (is.null(image$state)) return(FALSE)
            .nl_safe_plot(self, .nl_plot_random(image$state, ggtheme, theme))
        },
        .plotWords = function(image, ggtheme, theme, ...) {
            if (is.null(image$state)) return(FALSE)
            .nl_safe_plot(self, .nl_plot_word_change(image$state, ggtheme, theme))
        }
    )
)
