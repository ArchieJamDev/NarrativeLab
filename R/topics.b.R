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
# Topics and Variables analysis.
# ES: Análisis de Temas y variables.
#
# What many texts speak of, with a topic model (R/topics.R), and which topics go with the variables of the people or
# with time (R/effects.R).
# ES: De qué hablan muchos textos, con un modelo de temas, y qué temas van con las variables de las personas o con el
# tiempo.
#
# Workflow
# 1. Lay out the tables from the options and the levels
# 2. Read and prepare the corpus; cut the texts if asked, and count their words
# 3. Form the topics, and form them again without some people
# 4. Describe the topics: sizes, words, plots and typical texts
# 5. Say how much each text speaks of each topic, and test the variables and the moments by people
# 6. Save the columns, and write the report text and the reproducibility record
#
# ES: Flujo: disponer las tablas; preparar el corpus y contar sus palabras; formar los temas, y otra vez sin algunas
# personas; describirlos; decir cuánto habla cada texto de cada tema y probar las variables y los momentos por personas; y
# guardar las columnas y escribir el informe.
# -----------------------------------------------------------------------------
topicsClass <- if (requireNamespace("jmvcore", quietly = TRUE)) R6::R6Class(
    "topicsClass",
    inherit = topicsBase,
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
            .nl_show_guides(res, lang, "topics", list(
                guideTopics = c("guide_topics_title", "guide_topic", "guide_part", "guide_own", "guide_example", "guide_steady", "guide_quality",
                                if (isTRUE(o$showChoice)) c("guide_choice", "guide_choice_plot"), if (isTRUE(o$plotLinks)) "guide_links",
                                if (isTRUE(o$showTexts)) "guide_texts", "guide_mistake", "guide_matter", "guide_topics_report"),
                guidePeople = c("guide_people_title", "guide_row", if (isTRUE(o$showEffects)) c("guide_points", "guide_test", "guide_several",
                                if (isTRUE(o$interaction)) "guide_cross", if (o$unit == "interview") "guide_moments",
                                if (isTRUE(o$plotEffects)) "guide_effects_plot", "guide_conclude"), "guide_save", "guide_people_report")))
            ready <- .nl_has_texts(o)
            .nl_set_text(res$start, if (!ready) .nl_text(lang, "corpus", if (o$source == "box") "choose_box" else "choose"))
            if (!ready) {
                for (item in res$items)
                    if (!item$name %in% c("start", "intro", "mainOV", "sharesOV"))
                        item$setVisible(FALSE)
                return()
            }
            private$.layOut(lang)
        },

        .run = function() {
            o <- self$options
            if (!.nl_has_texts(o))
                return()
            lang <- .nl_lang(o)
            corpus <- .nl_prepare_corpus(o, self$data, lang, private$.readBox(lang), paired = TRUE)
            corpus$names <- .nl_doc_names(corpus$input, self$data, lang)
            found <- private$.form(lang, corpus)
            choice <- private$.fillChoice(lang, found)
            private$.fillTopics(lang, corpus, found)
            private$.checkpoint()
            bars <- private$.fillPeople(lang, corpus, found)
            effects <- .nl_fill_effects(self, lang, corpus, found$scores, private$.variables(), .nl_interview_moments(o, private$.readBox(lang), self$data),
                                        seq_len(found$k), sprintf(.nl_text(lang, "topics", "topic_words"), seq_len(found$k), found$first),
                                        shaky = if (!is.null(found$steady)) sprintf(.nl_text(lang, "topics", "topic"), which(found$steady < 5)) else character())
            private$.saveColumns(lang, corpus, found)
            private$.fillReading(lang, corpus, found, choice, bars, effects)
            .nl_insert_notices(self$results, o, c(corpus$notices, private$.warnings(lang, corpus, found), effects$notices, private$.unsaved(lang, corpus)))
            private$.fillReport(lang, corpus, found, effects)
        },

        # The interviews of the box, read once per run; NULL when the texts are a column.
        # ES: Las entrevistas de la caja, leídas una vez por ejecución; NULL con una columna.
        .box = NULL,
        .readBox = function(lang) {
            if (self$options$source != "box")
                return(NULL)
            if (is.null(private$.box))
                private$.box <- .nl_read_box(self$options, lang)
            private$.box
        },

        # ---------------------------------------------------------------------
        # The rows and the columns that the options and the header of the data already tell.
        # ES: Las filas y columnas que ya se saben por las opciones y la cabecera de los datos.
        # ---------------------------------------------------------------------
        .numbers = function() seq(min(self$options$fromTopics, self$options$toTopics), max(self$options$fromTopics, self$options$toTopics)),
        .variables = function() unique(c(self$options$group, self$options$covs)),
        .layOut = function(lang) {
            txt <- function(key) .nl_text(lang, "topics", key)
            o <- self$options
            res <- self$results
            k <- o$topics
            .nl_lay_rows(res$choice, length(private$.numbers()))
            .nl_lay_rows(res$topicTable, k)
            .nl_lay_rows(res$words, k * o$topWords)
            .nl_lay_rows(res$texts, k * o$topTexts)
            .nl_lay_rows(res$people, o$topPeople)
            for (table in list(res$choice, res$topicTable))
                table$getColumn("steady")$setVisible(o$repeats > 0)
            for (topic in seq_len(k))
                res$people$addColumn(paste0("class_", topic), title = sprintf(txt("topic"), topic), superTitle = txt("percent_of_text"),
                                     type = "number", format = "zto")
            res$people$addColumn("main", title = txt("main_topic"), type = "integer")
            for (side in c("lower", "upper"))
                res$effects$getColumn(side)$setSuperTitle(sprintf(.nl_text(lang, "compare", "interval"), format(o$ciWidth)))
            rows <- .nl_effect_size(self$data, private$.variables(), o$interaction, length(.nl_interview_moments(self$options, private$.readBox(lang), self$data)))
            if (rows == 0)
                for (name in c("effects", "effectsPlot", "effectsPlotReading"))
                    res[[name]]$setVisible(FALSE)
            .nl_lay_rows(res$effects, k * rows)
            res$wordsPlot$setSize(640, .nl_page_height(private$.wordsHeight(k)))
        },
        .wordsHeight = function(k) 60 + ceiling(k / 2) * (54 + 21 * self$options$topWords),

        # ---------------------------------------------------------------------
        # The topics. They are kept as numbers, without any word: showing one more result does not form them again.
        # ES: Los temas. Se guardan como números, sin ninguna palabra: mostrar un resultado más no los vuelve a formar.
        # ---------------------------------------------------------------------
        .form = function(lang, corpus) {
            o <- self$options
            checkpoint <- function() private$.checkpoint()
            pieces <- .nl_pieces(corpus$docs$text, isTRUE(o$cut), o$segmentSize, checkpoint)
            counts <- .nl_segment_counts(pieces, corpus$stop_words, o$removeNumbers, o$minSegments)
            found <- list(pieces = pieces, counts = counts, people = corpus$people[pieces$doc], size = unname(quanteda::rowSums(counts)), k = o$topics)
            made <- self$results$topicTable$state
            if (is.null(made)) {
                topics <- .nl_topics(counts, o$topics, o$seed, checkpoint)
                if (is.null(topics))
                    jmvcore::reject(sprintf(.nl_text(lang, "topics", "none"), o$topics, sum(found$size > 0), ncol(counts)))
                made <- list(share = topics$share, word = unname(topics$word), settled = topics$settled, steps = topics$steps,
                             table = .nl_topic_table(topics, found$size, found$people))
                made$steady <- .nl_topic_steady(topics, counts, found$people, o$repeats, o$seed, checkpoint)
                self$results$topicTable$setState(made)
            }
            found <- c(found, made)
            colnames(found$word) <- quanteda::featnames(counts)
            found$words <- .nl_topic_words(found, counts, found$people, o$topWords, o$wordOrder)
            found$first <- vapply(seq_len(found$k), function(topic) paste(utils::head(found$words$term[found$words$class == topic], 3), collapse = ", "), "")
            found$scores <- 100 * .nl_unit_scores(found$share, found$size, pieces$doc, length(corpus$words))
            found
        },

        .fillChoice = function(lang, found) {
            o <- self$options
            table <- self$results$choice
            if (!isTRUE(o$showChoice))
                return(NULL)
            choice <- table$state
            if (is.null(choice)) {
                choice <- .nl_topic_choice(found$counts, found$people, private$.numbers(), o$repeats, o$seed, function() private$.checkpoint())
                table$setState(choice)
            }
            if (NROW(choice) == 0) {
                for (name in c("choice", "choicePlot", "choicePlotReading"))
                    self$results[[name]]$setVisible(FALSE)
                return(NULL)
            }
            txt <- function(key) .nl_text(lang, "topics", key)
            .nl_fill_rows(table, choice)
            private$.qualityNotes(lang, table, !anyNA(choice$steady))
            self$results$choicePlot$setState(list(choice = choice, labels = list(
                coherence = txt("axis_coherence"), exclusivity = txt("axis_exclusivity"), steady = txt("axis_steady"))))
            choice
        },
        .qualityNotes = function(lang, table, steady) {
            o <- self$options
            if (steady) table$setNote("steady", sprintf(.nl_text(lang, "topics", "steady_note"), o$repeats))
            else if (o$repeats > 0) {
                table$getColumn("steady")$setVisible(FALSE)
                table$setNote("steady", .nl_text(lang, "topics", "no_steady"))
            }
            table$setNote("quality", .nl_text(lang, "topics", "quality_note"))
        },

        .fillTopics = function(lang, corpus, found) {
            txt <- function(key) .nl_text(lang, "topics", key)
            o <- self$options
            res <- self$results
            values <- found$table
            values$steady <- if (is.null(found$steady)) NA_real_ else found$steady
            .nl_fill_rows(res$topicTable, values)
            res$topicTable$setNote("people", sprintf(txt("people_note"), 100 / found$k))
            res$topicTable$setNote("pooled", .nl_text(lang, "corpus", "pooled_note"))
            private$.qualityNotes(lang, res$topicTable, !is.null(found$steady))
            silent <- sum(found$size == 0)
            if (silent > 0)
                res$topicTable$setNote("left", sprintf(txt("left_out"), silent, length(found$size)))
            .nl_fill_rows(res$words, found$words)
            res$words$setNote("order", txt(paste0("order_", o$wordOrder)))
            names <- sprintf(txt("topic"), seq_len(found$k))
            if (isTRUE(o$plotWords)) {
                res$wordsPlot$setState(list(words = found$words[c("class", "term", "percent")], names = names, label = txt("percent_of_topic")))
            }
            if (isTRUE(o$plotLinks)) {
                known <- !is.na(found$share[, 1])
                res$linksPlot$setSize(640, 130 + 44 * found$k)
                res$linksPlot$setState(list(links = stats::cor(found$share[known, ]), label = txt("correlation"),
                                            names = sprintf(txt("topic_words"), seq_len(found$k), found$first)))
            }
            if (isTRUE(o$showTexts)) {
                typical <- .nl_topic_texts(found$share, found$people, o$topTexts)
                said <- .nl_said(found$pieces$text[typical$piece])
                .nl_fill_rows(res$texts, data.frame(
                    class = typical$class, person = corpus$names[found$pieces$doc[typical$piece]], percent = typical$percent,
                    fragment = .nl_short(said, 400), stringsAsFactors = FALSE))
                res$texts$setNote("said", txt("texts_note"))
            }
        },

        # ---------------------------------------------------------------------
        # How much each text speaks of each topic. Output: what the bars show.
        # ES: Cuánto habla cada texto de cada tema. Salida: lo que muestran las barras.
        # ---------------------------------------------------------------------
        .fillPeople = function(lang, corpus, found) {
            txt <- function(key) .nl_text(lang, "topics", key)
            o <- self$options
            res <- self$results
            n <- length(corpus$words)
            values <- data.frame(person = corpus$names, found$scores, .nl_main_class(found$scores), stringsAsFactors = FALSE)
            names(values)[-1] <- c(paste0("class_", seq_len(found$k)), "main")
            .nl_fill_rows(res$people, utils::head(values, o$topPeople))
            if (n > o$topPeople)
                res$people$setNote("some", sprintf(.nl_text(lang, "worlds", "some_people"), o$topPeople, n))
            state <- .nl_shares_state(found$scores, corpus$names, .nl_bar_level(o, self$data, corpus), found$table$percent, sprintf(txt("topic"), seq_len(found$k)),
                                      list(each = txt("percent_of_text"), mean = txt("mean_percent"), all = .nl_text(lang, "worlds", "all_texts")))
            if (isTRUE(o$plotPeople)) {
                res$peoplePlot$setSize(640, .nl_shares_height(state))
                res$peoplePlot$setState(state)
            }
            state
        },

        # What these texts do not allow, or what makes the topics suspicious.
        # ES: Lo que estos textos no permiten, o lo que hace dudar de los temas.
        .warnings = function(lang, corpus, found) {
            txt <- function(key, ...) sprintf(.nl_text(lang, "topics", key), ...)
            spoken <- sum(found$size > 0)
            c(if (spoken < 10 * found$k) txt("few_texts", spoken, found$k),
              if (sum(found$size) < 500 * found$k) txt("few_words", as.integer(sum(found$size)), found$k),
              if (!isTRUE(self$options$cut) && stats::median(corpus$words) > 300) txt("long_texts", stats::median(corpus$words)),
              if (!found$settled) txt("not_settled", as.integer(found$steps)),
              if (any(found$table$share >= 50) && length(unique(corpus$people)) > 1) .nl_dominated(lang, sprintf(.nl_text(lang, "topics", "topic"), which(found$table$share >= 50))))
        },

        .unsaved = function(lang, corpus) if (length(.nl_save_wanted(self, c("mainOV", "sharesOV"))) > 0 && is.null(corpus$input$rows))
            .nl_text(lang, "corpus", "save_id"),
        .saveColumns = function(lang, corpus, found) {
            txt <- function(key) .nl_text(lang, "topics", key)
            .nl_save_scores(self, lang, corpus, list(
                mainOV = list(values = matrix(.nl_main_class(found$scores)), titles = txt("main_topic"), long = txt("main_long"), type = "nominal"),
                sharesOV = list(values = found$scores, titles = sprintf(txt("topic"), seq_len(found$k)), long = txt("share_long"), type = "continuous")))
        },

        .fillReading = function(lang, corpus, found, choice, bars, effects) {
            if (!isTRUE(self$options$showInterpretation))
                return()
            say <- .nl_say(lang)
            o <- self$options
            res <- self$results
            named <- private$.named(say, found)
            if (!is.null(choice))
                .nl_set_text(res$choicePlotReading, .nl_read_choice(say, choice, o$topics))
            if (isTRUE(o$plotWords))
                .nl_set_text(res$wordsPlotReading, .nl_read_topic_words(say, lang, found$words))
            if (isTRUE(o$plotLinks))
                .nl_set_text(res$linksPlotReading, .nl_read_links(say, stats::cor(found$share[!is.na(found$share[, 1]), ]), named))
            bars <- .nl_read_parts(say, bars, named)
            if (isTRUE(o$plotPeople))
                .nl_set_text(res$peoplePlotReading, bars)
            persons <- .nl_person_names(corpus, corpus$names)
            .nl_set_text(res$topicReading, .nl_read_topics(say, lang, found, persons[match(seq_len(max(corpus$people)), corpus$people)]))
            if (!is.null(effects$rows) && isTRUE(o$plotEffects))
                .nl_set_text(res$effectsPlotReading, .nl_read_effects_plot(say, effects$rows, named))
            if (isTRUE(o$plotPeople))
                bars <- NULL
            .nl_set_text(res$peopleReading, if (is.null(effects$rows)) bars else .nl_read_effects(say, effects, named, bars))
        },
        .named = function(say, found) say("topic_named", seq_len(found$k), found$first),

        .fillReport = function(lang, corpus, found, effects) {
            o <- self$options
            say <- .nl_say(lang)
            txt <- function(key) .nl_text(lang, "topics", key)
            named <- private$.named(say, found)
            spoken <- length(unique(corpus$people))
            .nl_write(self$results$keySummary, .nl_guide_md(items = c(
                sprintf(txt("key_size"), length(corpus$words), spoken, found$k),
                sprintf(txt("key_topic"), seq_len(found$k), found$table$percent, found$first),
                if (!is.null(effects$rows)) .nl_key_effects(say, effects$rows, named))))
            .nl_close(self$results, say,
                .nl_conclude_topics(say, lang, found, spoken, effects, named),
                .nl_report_topics(say, found, effects, named),
                .nl_method(say, lang, o, corpus, .nl_method_topics(say, o, found, effects, private$.variables(), isTRUE(o$showChoice), private$.numbers())))
            .nl_show_choices(self$results, lang, .nl_topics_choices(o, corpus, lang, private$.variables()))
            .nl_write(self$results$reproducibility, .nl_versions(o, lang))
            self$results$reproducibilityCode$setContent(private$.code())
        },

        .code = function() {
            o <- self$options
            paste(c(
                .nl_corpus_code(o), "people <- NarrativeLab:::.nl_people(docs)",
                sprintf("pieces <- NarrativeLab:::.nl_pieces(docs$text, cut = %s, size = %d)", isTRUE(o$cut), o$segmentSize),
                sprintf("counts <- NarrativeLab:::.nl_segment_counts(\n  pieces, stop_words, remove_numbers = %s, min_segments = %d)",
                        isTRUE(o$removeNumbers), o$minSegments),
                "corpus <- quanteda::convert(\n  counts[quanteda::rowSums(counts) > 0, ], to = \"stm\")",
                sprintf("model <- stm::stm(\n  corpus$documents, corpus$vocab, K = %d,\n  init.type = \"Spectral\", seed = %d)", o$topics, o$seed),
                "stm::labelTopics(model)",
                sprintf("found <- NarrativeLab:::.nl_topics(counts, k = %d, seed = %d)", o$topics, o$seed),
                "size <- quanteda::rowSums(counts)",
                "scores <- 100 * NarrativeLab:::.nl_unit_scores(\n  found$share, size, pieces$doc, length(docs$text))",
                .nl_effects_code(o, private$.variables())), collapse = "\n")
        },

        .plotChoice = function(image, ggtheme, theme, ...) {
            if (is.null(image$state)) return(FALSE)
            .nl_safe_plot(self, .nl_plot_choice(image$state, ggtheme, theme))
        },
        .plotWords = function(image, ggtheme, theme, ...) {
            if (is.null(image$state)) return(FALSE)
            .nl_safe_plot(self, .nl_plot_topic_words(image$state, ggtheme, theme))
        },
        .plotLinks = function(image, ggtheme, theme, ...) {
            if (is.null(image$state)) return(FALSE)
            .nl_safe_plot(self, .nl_plot_links(image$state, ggtheme, theme))
        },
        .plotPeople = function(image, ggtheme, theme, ...) {
            if (is.null(image$state)) return(FALSE)
            .nl_safe_plot(self, .nl_plot_shares(image$state, ggtheme, theme))
        },
        .plotEffects = function(image, ggtheme, theme, ...) {
            if (is.null(image$state)) return(FALSE)
            .nl_safe_plot(self, .nl_plot_effects(image$state, ggtheme, theme))
        }
    )
)
