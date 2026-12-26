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
            effects <- private$.fillEffects(lang, corpus, found)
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
            rows <- .nl_effect_size(self$data, private$.variables(), o$interaction, length(private$.moments(lang)))
            if (rows == 0)
                for (name in c("effects", "effectsPlot", "effectsPlotReading"))
                    res[[name]]$setVisible(FALSE)
            .nl_lay_rows(res$effects, k * rows)
            res$wordsPlot$setSize(640, private$.wordsHeight(k))
        },
        .wordsHeight = function(k) 60 + ceiling(k / 2) * (54 + 21 * self$options$topWords),

        # The interviews in their order, when each document is one of them.
        # ES: Las entrevistas en su orden, cuando cada documento es una de ellas.
        .moments = function(lang) {
            o <- self$options
            if (o$unit != "interview")
                return(character())
            box <- private$.readBox(lang)
            moment <- if (!is.null(box)) box$interviews$moment
                else if (!is.null(o$moment) && !is.null(o$docId)) levels(as.factor(self$data[[o$moment]]))
            .nl_moment_order(moment[nzchar(moment)])
        },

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
                said <- gsub(.nl_turn, "/", found$pieces$text[typical$piece], fixed = TRUE)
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
            state <- .nl_shares_state(found$scores, corpus$names, private$.levelOf(corpus), found$table$percent, sprintf(txt("topic"), seq_len(found$k)),
                                      list(each = txt("percent_of_text"), mean = txt("mean_percent"), all = .nl_text(lang, "worlds", "all_texts")))
            if (isTRUE(o$plotPeople)) {
                res$peoplePlot$setSize(640, .nl_shares_height(state))
                res$peoplePlot$setState(state)
            }
            state
        },

        # What separates the bars: the group or, without one, the moment.
        # ES: Lo que separa las barras: el grupo o, si no lo hay, el momento.
        .levelOf = function(corpus) {
            o <- self$options
            if (!is.null(o$group) && !is.null(corpus$input$rows))
                return(.nl_doc_groups(self$data[[o$group]], corpus$input$rows, length(corpus$words))$group)
            if (o$unit == "interview")
                return(private$.momentOf(corpus))
        },
        .momentOf = function(corpus) factor(corpus$docs$moment, .nl_moment_order(corpus$docs$moment[nzchar(corpus$docs$moment)])),

        # ---------------------------------------------------------------------
        # Which topics go with the variables or with time, tested by people. Output: list(rows, people, dropped, notices, time).
        # ES: Qué temas van con las variables o con el tiempo, probado por personas.
        # ---------------------------------------------------------------------
        .fillEffects = function(lang, corpus, found) {
            txt <- function(key) .nl_text(lang, "topics", key)
            o <- self$options
            res <- self$results
            hide <- function(notices = NULL) {
                for (name in c("effects", "effectsPlot", "effectsPlotReading"))
                    res[[name]]$setVisible(FALSE)
                list(notices = notices)
            }
            names <- private$.variables()
            moments <- private$.moments(lang)
            if (!isTRUE(o$showEffects) || (length(names) == 0 && length(moments) < 2))
                return(hide())
            if (length(names) > 0 && is.null(corpus$input$rows) && length(moments) < 2)
                return(hide(.nl_text(lang, "textdesc", "group_needs_id")))
            made <- res$effects$state
            if (is.null(made)) {
                made <- .nl_effects(found$scores, corpus$people, .nl_doc_variables(self$data, names, corpus$input$rows, length(corpus$words)),
                                    if (length(moments) > 1) private$.momentOf(corpus), isTRUE(o$interaction), o$shuffles, o$seed, o$ciWidth)
                res$effects$setState(made)
            }
            notices <- vapply(made$why, function(why) txt(paste0("why_", why)), "")
            if (is.null(made$rows))
                return(hide(notices))
            time <- if (o$source == "box" || is.null(o$moment)) txt("time") else o$moment
            rows <- .nl_effect_names(made$rows, txt, time)
            shown <- data.frame(variable = rows$variable_shown, class = rows$score, rows[c("contrast", "estimate", "lower", "upper", "p", "adjusted")])
            .nl_fill_rows(res$effects, shown)
            res$effects$setNote("points", txt("points_note"))
            if (any(!is.na(rows$spread) | !is.na(rows$with_spread)))
                res$effects$setNote("sd", txt("sd_note"))
            res$effects$setNote("test", sprintf(txt("test_note"), o$shuffles))
            if (any(rows$kind == "change"))
                res$effects$setNote("change", txt("change_note"))
            if (made$dropped > 0)
                res$effects$setNote("dropped", sprintf(txt("dropped"), made$dropped, made$people))
            panels <- unique(paste0(rows$variable_shown, ": ", rows$contrast))
            if (isTRUE(o$plotEffects)) {
                rows$panel <- factor(paste0(rows$variable_shown, ": ", rows$contrast), panels)
                rows$verdict <- factor(rows$adjusted <= 0.05, c(TRUE, FALSE), c(txt("differs"), txt("not_clear")))
                drawn <- rows[as.integer(rows$panel) <= 8, c("estimate", "lower", "upper", "score", "verdict", "panel")]
                drawn$panel <- droplevels(drawn$panel)
                res$effectsPlot$setSize(640, 90 + min(length(panels), 8) * (54 + 24 * found$k))
                res$effectsPlot$setState(list(rows = drawn, names = sprintf(txt("topic_words"), seq_len(found$k), found$first),
                                              label = txt("points_axis")))
            }
            c(made[c("people", "dropped")], list(rows = rows, notices = notices, time = time))
        },

        # What these texts do not allow, or what makes the topics suspicious.
        # ES: Lo que estos textos no permiten, o lo que hace dudar de los temas.
        .warnings = function(lang, corpus, found) {
            txt <- function(key, ...) sprintf(.nl_text(lang, "topics", key), ...)
            spoken <- sum(found$size > 0)
            c(if (spoken < 10 * found$k) txt("few_texts", spoken, found$k),
              if (!isTRUE(self$options$cut) && stats::median(corpus$words) > 300) txt("long_texts", stats::median(corpus$words)),
              if (!found$settled) txt("not_settled", as.integer(found$steps)))
        },

        # ---------------------------------------------------------------------
        # The columns of the data set, aligned on jamovi's own row numbers.
        # ES: Las columnas de los datos, alineadas con los números de fila de jamovi.
        # ---------------------------------------------------------------------
        .wanted = function() Filter(function(name) isTRUE(self$results[[name]]$enabled), c("mainOV", "sharesOV")),
        .unsaved = function(lang, corpus) if (length(private$.wanted()) > 0 && is.null(corpus$input$rows)) .nl_text(lang, "corpus", "save_id"),
        .saveColumns = function(lang, corpus, found) {
            txt <- function(key) .nl_text(lang, "topics", key)
            input <- corpus$input
            if (is.null(input$rows))
                return()
            named <- ifelse(nzchar(input$columns), input$columns, .nl_text(lang, "textdesc", "words_unmarked"))
            for (name in private$.wanted()) {
                output <- self$results[[name]]
                if (!output$isNotFilled())
                    next
                values <- if (name == "mainOV") matrix(.nl_main_topic(found$scores)) else found$scores
                titles <- if (name == "mainOV") txt("main_topic") else sprintf(txt("topic"), seq_len(found$k))
                each <- expand.grid(value = seq_along(titles), column = seq_along(named))
                shown <- if (length(named) == 1) titles[each$value]
                    else sprintf(.nl_text(lang, "textdesc", "save_of"), titles[each$value], named[each$column])
                n <- nrow(each)
                output$set(as.list(seq_len(n)), shown, rep(txt(if (name == "mainOV") "main_long" else "share_long"), n),
                           rep(if (name == "mainOV") "nominal" else "continuous", n))
                output$setRowNums(rownames(self$data))
                for (i in seq_len(n))
                    output$setValues(index = i, .nl_to_rows(values[, each$value[i]], input$rows[[each$column[i]]]))
            }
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
            q <- .nl_quote
            names <- private$.variables()
            tested <- isTRUE(o$showEffects) && (length(names) > 0 || o$unit == "interview")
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
                if (tested) c(
                    if (length(names) > 0) c(
                        if (o$source == "box") c("# data: the data set, with the columns of this analysis", sprintf(
                            "rows <- NarrativeLab:::.nl_link(\n  box$interviews, docs, data[[%s]])$rows", q(o$docId)))
                        else "rows <- list(docs$row_doc)",
                        sprintf("variables <- NarrativeLab:::.nl_doc_variables(\n  data, c(%s),\n  rows, length(docs$text))",
                                paste(vapply(names, q, ""), collapse = ",\n          "))),
                    sprintf("NarrativeLab:::.nl_effects(\n  scores, people, %s,\n  moment = %s, interaction = %s,\n  shuffles = %d, seed = %d, width = %s)$rows",
                            if (length(names) > 0) "variables" else "NULL", if (o$unit == "interview") "factor(docs$moment)" else "NULL",
                            isTRUE(o$interaction), o$shuffles, o$seed, format(o$ciWidth)))), collapse = "\n")
        },

        .plotChoice = function(image, ggtheme, theme, ...) {
            if (is.null(image$state)) return(FALSE)
            .nl_plot_choice(image$state, ggtheme, theme)
        },
        .plotWords = function(image, ggtheme, theme, ...) {
            if (is.null(image$state)) return(FALSE)
            .nl_plot_topic_words(image$state, ggtheme, theme)
        },
        .plotLinks = function(image, ggtheme, theme, ...) {
            if (is.null(image$state)) return(FALSE)
            .nl_plot_links(image$state, ggtheme, theme)
        },
        .plotPeople = function(image, ggtheme, theme, ...) {
            if (is.null(image$state)) return(FALSE)
            .nl_plot_shares(image$state, ggtheme, theme)
        },
        .plotEffects = function(image, ggtheme, theme, ...) {
            if (is.null(image$state)) return(FALSE)
            .nl_plot_effects(image$state, ggtheme, theme)
        }
    )
)
