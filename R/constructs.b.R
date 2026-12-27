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
# Guided Constructs analysis.
# ES: Análisis de Constructos guiados.
#
# How much each text speaks of the constructs that the user looks for, from some seed words (R/constructs.R), which constructs go with
# the variables of the people or with time (R/effects.R), and how they change inside the text.
# ES: Cuánto habla cada texto de los constructos que busca el usuario, a partir de unas palabras semilla; qué constructos van con las
# variables de las personas o con el tiempo; y cómo cambian dentro del texto.
#
# Workflow
# 1. Read the constructs and lay out the tables from the options and the levels
# 2. Read and prepare the corpus; cut the texts if asked, and count their words, the seeds always among them
# 3. Fit the model several times and keep the run most like the others
# 4. Describe the constructs: seeds found, agreement with them, stability, words, plots and typical texts
# 5. Say how much each text speaks of each construct; test the variables, the moments and the change inside the text by people
# 6. Save the columns, and write the report text and the reproducibility record
#
# ES: Flujo: leer los constructos y disponer las tablas; preparar el corpus y contar sus palabras, siempre con las semillas; ajustar el
# modelo varias veces y conservar la ejecución más parecida a las demás; describir los constructos; decir cuánto habla cada texto de
# cada uno y probar las variables, los momentos y el cambio dentro del texto por personas; y guardar las columnas y escribir el
# informe.
# -----------------------------------------------------------------------------
constructsClass <- if (requireNamespace("jmvcore", quietly = TRUE)) R6::R6Class(
    "constructsClass",
    inherit = constructsBase,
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
            cut <- isTRUE(o$cut)
            .nl_show_guides(res, lang, "constructs", list(
                guideConstructs = c("guide_constructs_title", "guide_seeds", "guide_star", "guide_score", if (o$residual > 0) "guide_rest", "guide_agreement",
                                    if (o$repeats > 0) "guide_stability", "guide_added", "guide_mistake", "guide_matter", "guide_constructs_report"),
                guidePeople = c("guide_people_title", "guide_row", if (isTRUE(o$showEffects)) c("guide_points", "guide_test"),
                                if (cut && isTRUE(o$showWithin)) "guide_within", "guide_conclude", "guide_save")))
            private$.written <- .nl_read_constructs(o$constructs, .nl_text(lang, "constructs", "unnamed"))
            seeds <- private$.written$seeds
            missing <- if (!.nl_has_texts(o)) .nl_text(lang, "corpus", if (o$source == "box") "choose_box" else "choose")
                else if (length(seeds) == 0) .nl_text(lang, "constructs", "to_start")
                else if (length(seeds) + o$residual < 2) .nl_text(lang, "constructs", "to_start_one")
            .nl_set_text(res$start, missing)
            private$.ready <- is.null(missing)
            if (!private$.ready) {
                for (item in res$items)
                    if (!item$name %in% c("start", "intro", "sharesOV"))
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
            corpus <- .nl_prepare_corpus(o, self$data, lang, private$.readBox(lang), paired = TRUE)
            corpus$names <- .nl_doc_names(corpus$input, self$data, lang)
            found <- private$.form(lang, corpus)
            private$.fillConstructs(lang, corpus, found)
            private$.checkpoint()
            bars <- private$.fillPeople(lang, corpus, found)
            mine <- seq_len(found$m)
            effects <- .nl_fill_effects(self, lang, corpus, found$scores[, mine, drop = FALSE], private$.variables(),
                                        .nl_interview_moments(o, private$.readBox(lang), self$data), found$names, found$names[mine], "constructs",
                                        shaky = if (!is.null(found$steady)) found$names[mine][which(found$steady < .nl_firm_r[["half"]])] else character())
            within <- private$.fillWithin(lang, corpus, found)
            if (!is.null(corpus$input$rows))
                .nl_save_scores(self, lang, corpus, list(sharesOV = list(
                    values = found$scores, titles = found$names, long = .nl_text(lang, "constructs", "score_long"), type = "continuous")))
            private$.fillReading(lang, corpus, found, bars, effects, within)
            .nl_insert_notices(self$results, o, c(corpus$notices, private$.warnings(lang, corpus, found), effects$notices,
                if (isTRUE(o$cut) && isTRUE(o$showWithin) && is.null(within)) .nl_text(lang, "constructs", "no_within"),
                if (length(.nl_save_wanted(self, "sharesOV")) > 0 && is.null(corpus$input$rows)) .nl_text(lang, "corpus", "save_id")))
            private$.fillReport(lang, corpus, found, effects, within)
        },

        # What the user wrote, read in .init: list(seeds, incomplete); and whether there is enough to calculate.
        # ES: Lo que escribió el usuario, leído en .init; y si hay bastante para calcular.
        .written = NULL,
        # The constructs without any seed word in the texts, set in .form: data.frame(name, wrote).
        # ES: Los constructos sin ninguna palabra semilla en los textos.
        .lost = NULL,
        .ready = FALSE,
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

        .variables = function() unique(c(self$options$group, self$options$covs)),

        # The constructs and, after them, the free topics.
        # ES: Los constructos y, tras ellos, los temas libres.
        .names = function(lang) {
            free <- self$options$residual
            c(names(private$.written$seeds),
              if (free == 1) .nl_text(lang, "constructs", "rest") else if (free > 1) sprintf(.nl_text(lang, "constructs", "rest_many"), seq_len(free)))
        },

        # ---------------------------------------------------------------------
        # The rows and the columns that the options and the header of the data already tell.
        # ES: Las filas y columnas que ya se saben por las opciones y la cabecera de los datos.
        # ---------------------------------------------------------------------
        .layOut = function(lang) {
            o <- self$options
            res <- self$results
            names <- private$.names(lang)
            m <- length(private$.written$seeds)
            k <- length(names)
            .nl_lay_rows(res$constructTable, k)
            .nl_lay_rows(res$seedTable, sum(lengths(private$.written$seeds)))
            .nl_lay_rows(res$words, k * o$topWords)
            .nl_lay_rows(res$texts, m * o$topTexts)
            .nl_lay_rows(res$people, o$topPeople)
            .nl_lay_rows(res$within, m)
            res$constructTable$getColumn("steady")$setVisible(o$repeats > 0)
            for (i in seq_len(k))
                res$people$addColumn(paste0("class_", i), title = names[i], superTitle = .nl_text(lang, "topics", "percent_of_text"), type = "number", format = "zto")
            for (table in list(res$effects, res$within)) for (side in c("lower", "upper"))
                table$getColumn(side)$setSuperTitle(sprintf(.nl_text(lang, "compare", "interval"), format(o$ciWidth)))
            rows <- .nl_effect_size(self$data, private$.variables(), o$interaction, length(.nl_interview_moments(o, private$.readBox(lang), self$data)))
            if (rows == 0)
                for (name in c("effects", "effectsPlot", "effectsPlotReading"))
                    res[[name]]$setVisible(FALSE)
            .nl_lay_rows(res$effects, m * rows)
            res$wordsPlot$setSize(640, .nl_page_height(90 + ceiling(k / 2) * (54 + 21 * o$topWords)))
        },

        # ---------------------------------------------------------------------
        # The constructs. They are kept as numbers, without any word: showing one more result does not fit the model again.
        # ES: Los constructos. Se guardan como números, sin ninguna palabra: mostrar un resultado más no vuelve a ajustar el modelo.
        # ---------------------------------------------------------------------
        .form = function(lang, corpus) {
            o <- self$options
            checkpoint <- function() private$.checkpoint()
            seeds <- private$.written$seeds
            pieces <- .nl_pieces(corpus$docs$text, isTRUE(o$cut), o$segmentSize, checkpoint)
            counts <- .nl_construct_counts(pieces, seeds, corpus$stop_words, o$removeNumbers, o$minSegments)
            at <- .nl_seed_words(seeds, quanteda::featnames(counts))
            if (length(unlist(at)) == 0)
                jmvcore::reject(.nl_text(lang, "constructs", "none"))
            kept <- .nl_found_constructs(seeds, at)
            private$.lost <- kept$lost
            seeds <- private$.written$seeds <- kept$seeds
            at <- kept$at
            if (length(seeds) + o$residual < 2)
                jmvcore::reject(.nl_text(lang, "constructs", "one_found"))
            size <- unname(quanteda::rowSums(counts))
            people <- corpus$people[pieces$doc]
            made <- self$results$constructTable$state
            if (is.null(made)) {
                made <- .nl_construct_runs(counts, seeds, o$residual, private$.gamma(), o$seedWeight, pieces$doc, length(corpus$words), o$repeats, o$seed, checkpoint)
                if (is.null(made))
                    jmvcore::reject(.nl_text(lang, "constructs", "none"))
                made$word <- unname(made$word)
                made$table <- .nl_construct_table(made, counts, at, pieces$doc, people)
                self$results$constructTable$setState(made)
            }
            found <- c(list(pieces = pieces, counts = counts, people = people, size = size, names = private$.names(lang), m = length(seeds)), made)
            found$k <- length(found$names)
            colnames(found$word) <- quanteda::featnames(counts)
            found$words <- .nl_topic_words(found, counts, people, o$topWords)
            # A word is a seed only in its own construct.
            # ES: Una palabra es semilla solo en su propio constructo.
            mine <- vapply(seq_len(nrow(found$words)), function(i) found$words$class[i] <= found$m &&
                found$words$word[i] %in% unlist(at[[min(found$words$class[i], found$m)]]), TRUE)
            found$words$kind <- ifelse(mine, "seed", "model")
            found$seeds <- .nl_seed_table(counts, seeds, people)
            found
        },
        .gamma = function() if (isTRUE(self$options$cut) && isTRUE(self$options$sequential)) self$options$carry else 0,

        .fillConstructs = function(lang, corpus, found) {
            txt <- function(key) .nl_text(lang, "constructs", key)
            o <- self$options
            res <- self$results
            values <- found$table
            values$class <- found$names
            values$steady <- if (is.null(found$steady)) NA_real_ else c(found$steady, rep(NA, found$k - found$m))
            lost <- private$.lost
            if (nrow(lost) > 0) {
                gone <- values[rep(NA_integer_, nrow(lost)), ]
                gone$class <- sprintf(txt("not_calculated_row"), lost$name)
                gone$wrote <- lost$wrote
                gone$seeds <- 0L
                gone$people <- 0L
                values <- rbind(values, gone)
                res$constructTable$setNote("lost", txt("not_calculated_note"))
            }
            .nl_fill_rows(res$constructTable, values)
            res$constructTable$setNote("seeds", txt("seeds_note"))
            res$constructTable$setNote("pooled", .nl_text(lang, "corpus", "pooled_note"))
            res$constructTable$setNote("direct", txt("direct_note"))
            if (!is.null(found$steady)) res$constructTable$setNote("steady", sprintf(txt("steady_note"), o$repeats, as.integer(found$used)))
            else {
                res$constructTable$getColumn("steady")$setVisible(FALSE)
                res$constructTable$setNote("steady", txt("no_steady"))
            }
            if (found$k > found$m)
                res$constructTable$setNote("rest", sprintf(txt("rest_note"), paste(found$names[-seq_len(found$m)], collapse = ", ")))
            silent <- sum(found$size == 0)
            if (silent > 0)
                res$constructTable$setNote("left", sprintf(txt("left_out"), silent, length(found$size)))
            seeds <- found$seeds
            seeds$class <- found$names[seeds$class]
            .nl_fill_rows(res$seedTable, seeds)
            res$seedTable$setNote("found", txt("found_note"))
            words <- found$words
            words$class <- found$names[words$class]
            words$kind <- ifelse(words$kind == "seed", txt("from_seed"), txt("from_model"))
            .nl_fill_rows(res$words, words)
            res$words$setNote("origin", txt("origin_note"))
            if (isTRUE(o$plotWords)) {
                drawn <- found$words[c("class", "term", "percent")]
                drawn$kind <- factor(found$words$kind, c("seed", "model"), c(txt("from_seed_long"), txt("from_model_long")))
                res$wordsPlot$setState(list(words = drawn, names = found$names, label = txt("percent_of_construct")))
            }
            if (isTRUE(o$showTexts)) {
                typical <- .nl_topic_texts(found$share, found$people, o$topTexts)
                typical <- typical[typical$class <= found$m, ]
                said <- .nl_said(found$pieces$text[typical$piece])
                .nl_fill_rows(res$texts, data.frame(
                    class = found$names[typical$class], person = corpus$names[found$pieces$doc[typical$piece]], percent = typical$percent,
                    fragment = .nl_short(said, 400), stringsAsFactors = FALSE))
                res$texts$setNote("said", txt("texts_note"))
            }
        },

        # ---------------------------------------------------------------------
        # How much each text speaks of each construct. Output: what the bars show.
        # ES: Cuánto habla cada texto de cada constructo. Salida: lo que muestran las barras.
        # ---------------------------------------------------------------------
        .fillPeople = function(lang, corpus, found) {
            o <- self$options
            res <- self$results
            n <- length(corpus$words)
            values <- data.frame(person = corpus$names, found$scores, stringsAsFactors = FALSE)
            names(values)[-1] <- paste0("class_", seq_len(found$k))
            .nl_name_columns(res$people, found$names)
            .nl_fill_rows(res$people, utils::head(values, o$topPeople))
            if (n > o$topPeople)
                res$people$setNote("some", sprintf(.nl_text(lang, "worlds", "some_people"), o$topPeople, n))
            state <- .nl_shares_state(found$scores, corpus$names, .nl_bar_level(o, self$data, corpus), found$table$percent, found$names,
                                      list(each = .nl_text(lang, "topics", "percent_of_text"), mean = .nl_text(lang, "topics", "mean_percent"),
                                           all = .nl_text(lang, "worlds", "all_texts")))
            if (isTRUE(o$plotPeople)) {
                res$peoplePlot$setSize(640, .nl_shares_height(state))
                res$peoplePlot$setState(state)
            }
            state
        },

        # ---------------------------------------------------------------------
        # The start, the middle and the end of the texts. Output: .nl_within(), or NULL when it is not asked for or cannot be done.
        # ES: El principio, la mitad y el final de los textos. NULL si no se pide o no se puede.
        # ---------------------------------------------------------------------
        .fillWithin = function(lang, corpus, found) {
            o <- self$options
            res <- self$results
            if (!isTRUE(o$cut) || !isTRUE(o$showWithin))
                return(NULL)
            txt <- function(key) .nl_text(lang, "constructs", key)
            within <- res$within$state
            if (is.null(within)) {
                thirds <- .nl_thirds(found$share[, seq_len(found$m), drop = FALSE], found$size, found$pieces$doc, length(corpus$words))
                within <- .nl_within(thirds, corpus$people, o$shuffles, o$seed, o$ciWidth)
                res$within$setState(within)
            }
            if (is.null(within)) {
                for (name in c("within", "withinPlot", "withinPlotReading"))
                    res[[name]]$setVisible(FALSE)
                return(NULL)
            }
            values <- within$rows
            values$class <- found$names[values$class]
            .nl_fill_rows(res$within, values)
            res$within$setNote("within", sprintf(txt("within_note"), within$people))
            res$within$setNote("test", if (anyNA(within$rows$p)) txt("within_few") else sprintf(txt("within_test"), o$shuffles))
            res$withinPlot$setSize(640, max(340, 200 + 30 * found$m))
            res$withinPlot$setState(list(means = as.matrix(within$rows[c("start", "middle", "end")]), names = found$names[seq_len(found$m)],
                                         thirds = c(txt("start"), txt("middle"), txt("end")), label = txt("mean_axis")))
            within
        },

        # What these texts or these seed words do not allow, or what makes a construct suspicious.
        # ES: Lo que estos textos o estas semillas no permiten, o lo que hace dudar de un constructo.
        .warnings = function(lang, corpus, found) {
            txt <- function(key, ...) sprintf(.nl_text(lang, "constructs", key), ...)
            t <- found$table[seq_len(found$m), ]
            spoken <- sum(found$size > 0)
            of <- function(which) paste(found$names[which], collapse = ", ")
            few <- t$seeds < 4
            away <- !is.na(t$direct) & t$direct < .nl_firm_r[["lost"]]
            two <- unique(found$seeds$seed[found$seeds$two])
            c(if (length(private$.written$incomplete) > 0) txt("empty", paste(private$.written$incomplete, collapse = ", ")),
              if (nrow(private$.lost) > 0) txt("lost", paste(private$.lost$name, collapse = ", ")),
              if (any(few)) txt("few_seeds", of(few)),
              if (length(two) > 0) txt("twice", paste(two, collapse = ", ")),
              if (any(away)) paste(c(txt("drifted", of(away)), if (isTRUE(self$options$sequential)) txt("drifted_carried")), collapse = " "),
              if (found$m == 1 && found$k == 2) txt("one_rest"),
              if (spoken < 10 * found$k) txt("few_texts", spoken),
              if (any(t$share >= 50) && length(unique(corpus$people)) > 1) .nl_dominated(lang, found$names[which(t$share >= 50)]),
              if (sum(found$size) < 500 * found$k) txt("few_words", as.integer(sum(found$size)), found$k),
              if (!isTRUE(self$options$cut) && stats::median(corpus$words) > 300) txt("long_texts", stats::median(corpus$words)))
        },

        .named = function(say, found) c(say("quoted", found$names[seq_len(found$m)]),
            if (found$k == found$m + 1) say("rest_named") else if (found$k > found$m) say("rest_named_many", seq_len(found$k - found$m))),
        .fillReading = function(lang, corpus, found, bars, effects, within) {
            if (!isTRUE(self$options$showInterpretation))
                return()
            say <- .nl_say(lang)
            o <- self$options
            res <- self$results
            named <- private$.named(say, found)
            if (isTRUE(o$plotWords))
                .nl_set_text(res$wordsPlotReading, .nl_read_construct_words(say, lang, found, named))
            persons <- .nl_person_names(corpus, corpus$names)
            .nl_set_text(res$constructReading, .nl_read_constructs_found(say, lang, found, persons[match(seq_len(max(corpus$people)), corpus$people)], named))
            bars <- .nl_read_parts(say, bars, named)
            if (isTRUE(o$plotPeople)) {
                .nl_set_text(res$peoplePlotReading, bars)
                bars <- NULL
            }
            if (!is.null(effects$rows) && isTRUE(o$plotEffects))
                .nl_set_text(res$effectsPlotReading, .nl_read_effects_plot(say, effects$rows, named))
            .nl_set_text(res$peopleReading, if (is.null(effects$rows)) bars else .nl_read_effects(say, effects, named, bars))
            if (!is.null(within))
                .nl_set_text(res$withinPlotReading, .nl_read_within(say, within, named))
        },

        .fillReport = function(lang, corpus, found, effects, within) {
            o <- self$options
            say <- .nl_say(lang)
            txt <- function(key) .nl_text(lang, "constructs", key)
            named <- private$.named(say, found)
            seeds <- private$.written$seeds
            mine <- seq_len(found$m)
            spoken <- length(unique(corpus$people))
            .nl_write(self$results$keySummary, .nl_guide_md(items = c(
                sprintf(txt("key_size"), length(corpus$words), spoken, found$m),
                sprintf(txt("key_construct"), found$names[mine], found$table$percent[mine], found$table$people[mine], spoken),
                if (!is.null(effects$rows)) .nl_key_effects(say, effects$rows, named))))
            .nl_close(self$results, say,
                .nl_conclude_constructs(say, found, spoken, effects, within, named),
                .nl_report_constructs(say, o, found, effects, within, named),
                .nl_method(say, lang, o, corpus, .nl_method_constructs(say, o, found, seeds, effects, within, private$.variables())))
            .nl_show_choices(self$results, lang, .nl_constructs_choices(o, corpus, lang, seeds, private$.variables()))
            .nl_write(self$results$reproducibility, .nl_versions(o, lang))
            self$results$reproducibilityCode$setContent(private$.code(found$used))
        },

        .code = function(used) {
            o <- self$options
            seeds <- private$.written$seeds
            tested <- isTRUE(o$showEffects) && (length(private$.variables()) > 0 || o$unit == "interview")
            paste(c(
                .nl_corpus_code(o), "people <- NarrativeLab:::.nl_people(docs)",
                sprintf("seeds <- list(\n  %s)", paste(vapply(names(seeds), function(name) sprintf(
                    "%s = c(%s)", .nl_quote(name), paste(strwrap(paste(vapply(seeds[[name]], .nl_quote, ""), collapse = ", "), 60), collapse = "\n    ")), ""), collapse = ",\n  ")),
                sprintf("pieces <- NarrativeLab:::.nl_pieces(docs$text, cut = %s, size = %d)", isTRUE(o$cut), o$segmentSize),
                sprintf("counts <- NarrativeLab:::.nl_construct_counts(\n  pieces, seeds, stop_words, remove_numbers = %s, min_segments = %d)",
                        isTRUE(o$removeNumbers), o$minSegments),
                sprintf("# the run most like the others was the one with the seed %d", as.integer(used)),
                sprintf("model <- NarrativeLab:::.nl_with_seed(%d, seededlda::textmodel_seededlda(\n  counts[quanteda::rowSums(counts) > 0, ],\n  quanteda::dictionary(seeds, tolower = FALSE),\n  residual = %d, weight = %s, gamma = %s))",
                        as.integer(used), as.integer(o$residual), format(o$seedWeight), format(private$.gamma())),
                "seededlda::terms(model)",
                if (tested) c(
                    "size <- quanteda::rowSums(counts)", "share <- matrix(NA, nrow(counts), ncol(model$theta))", "share[size > 0, ] <- model$theta",
                    "scores <- 100 * NarrativeLab:::.nl_unit_scores(\n  share, size, pieces$doc, length(docs$text))",
                    "scores <- scores[, seq_along(seeds), drop = FALSE]",
                    .nl_effects_code(o, private$.variables()))), collapse = "\n")
        },

        .plotWords = function(image, ggtheme, theme, ...) {
            if (is.null(image$state)) return(FALSE)
            .nl_safe_plot(self, .nl_plot_topic_words(image$state, ggtheme, theme))
        },
        .plotPeople = function(image, ggtheme, theme, ...) {
            if (is.null(image$state)) return(FALSE)
            .nl_safe_plot(self, .nl_plot_shares(image$state, ggtheme, theme))
        },
        .plotEffects = function(image, ggtheme, theme, ...) {
            if (is.null(image$state)) return(FALSE)
            .nl_safe_plot(self, .nl_plot_effects(image$state, ggtheme, theme))
        },
        .plotWithin = function(image, ggtheme, theme, ...) {
            if (is.null(image$state)) return(FALSE)
            .nl_safe_plot(self, .nl_plot_within(image$state, ggtheme, theme))
        }
    )
)
