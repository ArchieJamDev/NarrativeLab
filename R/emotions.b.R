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
# Emotions and Categories analysis.
# ES: Análisis de Emociones y categorías.
#
# How much each text uses the words of each category of the user's own dictionary (R/dictionary.R), which categories go with the variables
# of the people or with time (R/effects.R), and how they go from the start to the end of the texts.
# ES: Cuánto usa cada texto las palabras de cada categoría del diccionario del usuario; qué categorías van con las variables de las
# personas o con el tiempo; y cómo van del principio al final de los textos.
#
# Workflow
# 1. Read the dictionary and lay out the tables from the options and the levels
# 2. Read and prepare the corpus; find the words of the dictionary, and the ones that are denied
# 3. Describe the categories: uses, people, denied uses, coverage, words behind each one and frequent words that are missing
# 4. Give each text its percentage in each category; test the variables, the moments and the change inside the texts by people
# 5. Save the columns, and write the report text and the reproducibility record
#
# ES: Flujo: leer el diccionario y disponer las tablas; preparar el corpus y buscar en él las palabras, con las que se niegan; describir las
# categorías, la cobertura y lo que falta; dar a cada texto su porcentaje y probar las variables, los momentos y el cambio dentro del texto
# por personas; y guardar las columnas y escribir el informe.
# -----------------------------------------------------------------------------
emotionsClass <- if (requireNamespace("jmvcore", quietly = TRUE)) R6::R6Class(
    "emotionsClass",
    inherit = emotionsBase,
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
            .nl_show_guides(res, lang, "emotions", list(
                guideCategories = c("guide_categories_title", "guide_percent", "guide_star", "guide_denied", "guide_coverage", "guide_missing", "guide_own",
                                    "guide_mistake", "guide_matter", "guide_report"),
                guidePeople = c("guide_people_title", "guide_row", "guide_balance", if (isTRUE(o$showEffects)) c("guide_points", "guide_test"),
                                if (isTRUE(o$showWithin)) "guide_within", "guide_short", "guide_save")))
            private$.dictionary <- .nl_read_dictionary(o$dictionary)
            missing <- if (!.nl_has_texts(o)) .nl_text(lang, "corpus", if (o$source == "box") "choose_box" else "choose")
                else if (nrow(private$.dictionary$entries) == 0) .nl_text(lang, "emotions", "to_start")
            .nl_set_text(res$start, missing)
            private$.ready <- is.null(missing)
            if (!private$.ready) {
                for (item in res$items)
                    if (!item$name %in% c("start", "intro", "scoresOV"))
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
            found <- private$.count(lang, corpus)
            private$.fillCategories(lang, corpus, found)
            private$.checkpoint()
            level <- .nl_bar_level(o, self$data, corpus)
            profile <- private$.fillPeople(lang, corpus, found, level)
            effects <- .nl_fill_effects(self, lang, corpus, found$scores, private$.variables(),
                                        .nl_interview_moments(o, private$.readBox(lang), self$data), found$titles, found$titles, "emotions")
            within <- private$.fillWithin(lang, corpus, found, level)
            if (!is.null(corpus$input$rows))
                .nl_save_scores(self, lang, corpus, list(scoresOV = list(
                    values = cbind(found$scores, found$coverage$each), titles = c(found$titles, .nl_text(lang, "emotions", "coverage")),
                    long = .nl_text(lang, "emotions", "score_long"), type = "continuous")))
            private$.fillReading(lang, corpus, found, profile, effects, within)
            .nl_insert_notices(self$results, o, c(corpus$notices, private$.warnings(lang, corpus, found), effects$notices,
                if (isTRUE(o$showWithin) && is.null(within)) .nl_text(lang, "emotions", "no_within"),
                if (length(.nl_save_wanted(self, "scoresOV")) > 0 && is.null(corpus$input$rows)) .nl_text(lang, "corpus", "save_id")))
            private$.fillReport(lang, corpus, found, effects, within)
        },

        # What the user wrote, read in .init (.nl_read_dictionary()); and whether there is enough to calculate.
        # ES: Lo que escribió el usuario, leído en .init; y si hay bastante para calcular.
        .dictionary = NULL,
        # The categories with no word in the texts, set in .count: data.frame(name, wrote).
        # ES: Las categorías sin ninguna palabra en los textos.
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

        # The categories and, when some are pleasant and others unpleasant, the balance.
        # ES: Las categorías y, si unas son agradables y otras desagradables, el balance.
        .titles = function(lang) {
            sign <- private$.dictionary$categories$sign
            c(private$.dictionary$categories$name, if (any(sign > 0) && any(sign < 0)) .nl_text(lang, "emotions", "balance"))
        },

        # ---------------------------------------------------------------------
        # The rows and the columns that the options and the header of the data already tell.
        # ES: Las filas y columnas que ya se saben por las opciones y la cabecera de los datos.
        # ---------------------------------------------------------------------
        .layOut = function(lang) {
            o <- self$options
            res <- self$results
            titles <- private$.titles(lang)
            k <- nrow(private$.dictionary$categories)
            .nl_lay_rows(res$categoryTable, k)
            .nl_lay_rows(res$coverage, 2)
            .nl_lay_rows(res$missing, o$topMissing)
            .nl_lay_rows(res$words, k * o$topWords)
            .nl_lay_rows(res$passages, k * o$topPassages)
            .nl_lay_rows(res$people, o$topPeople)
            .nl_lay_rows(res$within, length(titles))
            groups <- if (!is.null(o$group)) nlevels(as.factor(self$data[[o$group]])) else 0
            if (groups %in% 2:5) .nl_lay_rows(res$withinGroups, length(titles) * (groups - 1)) else res$withinGroups$setVisible(FALSE)
            for (i in seq_along(titles))
                res$people$addColumn(paste0("class_", i), title = titles[i], superTitle = .nl_text(lang, "emotions", "each_100"), type = "number", format = "zto")
            res$people$addColumn("coverage", title = .nl_text(lang, "emotions", "coverage"), type = "number", format = "zto")
            for (table in list(res$effects, res$within, res$withinGroups)) for (side in c("lower", "upper"))
                table$getColumn(side)$setSuperTitle(sprintf(.nl_text(lang, "compare", "interval"), format(o$ciWidth)))
            rows <- .nl_effect_size(self$data, private$.variables(), o$interaction, length(.nl_interview_moments(o, private$.readBox(lang), self$data)))
            if (rows == 0)
                for (name in c("effects", "effectsPlot", "effectsPlotReading", "peopleReading"))
                    res[[name]]$setVisible(FALSE)
            .nl_lay_rows(res$effects, length(titles) * rows)
            res$wordsPlot$setSize(640, .nl_page_height(90 + ceiling(k / 2) * (54 + 21 * o$topWords)))
        },

        # ---------------------------------------------------------------------
        # The words of the dictionary in the texts.
        # ES: Las palabras del diccionario en los textos.
        # ---------------------------------------------------------------------
        .count = function(lang, corpus) {
            o <- self$options
            d <- private$.dictionary
            private$.checkpoint()
            padded <- corpus$padded
            find <- function(entries) .nl_find_entries(padded, entries, c(.nl_negators[[o$language]], .nl_entries(o$extraNegators)),
                                                       .nl_not_negated[[o$language]], o$negationWindow, isTRUE(o$ignoreAccents))
            hits <- find(d$entries)
            if (nrow(hits) == 0) {
                other <- !isTRUE(o$ignoreAccents) && nrow(.nl_find_entries(padded, d$entries, no_accents = TRUE)) > 0
                jmvcore::reject(.nl_text(lang, "emotions", if (other) "none_accents" else "none"))
            }
            written <- d
            # Categories without a single use are not calculated (.nl_drop_unfound).
            # ES: Las categorías sin ningún uso no se calculan.
            made <- .nl_drop_unfound(d, hits)
            private$.lost <- made$lost
            if (nrow(made$lost) > 0) {
                d <- private$.dictionary <- made$dictionary
                hits <- find(d$entries)
            }
            scored <- .nl_dictionary_scores(hits, corpus$words, d$categories$sign, o$negation)
            k <- nrow(d$categories)
            made <- .nl_dictionary_table(hits, scored$used, d$entries, k, corpus$words, corpus$people)
            list(written = written$entries, k = k, names = d$categories$name, sign = d$categories$sign, titles = private$.titles(lang), entries = d$entries, padded = padded,
                 hits = hits, used = scored$used, scores = unname(cbind(scored$percent, scored$balance)), balance = scored$balance,
                 table = made$rows, times = made$times,
                 coverage = .nl_dictionary_coverage(padded, hits, corpus$people, corpus$stop_words),
                 words = .nl_dictionary_words(padded, hits[scored$used, ], corpus$people, o$topWords))
        },

        .fillCategories = function(lang, corpus, found) {
            txt <- function(key, ...) .nl_filled(.nl_text(lang, "emotions", key), ...)
            o <- self$options
            res <- self$results
            values <- found$table
            values$class <- found$names
            lost <- private$.lost
            if (nrow(lost) > 0) {
                gone <- values[rep(NA_integer_, nrow(lost)), ]
                gone$class <- txt("not_calculated_row", lost$name)
                gone$wrote <- lost$wrote
                gone$found <- 0L
                values <- rbind(values, gone)
                res$categoryTable$setNote("lost", txt("not_calculated_note"))
            }
            .nl_fill_rows(res$categoryTable, values)
            res$categoryTable$setNote("percent", txt("percent_note"))
            res$categoryTable$setNote("pooled", .nl_text(lang, "corpus", "pooled_note"))
            res$categoryTable$setNote("denied", if (o$negation == "count") txt("denied_note_count") else txt(paste0("denied_note_", o$negation), as.integer(o$negationWindow)))
            res$categoryTable$setNote("entries", txt("entries_note"))
            .nl_fill_rows(res$coverage, data.frame(kind = c(txt("all_words"), txt("content_words")), found$coverage$rows, stringsAsFactors = FALSE))
            res$coverage$setNote("content", if (isTRUE(o$removeStop)) txt("content_note") else txt("content_note_all"))
            if (isTRUE(o$showMissing)) {
                .nl_fill_rows(res$missing, utils::head(found$coverage$missing, o$topMissing))
                res$missing$setNote("missing", txt("missing_note"))
            }
            words <- found$words
            words$class <- found$names[words$class]
            .nl_fill_rows(res$words, words)
            if (isTRUE(o$plotWords))
                res$wordsPlot$setState(list(words = found$words[c("class", "term", "percent")], names = found$names, label = txt("percent_of_category")))
            if (isTRUE(o$showPassages)) {
                said <- .nl_dictionary_passages(found$padded, found$hits, 8, o$topPassages)
                .nl_fill_rows(res$passages, data.frame(class = found$names[said$class], person = corpus$names[said$doc],
                                                       negated = ifelse(said$negated, txt("yes"), ""), fragment = said$text, stringsAsFactors = FALSE))
                res$passages$setNote("said", txt("passages_note"))
            }
        },

        # ---------------------------------------------------------------------
        # How much each text uses each category. Output: what the plot shows, one row per text and category.
        # ES: Cuánto usa cada texto cada categoría. Salida: lo que muestra el gráfico, una fila por texto y categoría.
        # ---------------------------------------------------------------------
        .fillPeople = function(lang, corpus, found, level) {
            o <- self$options
            res <- self$results
            txt <- function(key) .nl_text(lang, "emotions", key)
            n <- length(corpus$words)
            values <- data.frame(person = corpus$names, found$scores, coverage = found$coverage$each, stringsAsFactors = FALSE)
            names(values)[1 + seq_along(found$titles)] <- paste0("class_", seq_along(found$titles))
            .nl_name_columns(res$people, found$titles)
            .nl_fill_rows(res$people, utils::head(values, o$topPeople))
            if (n > o$topPeople)
                res$people$setNote("some", sprintf(.nl_text(lang, "worlds", "some_people"), o$topPeople, n))
            if (!is.null(found$balance))
                res$people$setNote("balance", private$.balanceNote(txt, found))
            state <- .nl_profile_state(found$scores, corpus$people, level, found$titles, list(axis = txt("each_100"), all = .nl_text(lang, "worlds", "all_texts"),
                                                                                             mean = txt("mean_caption")))
            if (isTRUE(o$plotPeople)) {
                res$peoplePlot$setSize(640, .nl_profile_height(state))
                res$peoplePlot$setState(state)
            }
            state
        },
        .balanceNote = function(txt, found) sprintf(txt("balance_note"), paste(found$names[found$sign > 0], collapse = ", "), paste(found$names[found$sign < 0], collapse = ", ")),

        # ---------------------------------------------------------------------
        # From the start to the end of the texts. Output: .nl_within() with the points of the plot, or NULL when no text is long enough.
        # ES: Del principio al final de los textos. NULL si ningún texto es bastante largo.
        # ---------------------------------------------------------------------
        .fillWithin = function(lang, corpus, found, level) {
            o <- self$options
            res <- self$results
            if (!isTRUE(o$showWithin))
                return(NULL)
            txt <- function(key, ...) .nl_filled(.nl_text(lang, "emotions", key), ...)
            cut <- function(parts) .nl_trajectory(found$padded, found$hits[found$used | o$negation == "turn", ], found$sign, parts, o$negation, 30 / parts)
            thirds <- cut(3)
            within <- res$within$state
            if (is.null(within)) {
                within <- .nl_within(thirds, corpus$people, o$shuffles, o$seed, o$ciWidth)
                res$within$setState(within)
            }
            if (is.null(within)) {
                for (name in c("within", "withinGroups", "withinPlot", "withinPlotReading"))
                    res[[name]]$setVisible(FALSE)
                return(NULL)
            }
            values <- within$rows
            values$class <- found$titles[values$class]
            .nl_fill_rows(res$within, values)
            res$within$setNote("within", txt("within_note", within$people, thirds$used, length(corpus$words)))
            res$within$setNote("test", if (anyNA(within$rows$p)) txt("within_few") else txt("within_test", o$shuffles))
            level <- if (nlevels(level) %in% 2:5) level
            # Between the groups of people, and not between the moments, which are of the same people.
            # ES: Entre los grupos de personas, y no entre los momentos, que son de las mismas personas.
            groups <- if (!is.null(o$group) && !is.null(level)) {
                made <- res$withinGroups$state
                if (is.null(made))
                    made <- .nl_within_groups(thirds, corpus$people, level, o$shuffles, o$seed, o$ciWidth)
                res$withinGroups$setState(made)
                made
            }
            if (is.null(groups)) res$withinGroups$setVisible(FALSE)
            else {
                shown <- groups
                shown$class <- found$titles[groups$score]
                shown$contrast <- sprintf(.nl_text(lang, "topics", "minus"), groups$level, groups$base)
                .nl_fill_rows(res$withinGroups, shown)
                res$withinGroups$setNote("change", txt("within_groups_note"))
                res$withinGroups$setNote("test", txt("within_groups_test", o$shuffles))
            }
            means <- .nl_trajectory_means(cut(o$parts), corpus$people, level)
            res$withinPlot$setSize(640, .nl_page_height(110 + 190 * ceiling(length(found$titles) / 2)))
            res$withinPlot$setState(list(means = means, names = found$titles, parts = o$parts, by = nlevels(means$level) > 1,
                                         labels = list(x = txt("part_axis"), y = .nl_text(lang, "emotions", "each_100"))))
            c(within, list(means = means, parts = o$parts, groups = groups))
        },

        # What these texts or this dictionary do not allow, or what makes a category suspicious.
        # ES: Lo que estos textos o este diccionario no permiten, o lo que hace dudar de una categoría.
        .warnings = function(lang, corpus, found) {
            txt <- function(key, ...) .nl_filled(.nl_text(lang, "emotions", key), ...)
            d <- private$.dictionary
            all <- found$written
            some <- function(x, most = 8L) .nl_enumerate(x, lang, most)
            said <- .nl_find_entries(found$padded, all)
            without <- !seq_len(nrow(all)) %in% said$entry
            hidden <- if (any(without) && !isTRUE(self$options$ignoreAccents)) {
                loose <- .nl_find_entries(found$padded, all[without, ], no_accents = TRUE, window = 0)
                all$entry[without][sort(unique(loose$entry))]
            }
            middle <- stats::median(corpus$words)
            c(if (length(d$lost) > 0) txt("lines_lost", length(d$lost), some(.nl_short(d$lost, 40), 3L)),
              if (length(d$empty) > 0) txt("empty", some(d$empty)),
              if (nrow(private$.lost) > 0) txt("lost", some(private$.lost$name)),
              if (length(hidden) > 0) txt("accents", some(hidden)),
              if (length(d$repeated) > 0) txt("repeated", some(d$repeated)),
              if (found$coverage$rows$percent[1] < 1) txt("little", found$coverage$rows$percent[1]),
              if (middle < 50) txt("short", middle, 100 / middle))
        },

        .fillReading = function(lang, corpus, found, profile, effects, within) {
            if (!isTRUE(self$options$showInterpretation))
                return()
            say <- .nl_say(lang)
            o <- self$options
            res <- self$results
            named <- private$.named(say, found)
            persons <- .nl_person_names(corpus, corpus$names)
            .nl_set_text(res$categoryReading, .nl_read_categories(say, lang, found, corpus$words, corpus$people,
                                                                  persons[match(seq_len(max(corpus$people)), corpus$people)], named, o$negation))
            if (isTRUE(o$plotWords))
                .nl_set_text(res$wordsPlotReading, .nl_read_topic_words(say, lang, found$words, named))
            # Without groups the plot is of the texts, and its title says so.
            # ES: Sin grupos el gráfico es de los textos, y su título lo dice.
            if (isTRUE(o$plotPeople)) {
                if (length(profile$rows) == 1) {
                    res$peoplePlot$setTitle(.nl_text(lang, "emotions", "plot_texts"))
                    res$peoplePlotReading$setTitle(.nl_text(lang, "emotions", "plot_texts_reading"))
                }
                .nl_set_text(res$peoplePlotReading, .nl_read_profile(say, profile, named))
            }
            if (!is.null(effects$rows)) {
                if (isTRUE(o$plotEffects))
                    .nl_set_text(res$effectsPlotReading, .nl_read_effects_plot(say, effects$rows, named))
                .nl_set_text(res$peopleReading, .nl_read_effects(say, effects, named, whole = FALSE))
            } else
                res$peopleReading$setVisible(FALSE)
            if (!is.null(within))
                .nl_set_text(res$withinPlotReading, .nl_read_trajectory(say, within, named))
        },
        .named = function(say, found) c(say("quoted", found$names), if (!is.null(found$balance)) say("dic_balance_named")),

        .fillReport = function(lang, corpus, found, effects, within) {
            o <- self$options
            say <- .nl_say(lang)
            txt <- function(key, ...) .nl_filled(.nl_text(lang, "emotions", key), ...)
            named <- private$.named(say, found)
            people <- length(unique(corpus$people))
            t <- found$table[order(-found$table$percent), ]
            .nl_write(self$results$keySummary, .nl_guide_md(items = c(
                txt("key_size", length(corpus$words), people, sum(corpus$words)),
                txt("key_coverage", found$coverage$rows$percent[1], found$coverage$rows$percent[2]),
                txt("key_category", found$names[t$class], t$percent, t$people, people),
                if (any(found$hits$negated)) txt("key_denied", sum(found$hits$negated), nrow(found$hits)),
                if (!is.null(effects$rows)) .nl_key_effects(say, effects$rows, named))))
            .nl_close(self$results, say,
                .nl_conclude_categories(say, lang, found, corpus$words, people, effects, within, named),
                .nl_report_categories(say, found, effects, within, named),
                .nl_method(say, lang, o, corpus, .nl_method_categories(say, o, found, effects, within, private$.variables())))
            .nl_show_choices(self$results, lang, .nl_emotions_choices(o, corpus, lang, found, private$.variables()))
            .nl_write(self$results$reproducibility, .nl_versions(o, lang))
            self$results$reproducibilityCode$setContent(private$.code(found))
        },

        .code = function(found) {
            o <- self$options
            tested <- isTRUE(o$showEffects) && (length(private$.variables()) > 0 || o$unit == "interview")
            paste(c(
                .nl_corpus_code(o), .nl_padded_code(o),
                "# dictionary.txt: the content of the box of the dictionary, saved as UTF-8",
                "dictionary <- NarrativeLab:::.nl_read_dictionary(\n  readLines(\"dictionary.txt\", encoding = \"UTF-8\"))",
                sprintf("deny <- c(NarrativeLab:::.nl_negators$%s, NarrativeLab:::.nl_entries(%s))", o$language, .nl_code_text(o$extraNegators)),
                sprintf("hits <- NarrativeLab:::.nl_find_entries(\n  padded, dictionary$entries, deny,\n  NarrativeLab:::.nl_not_negated$%s, window = %d, no_accents = %s)",
                        o$language, o$negationWindow, isTRUE(o$ignoreAccents)),
                if (nrow(private$.lost) > 0) c("# categories without a single use are not calculated",
                    "dictionary <- NarrativeLab:::.nl_drop_unfound(dictionary, hits)$dictionary",
                    sprintf("hits <- NarrativeLab:::.nl_find_entries(\n  padded, dictionary$entries, deny,\n  NarrativeLab:::.nl_not_negated$%s, window = %d, no_accents = %s)",
                        o$language, o$negationWindow, isTRUE(o$ignoreAccents))),
                sprintf("made <- NarrativeLab:::.nl_dictionary_scores(\n  hits, n_words, dictionary$categories$sign, negation = %s)", .nl_quote(o$negation)),
                "scores <- cbind(made$percent, made$balance)",
                "NarrativeLab:::.nl_dictionary_coverage(padded, hits, people, stop_words)$rows",
                if (tested) .nl_effects_code(o, private$.variables())), collapse = "\n")
        },

        .plotWords = function(image, ggtheme, theme, ...) {
            if (is.null(image$state)) return(FALSE)
            .nl_safe_plot(self, .nl_plot_topic_words(image$state, ggtheme, theme))
        },
        .plotPeople = function(image, ggtheme, theme, ...) {
            if (is.null(image$state)) return(FALSE)
            .nl_safe_plot(self, .nl_plot_profile(image$state, ggtheme, theme))
        },
        .plotEffects = function(image, ggtheme, theme, ...) {
            if (is.null(image$state)) return(FALSE)
            .nl_safe_plot(self, .nl_plot_effects(image$state, ggtheme, theme))
        },
        .plotWithin = function(image, ggtheme, theme, ...) {
            if (is.null(image$state)) return(FALSE)
            .nl_safe_plot(self, .nl_plot_trajectory(image$state, ggtheme, theme))
        }
    )
)
