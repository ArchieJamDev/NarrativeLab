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
# Lexical Worlds analysis.
# ES: Análisis de Mundos léxicos.
#
# The ways of speaking in a few long texts, with Reinert's method (R/reinert.R), and how much each
# person or group speaks in each one.
# ES: Las maneras de hablar de unos pocos textos largos, con el método de Reinert, y cuánto habla
# cada persona o grupo en cada una.
#
# Workflow
# 1. Lay out the tables from the options and the levels
# 2. Read and prepare the corpus; cut it into segments and count their words
# 3. Classify the segments, once or twice
# 4. Describe the classes: sizes, words, tree and typical fragments
# 5. Say who speaks in each class, and test the groups or the interviews by people
# 6. Save the columns, and write the report text and the reproducibility record
#
# ES: Flujo: disponer las tablas; preparar el corpus y cortarlo en segmentos; clasificarlos; describir
# las clases; decir quién habla en cada una y probar los grupos por personas; y guardar las columnas y escribir
# el informe.
# -----------------------------------------------------------------------------
lexicalworldsClass <- if (requireNamespace("jmvcore", quietly = TRUE)) R6::R6Class(
    "lexicalworldsClass",
    inherit = lexicalworldsBase,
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
            .nl_show_guides(res, lang, "worlds", list(
                guideClasses = c("guide_classes_title", "guide_segments", "guide_tree", "guide_height", "guide_words", "guide_share", "guide_classes_example",
                                 if (o$method == "double") "guide_double", if (isTRUE(o$showFragments)) "guide_fragments",
                                 "guide_mistake", "guide_matter", "guide_classes_report"),
                guidePeople = c("guide_people_title", "guide_parts", if (isTRUE(o$plotPeople)) "guide_people_plot", if (isTRUE(o$showGroups)) c("guide_test", "guide_people_conclude"), "guide_save",
                                "guide_people_report")))
            ready <- .nl_has_texts(o)
            .nl_set_text(res$start, if (!ready) .nl_text(lang, "corpus", if (o$source == "box") "choose_box" else "choose"))
            if (!ready) {
                for (name in c("guideClasses", "guidePeople", "keySummary", "choicesGuide", "classTable", "treePlot", "words", "fragments",
                               "treePlotReading", "classReading", "people", "peoplePlot", "peoplePlotReading", "groups", "peopleReading",
                               "conclusion", "method", "reproducibility",
                               "reproducibilityCode"))
                    res[[name]]$setVisible(FALSE)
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
            found <- private$.classify(lang, corpus)
            findings <- private$.fillClasses(lang, corpus, found)
            private$.checkpoint()
            private$.fillPeople(lang, corpus, found)
            compared <- private$.fillGroups(lang, corpus, found)
            private$.saveColumns(lang, corpus, found)
            private$.fillReading(lang, corpus, found, compared)
            .nl_insert_notices(self$results, o, c(corpus$notices, private$.warnings(lang, corpus, found), compared$notices, private$.unsaved(lang, corpus)))
            private$.fillReport(lang, corpus, found, compared, findings)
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
        .layOut = function(lang) {
            txt <- function(key) .nl_text(lang, "worlds", key)
            o <- self$options
            res <- self$results
            .nl_lay_rows(res$classTable, o$classes)
            .nl_lay_rows(res$words, o$classes * o$topWords)
            .nl_lay_rows(res$fragments, o$classes * o$topFragments)
            .nl_lay_rows(res$people, o$topPeople)
            .nl_lay_rows(res$groups, o$classes)
            for (class in seq_len(o$classes))
                res$people$addColumn(paste0("class_", class), title = sprintf(txt("class"), class), superTitle = txt("percent_of_text"),
                                     type = "number")
            res$people$addColumn("main", title = txt("main_class"), type = "integer")
            levels <- private$.levels(lang)
            for (i in seq_along(levels))
                res$groups$addColumn(paste0("level_", i), index = i + 1, title = levels[i], superTitle = txt("mean_percent"), type = "number")
            if (length(levels) < 2)
                res$groups$setVisible(FALSE)
            res$treePlot$setSize(640, 40 + 92 * o$classes)
        },

        # What the classes are compared by: the group or, without one and with one document per
        # interview, the moment. Known before any calculation.
        # ES: Por qué se comparan las clases: el grupo o, si no lo hay y cada documento es una entrevista,
        # el momento. Se sabe antes de calcular.
        .within = function() is.null(self$options$group) && self$options$unit == "interview",
        .levels = function(lang) {
            o <- self$options
            if (!is.null(o$group))
                return(levels(as.factor(self$data[[o$group]])))
            if (!private$.within())
                return(character())
            box <- private$.readBox(lang)
            moment <- if (!is.null(box)) box$interviews$moment
                else if (!is.null(o$moment) && !is.null(o$docId)) levels(as.factor(self$data[[o$moment]]))
            .nl_moment_order(moment[nzchar(moment)])
        },

        # ---------------------------------------------------------------------
        # The classes. They are kept with their table, without any text: showing one more result does
        # not form them again.
        # ES: Las clases. Se guardan con su tabla, sin ningún texto: mostrar un resultado más no las vuelve
        # a formar.
        # ---------------------------------------------------------------------
        .classify = function(lang, corpus) {
            txt <- function(key) .nl_text(lang, "worlds", key)
            o <- self$options
            checkpoint <- function() private$.checkpoint()
            found <- list(segments = .nl_segments(corpus$docs$text, o$segmentSize, checkpoint))
            found$counts <- .nl_segment_counts(found$segments, corpus$stop_words, o$removeNumbers, o$minSegments)
            found$people <- corpus$people[found$segments$doc]
            made <- self$results$classTable$state
            if (is.null(made)) {
                made <- private$.form(found$counts, checkpoint)
                if (is.null(made))
                    jmvcore::reject(sprintf(txt(if (o$method == "double") "none_double" else "none"), nrow(found$counts), ncol(found$counts)))
                self$results$classTable$setState(made)
            }
            found <- c(found, made)
            found$k <- max(found$group, na.rm = TRUE)
            found$sizes <- .nl_class_sizes(found$group, found$people, found$k)
            found$words <- .nl_class_words(found$counts, found$group, found$people, found$k)
            found$shares <- .nl_class_shares(found$group, found$segments$doc, length(corpus$words), found$k)
            found
        },

        .form = function(counts, checkpoint) {
            o <- self$options
            if (o$method == "double") {
                found <- .nl_double_reinert(counts, o$classes, o$minWords, o$minWords2, o$minMembers, checkpoint)
                return(if (!is.null(found)) list(group = found$group))
            }
            tree <- .nl_reinert(counts, o$classes, o$minWords, o$minMembers, checkpoint)
            if (is.null(tree))
                return(NULL)
            # The same with longer segments: how much the classes depend on that choice.
            # ES: Lo mismo con segmentos más largos: cuánto dependen las clases de esa decisión.
            other <- .nl_reinert(counts, o$classes, ceiling(1.5 * o$minWords), o$minMembers, checkpoint)
            list(group = as.integer(tree$group), merge = unname(tree$merge), height = tree$height,
                 agreement = if (!is.null(other)) .nl_agreement(tree$group, other$group))
        },

        .fillClasses = function(lang, corpus, found) {
            txt <- function(key) .nl_text(lang, "worlds", key)
            o <- self$options
            res <- self$results
            .nl_fill_rows(res$classTable, found$sizes)
            missing <- sum(is.na(found$group))
            if (missing > 0)
                res$classTable$setNote("left", sprintf(txt("left_out"), missing, length(found$group)))
            if (corpus$docs$empty > 0)
                res$classTable$setNote("empty", .nl_plural(sprintf(.nl_text(lang, "compare", "empty"), corpus$docs$empty)))
            place <- stats::ave(found$words$class, found$words$class, FUN = seq_along)
            shown <- found$words[place <= o$topWords, ]
            .nl_fill_rows(res$words, shown)
            res$words$setNote("chi2", txt("chi2_note"))
            res$classTable$setNote("pooled", .nl_text(lang, "corpus", "pooled_note"))
            if (isTRUE(o$plotTree)) {
                res$treePlot$setSize(640, 40 + 92 * found$k)
                first <- vapply(seq_len(found$k), function(class)
                    paste(utils::head(found$words$term[found$words$class == class], min(12, o$topWords)), collapse = ", "), "")
                res$treePlot$setState(list(
                    names = sprintf(txt("class_percent"), found$sizes$class, found$sizes$percent), words = first, merge = found$merge,
                    height = found$height))
            }
            if (isTRUE(o$showFragments)) {
                typical <- .nl_class_fragments(found$counts, found$group, found$people, found$words, o$topFragments)
                .nl_fill_rows(res$fragments, data.frame(
                    class = typical$class, person = corpus$names[found$segments$doc[typical$segment]],
                    fragment = .nl_said(found$segments$text[typical$segment]), stringsAsFactors = FALSE))
                res$fragments$setNote("said", txt("fragments_note"))
            }
            c(sprintf(txt("key_size"), length(corpus$words), length(found$group), found$k),
              vapply(which(nzchar(private$.firstWords(found))), function(class) sprintf(
                  txt("key_class"), class, found$sizes$percent[class], private$.firstWords(found)[class]), ""))
        },

        .firstWords = function(found, most = 5) vapply(seq_len(found$k), function(class)
            paste(utils::head(found$words$term[found$words$class == class], most), collapse = ", "), ""),

        # ---------------------------------------------------------------------
        # How much each text is of each class.
        # ES: Cuánto de cada texto es de cada clase.
        # ---------------------------------------------------------------------
        .fillPeople = function(lang, corpus, found) {
            txt <- function(key) .nl_text(lang, "worlds", key)
            o <- self$options
            res <- self$results
            n <- length(corpus$words)
            values <- data.frame(person = corpus$names, segments = tabulate(found$segments$doc, n), stringsAsFactors = FALSE)
            for (class in seq_len(found$k))
                values[[paste0("class_", class)]] <- 100 * found$shares[, class]
            values$main <- .nl_main_class(found$shares)
            for (class in setdiff(seq_len(o$classes), seq_len(found$k)))
                res$people$getColumn(paste0("class_", class))$setVisible(FALSE)
            .nl_fill_rows(res$people, utils::head(values, o$topPeople))
            if (anyNA(values$main[!is.na(found$shares[, 1])]))
                res$people$setNote("tie", txt("main_tie"))
            if (n > o$topPeople)
                res$people$setNote("some", sprintf(txt("some_people"), o$topPeople, n))
            if (isTRUE(o$plotPeople)) {
                state <- .nl_shares_state(100 * found$shares, corpus$names, private$.levelOf(corpus), found$sizes$percent,
                                          sprintf(txt("class"), seq_len(found$k)),
                                          list(each = txt("percent_of_text"), mean = txt("mean_percent"), all = txt("all_texts")))
                res$peoplePlot$setSize(640, .nl_shares_height(state))
                res$peoplePlot$setState(state)
            }
        },

        # The group or the moment of each document, or NULL.
        # ES: El grupo o el momento de cada documento, o NULL.
        .levelOf = function(corpus) {
            o <- self$options
            if (private$.within())
                return(factor(corpus$docs$moment, .nl_moment_order(corpus$docs$moment[nzchar(corpus$docs$moment)])))
            if (is.null(o$group) || is.null(corpus$input$rows))
                return(NULL)
            .nl_doc_groups(self$data[[o$group]], corpus$input$rows, length(corpus$words))$group
        },

        # ---------------------------------------------------------------------
        # Whether a class takes more room in one group, or in one moment of the same people.
        # Output: NULL when there is nothing to compare, or list(test, levels, people, notices).
        # ES: Si una clase ocupa más sitio en un grupo, o en un momento de las mismas personas.
        # ---------------------------------------------------------------------
        .fillGroups = function(lang, corpus, found) {
            txt <- function(key) .nl_text(lang, "worlds", key)
            o <- self$options
            table <- self$results$groups
            within <- private$.within()
            level <- private$.levelOf(corpus)
            nothing <- function(notice = NULL) {
                table$setVisible(FALSE)
                list(notices = notice)
            }
            if (!isTRUE(o$showGroups))
                return(nothing())
            if (is.null(level))
                return(nothing(if (!is.null(o$group)) .nl_text(lang, "textdesc", "group_needs_id")))
            all <- levels(level)
            shares <- found$shares
            people <- corpus$people
            if (!within) {
                # Each person counts once, with all their interviews together.
                # ES: Cada persona cuenta una vez, con todas sus entrevistas juntas.
                shares <- .nl_class_shares(found$group, found$people, max(people), found$k)
                level <- level[match(seq_len(max(people)), people)]
                people <- seq_len(max(people))
            }
            keep <- !is.na(level) & !is.na(shares[, 1])
            if (within)
                keep <- keep & stats::ave(as.numeric(keep), people, FUN = sum) > 1
            few <- names(which(table(level[keep]) < 2))
            keep <- keep & !level %in% few
            if (within)
                keep <- keep & stats::ave(as.numeric(keep), people, FUN = sum) > 1
            kept <- droplevels(level[keep])
            if (nlevels(kept) < 2)
                return(nothing(if (length(all) > 1) txt("no_comparison")))
            test <- .nl_class_test(shares[keep, , drop = FALSE], kept, people[keep], within, o$shuffles, o$seed)
            values <- data.frame(class = seq_len(found$k), p = test$p, adjusted = test$adjusted)
            for (i in seq_along(levels(kept)))
                values[[paste0("level_", match(levels(kept)[i], private$.levels(lang)))]] <- 100 * test$mean[, i]
            # With two sides, how much the second takes more than the first, and between which values it may be.
            # ES: Con dos lados, cuánto más ocupa en el segundo que en el primero, y entre qué valores puede estar.
            if (nlevels(kept) == 2) {
                gap <- .nl_class_difference(shares[keep, , drop = FALSE], kept, people[keep], within)
                values <- cbind(values, 100 * gap)
                table$setNote("difference", sprintf(txt("difference_note"), levels(kept)[2], levels(kept)[1]))
            } else
                for (name in c("difference", "lower", "upper"))
                    table$getColumn(name)$setVisible(FALSE)
            .nl_fill_rows(table, values)
            table$setNote("test", sprintf(.nl_text(lang, "compare", paste0(if (within) "test_moments" else "test_groups",
                                                                            if (test$exact) "_exact" else "")),
                                          test$arrangements - !test$exact))
            table$setNote("mean", txt("mean_note"))
            list(test = test, levels = table(kept), within = within, people = length(unique(people[keep])),
                 notices = if (length(few) > 0) sprintf(.nl_text(lang, "compare", "small_group"), .nl_enumerate(few, lang)))
        },

        # What these texts do not allow, or what makes the classes suspicious.
        # ES: Lo que estos textos no permiten, o lo que hace dudar de las clases.
        .warnings = function(lang, corpus, found) {
            txt <- function(key, ...) sprintf(.nl_text(lang, "worlds", key), ...)
            unbalanced <- .nl_unbalanced(found$sizes, quanteda::ntoken(found$counts), tabulate(found$segments$doc))
            c(if (found$k < self$options$classes) txt("fewer", found$k, self$options$classes),
              if (length(found$group) < 100) txt("few_segments", length(found$group)),
              if (any(found$sizes$share >= 50) && length(unique(corpus$people)) > 1) .nl_dominated(lang, sprintf(.nl_text(lang, "worlds", "class"), which(found$sizes$share >= 50))),
              if (!is.null(unbalanced)) paste(
                  txt("unbalanced", unbalanced$class, unbalanced$percent),
                  switch(unbalanced$cause,
                         short = txt("cause_short", unbalanced$per_text, unbalanced$value),
                         person = txt("cause_person", .nl_enumerate(unbalanced$classes, lang)),
                         other = txt("cause_other", .nl_enumerate(unbalanced$classes, lang)))))
        },

        # ---------------------------------------------------------------------
        # The columns of the data set, aligned on jamovi's own row numbers.
        # ES: Las columnas de los datos, alineadas con los números de fila de jamovi.
        # ---------------------------------------------------------------------
        .wanted = function() Filter(function(name) isTRUE(self$results[[name]]$enabled), c("mainOV", "sharesOV")),
        .unsaved = function(lang, corpus) if (length(private$.wanted()) > 0 && is.null(corpus$input$rows)) .nl_text(lang, "corpus", "save_id"),
        .saveColumns = function(lang, corpus, found) {
            txt <- function(key) .nl_text(lang, "worlds", key)
            input <- corpus$input
            if (is.null(input$rows))
                return()
            named <- ifelse(nzchar(input$columns), input$columns, .nl_text(lang, "textdesc", "words_unmarked"))
            for (name in private$.wanted()) {
                output <- self$results[[name]]
                if (!output$isNotFilled())
                    next
                values <- if (name == "mainOV") matrix(.nl_main_class(found$shares)) else 100 * found$shares
                titles <- if (name == "mainOV") txt("main_class") else sprintf(txt("class"), seq_len(found$k))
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

        .fillReading = function(lang, corpus, found, compared) {
            if (!isTRUE(self$options$showInterpretation))
                return()
            say <- .nl_say(lang)
            o <- self$options
            persons <- .nl_person_names(corpus, corpus$names)
            first <- private$.firstWords(found, 3)
            # What a plot shows goes under it; without the plot, in the interpretation of its block.
            # ES: Lo que muestra un gráfico va debajo de él; sin el gráfico, en la interpretación de su bloque.
            tree <- .nl_read_tree(say, lang, found)
            shares <- .nl_read_shares_plot(say, found$shares, tabulate(found$segments$doc, length(corpus$words)), corpus$names, first)
            if (isTRUE(o$plotTree))
                .nl_set_text(self$results$treePlotReading, tree)
            if (isTRUE(o$plotPeople))
                .nl_set_text(self$results$peoplePlotReading, shares)
            .nl_set_text(self$results$classReading, .nl_read_classes(
                say, lang, found, persons[match(seq_len(max(corpus$people)), corpus$people)], o$minWords, if (!isTRUE(o$plotTree)) tree))
            .nl_set_text(self$results$peopleReading, .nl_read_class_people(
                say, first, compared, if (!isTRUE(o$plotPeople)) shares))
        },

        .fillReport = function(lang, corpus, found, compared, findings) {
            o <- self$options
            say <- .nl_say(lang)
            first <- private$.firstWords(found, 3)
            .nl_write(self$results$keySummary, .nl_guide_md(items = findings))
            .nl_close(self$results, say,
                .nl_conclude_worlds(say, lang, found, first, length(unique(corpus$people)), compared),
                .nl_report_worlds(say, found, first, compared),
                .nl_method(say, lang, o, corpus, .nl_method_worlds(say, o, compared)))
            .nl_show_choices(self$results, lang, .nl_worlds_choices(o, corpus, lang))
            .nl_write(self$results$reproducibility, .nl_versions(o, lang))
            self$results$reproducibilityCode$setContent(private$.code())
        },

        .code = function() {
            o <- self$options
            classify <- function(words) sprintf(
                "rainette::rainette(\n  counts, k = %d, min_segment_size = %d,\n  doc_id = \"segment_source\", min_split_members = %d)",
                o$classes, words, o$minMembers)
            paste(c(
                .nl_corpus_code(o), "people <- NarrativeLab:::.nl_people(docs)",
                sprintf("segments <- NarrativeLab:::.nl_segments(docs$text, size = %d)", o$segmentSize),
                sprintf("counts <- NarrativeLab:::.nl_segment_counts(\n  segments, stop_words, remove_numbers = %s, min_segments = %d)",
                        isTRUE(o$removeNumbers), o$minSegments),
                if (o$method == "simple") c(paste("tree <-", classify(o$minWords)), "class <- rainette::cutree_rainette(tree)")
                else c(paste("one <-", classify(o$minWords)), paste("two <-", classify(o$minWords2)),
                       sprintf("both <- rainette::rainette2(one, two, max_k = %d, min_members = %d)", o$classes, o$minMembers),
                       "class <- rainette::cutree_rainette2(both, k = max(both$k))"),
                "NarrativeLab:::.nl_class_sizes(class, people[segments$doc])",
                "NarrativeLab:::.nl_class_words(counts, class, people[segments$doc])",
                "shares <- NarrativeLab:::.nl_class_shares(\n  class, segments$doc, length(docs$text))"), collapse = "\n")
        },

        .plotTree = function(image, ggtheme, theme, ...) {
            if (is.null(image$state)) return(FALSE)
            .nl_safe_plot(self, .nl_plot_tree(image$state, ggtheme, theme))
        },
        .plotPeople = function(image, ggtheme, theme, ...) {
            if (is.null(image$state)) return(FALSE)
            .nl_safe_plot(self, .nl_plot_shares(image$state, ggtheme, theme))
        }
    )
)
