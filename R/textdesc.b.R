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
# Text Description analysis.
# ES: Análisis de Descripción de los textos.
#
# How these texts are: their size, the words and groups of words they use, how varied their
# vocabulary is and how easy they are to read; by person, interview or group. It describes
# and never tests: comparing groups or moments is the work of other analyses.
#
# ES: Cómo son estos textos: su tamaño, las palabras y grupos de palabras que usan, lo variado
# de su vocabulario y lo fácil que es leerlos; por persona, entrevista o grupo. Describe y
# nunca prueba: comparar grupos o momentos es tarea de otros análisis.
#
# Workflow
# 1. Lay out the tables from the options and the box
# 2. Read and prepare the corpus (R/corpus-input.R), and the group of each document
# 3. Count the words (R/frequencies.R)
# 4. Measure the vocabulary and the readability (R/measures.R)
# 5. Save the columns
# 6. Interpret the results (R/interpret.R)
# 7. Write the report text and the reproducibility record
#
# ES: Flujo: disponer las tablas; leer y preparar el corpus y el grupo de cada documento;
# contar las palabras; medir el vocabulario y la legibilidad; guardar las columnas;
# interpretar los resultados; y escribir el texto del informe y el registro de reproducibilidad.
# -----------------------------------------------------------------------------
textdescClass <- if (requireNamespace("jmvcore", quietly = TRUE)) R6::R6Class(
    "textdescClass",
    inherit = textdescBase,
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
            lang <- .nl_lang(self$options)
            box <- self$options$source == "box"
            if (.nl_has_texts(self$options)) {
                private$.layOutInterviews(lang)
                private$.layOutTables(lang)
                self$results$start$setVisible(FALSE)
            } else {
                .nl_set_text(self$results$start, .nl_text(lang, "corpus", if (box) "choose_box" else "choose"))
                # Sections with nothing to say yet: R only hides, it never shows what an
                # option hides (docs/DESIGN.md).
                # ES: Secciones que aún no tienen nada que decir: R solo oculta, nunca
                # muestra lo que oculta una opción.
                for (name in c("guideCorpus", "guideTerms", "guideMeasures", "interviews", "speakers", "keySummary",
                               "choicesGuide", "corpusReading", "terms", "termsPlot", "zipfPlot", "termsReading",
                               "measuresReading", "measures", "documents", "documentsEase", "docsPlot", "changePlot",
                               "termsPlotReading", "zipfPlotReading", "docsPlotReading", "changePlotReading", "conclusion", "method",
                               "reproducibility", "reproducibilityCode"))
                    self$results[[name]]$setVisible(FALSE)
            }
            private$.fillGuides(lang)
        },

        .run = function() {
            if (!.nl_has_texts(self$options))
                return()
            o <- self$options
            lang <- .nl_lang(o)
            corpus <- .nl_prepare_corpus(o, self$data, lang, private$.readBox(lang))
            corpus$group <- private$.groupOf(lang, corpus)
            corpus$notices <- c(corpus$notices, corpus$group$notices)
            private$.fillInterviews(corpus)
            private$.fillCorpus(corpus, .nl_text(lang, "textdesc", "note_sd"))
            private$.checkpoint()
            corpus$terms <- private$.fillTerms(lang, corpus)
            private$.checkpoint()
            corpus$measures <- .nl_measures(corpus$docs$text, corpus$toks, o$language, o$window)
            private$.fillMeasures(lang, corpus)
            corpus$notices <- c(corpus$notices, private$.drawMeasure(lang, corpus))
            saving <- private$.saveColumns(lang, corpus)
            .nl_insert_notices(self$results, o, c(corpus$notices, saving))
            private$.fillInterpretation(lang, corpus)
            private$.fillReport(lang, corpus)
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
        # The tables of the box: their rows depend only on the options, so they are laid out
        # here and keep their shape while the analysis runs.
        # ES: Las tablas de la caja: sus filas dependen solo de las opciones, así que se
        # disponen aquí y conservan su forma mientras corre el análisis.
        # ---------------------------------------------------------------------
        .layOutInterviews = function(lang) {
            if (self$options$source != "box")
                return()
            box <- private$.readBox(lang)
            for (i in seq_len(nrow(box$interviews)))
                self$results$interviews$addRow(i, values = list(
                    person = box$interviews$code[i], moment = box$interviews$moment[i],
                    phase = box$interviews$phase[i]))
            for (name in c("moment", "phase"))
                self$results$interviews$getColumn(name)$setVisible(any(nzchar(box$interviews[[name]])))
            for (i in seq_len(nrow(box$speakers)))
                self$results$speakers$addRow(i, values = list(
                    label = box$speakers$label[i],
                    role = .nl_text(lang, "corpus", paste0("read_as_", box$speakers$role[i]))))
            if (nrow(box$speakers) == 0)
                self$results$speakers$setVisible(FALSE)
        },

        .fillInterviews = function(corpus) {
            box <- corpus$input$box
            if (is.null(box))
                return()
            count <- function(x) unname(quanteda::ntoken(.nl_tokens(x, self$options$removeNumbers)))
            asked <- count(box$interviews$asked)
            said <- count(box$interviews$said)
            for (i in seq_len(nrow(box$interviews)))
                self$results$interviews$setRow(rowNo = i, values = list(
                    askedTurns = box$interviews$asked_turns[i], askedWords = asked[i],
                    saidTurns = box$interviews$said_turns[i], saidWords = said[i]))
            for (i in seq_len(nrow(box$speakers)))
                self$results$speakers$setRow(rowNo = i, values = list(turns = box$speakers$turns[i]))
        },

        # ---------------------------------------------------------------------
        # The other tables: the words asked for, one row per measure (and group), and one per
        # document of the box.
        # ES: Las demás tablas: las palabras pedidas, una fila por medida (y grupo), y una por
        # documento de la caja.
        # ---------------------------------------------------------------------
        .layOutTables = function(lang) {
            o <- self$options
            txt <- function(key) .nl_text(lang, "textdesc", key)
            groups <- private$.groupLevels()
            terms <- self$results$terms
            for (g in seq_along(groups))
                terms$addColumn(name = paste0("rate_", g), title = groups[g], superTitle = txt("rate_in"), type = "number")
            .nl_lay_rows(terms, o$topTerms)
            table <- self$results$measures
            if (is.null(groups))
                table$getColumn("group")$setVisible(FALSE)
            for (measure in private$.measuresShown())
                for (group in if (is.null(groups)) "" else groups)
                    table$addRow(rowKey = paste(measure, group), values = list(
                        measure = txt(paste0("m_", measure)), group = group))
            box <- private$.readBox(lang)
            if (is.null(box) || !isTRUE(o$perDoc))
                return()
            docs <- .nl_interview_documents(box$interviews, o$unit, isTRUE(o$dropInterviewer))
            for (table in list(self$results$documents, self$results$documentsEase)) {
                for (i in seq_along(docs$text))
                    table$addRow(rowKey = i, values = list(person = docs$person[i], moment = docs$moment[i]))
                table$getColumn("moment")$setVisible(any(nzchar(docs$moment)))
            }
        },

        .measuresShown = function() c(
            if (isTRUE(self$options$showVocab)) c("types", "ttr", "mattr", "mtld", "entropy"),
            if (isTRUE(self$options$showReading)) c("sentence_length", "readability")),

        # The groups, known from the header of the data before any calculation.
        # ES: Los grupos, que se conocen por la cabecera de los datos antes de calcular.
        .groupLevels = function() {
            o <- self$options
            if (is.null(o$group) || (o$source == "box" && is.null(o$docId)))
                return(NULL)
            levels(as.factor(self$data[[o$group]]))
        },

        # The group of each document: factor or NULL, with the notices.
        # ES: El grupo de cada documento, con los avisos.
        .groupOf = function(lang, corpus) {
            txt <- function(key) .nl_text(lang, "textdesc", key)
            o <- self$options
            if (is.null(o$group))
                return(list())
            if (is.null(corpus$input$rows))
                return(list(notices = txt("group_needs_id")))
            found <- .nl_doc_groups(self$data[[o$group]], corpus$input$rows, length(corpus$words))
            all <- private$.groupLevels()
            list(group = factor(as.character(found$group), all), notices = c(
                if (found$mixed > 0) sprintf(txt("group_mixed"), found$mixed),
                if (anyNA(found$group)) sprintf(txt("group_none"), sum(is.na(found$group)))))
        },

        .fillCorpus = function(corpus, note) {
            w <- corpus$words
            kept <- .nl_drop_stop(corpus$toks, corpus$stop_words)
            self$results$corpus$setRow(rowNo = 1, values = list(
                docs = length(w), empty = corpus$docs$empty, words = sum(w), types = length(quanteda::types(corpus$toks)),
                kept = sum(quanteda::ntoken(kept)), keptTypes = length(quanteda::types(kept))))
            self$results$length$setRow(rowNo = 1, values = list(
                mean = mean(w), median = stats::median(w), sd = if (length(w) > 1) stats::sd(w) else "",
                min = min(w), max = max(w)))
            self$results$length$setNote("sd", note)
        },

        # ---------------------------------------------------------------------
        # The words, or groups of words, and their two plots.
        # ES: Las palabras, o grupos de palabras, y sus dos gráficos.
        # ---------------------------------------------------------------------
        .fillTerms = function(lang, corpus) {
            txt <- function(key) .nl_text(lang, "textdesc", key)
            o <- self$options
            group <- corpus$group$group
            found <- .nl_frequencies(.nl_ngrams(corpus$padded, o$ngram, corpus$stop_words), corpus$words, corpus$people,
                                     group, min_count = o$minCount, top = o$topTerms)
            table <- self$results$terms
            table$setNote("pooled", .nl_text(lang, "corpus", "pooled_note"))
            .nl_fill_rows(table, found)
            if (nrow(found) < o$topTerms)
                table$setNote("few", sprintf(txt("few_terms"), nrow(found), o$minCount))
            if (nrow(found) > 0 && isTRUE(o$plotTerms)) {
                # More than 25 names do not fit in the height of the plot.
                # ES: Más de 25 nombres no caben en la altura del gráfico.
                shown <- utils::head(found, 25)
                panels <- if (is.null(group)) "" else levels(group)
                bars <- do.call(rbind, lapply(seq_along(panels), function(g) data.frame(
                    place = seq_len(nrow(shown)),
                    rate = if (is.null(group)) shown$rate else shown[[paste0("rate_", g)]],
                    panel = factor(panels[g], panels))))
                self$results$termsPlot$setState(list(
                    terms = shown$term, bars = bars[!is.na(bars$rate), ], labels = list(rate = txt("axis_rate"))))
            }
            if (isTRUE(o$plotZipf))
                self$results$zipfPlot$setState(list(
                    curve = .nl_rank_frequency(corpus$toks),
                    labels = list(rank = txt("axis_rank"), count = txt("axis_count"), law = txt("zipf_law"))))
            found
        },

        # ---------------------------------------------------------------------
        # The measures: their distribution, by group if there is one, and the value of each
        # document of the box.
        # ES: Las medidas: su distribución, por grupo si lo hay, y el valor de cada documento
        # de la caja.
        # ---------------------------------------------------------------------
        .fillMeasures = function(lang, corpus) {
            o <- self$options
            txt <- function(key) .nl_text(lang, "textdesc", key)
            values <- corpus$measures
            group <- corpus$group$group
            levels <- private$.groupLevels()
            table <- self$results$measures
            for (measure in private$.measuresShown())
                for (g in if (is.null(levels)) "" else levels) {
                    x <- values[[measure]][if (is.null(levels)) TRUE else group %in% g]
                    x <- x[!is.na(x)]
                    n <- length(x)
                    table$setRow(rowKey = paste(measure, g), values = .nl_blank(list(
                        docs = n, mean = if (n > 0) mean(x) else NA, median = if (n > 0) stats::median(x) else NA,
                        sd = if (n > 1) stats::sd(x) else NA, min = if (n > 0) min(x) else NA,
                        max = if (n > 0) max(x) else NA)))
                }
            short <- c(if (any(corpus$words < o$window)) sprintf(txt("short_mattr"), sum(corpus$words < o$window), o$window),
                       if (any(corpus$words < 100)) c(sprintf(txt("short_mtld"), sum(corpus$words < 100)), sprintf(txt("short_ttr"), sum(corpus$words < 100))))
            # What each abbreviation means, also when the helps are hidden.
            # ES: Qué significa cada sigla, también con las ayudas ocultas.
            if (isTRUE(o$showVocab)) {
                for (measure in c("ttr", "mattr", "mtld", "entropy"))
                    table$setNote(measure, if (measure == "mattr") sprintf(txt("note_mattr"), o$window) else txt(paste0("note_", measure)))
                for (measure in c("mattr", "mtld", "entropy"))
                    self$results$documents$setNote(measure, if (measure == "mattr") sprintf(txt("note_mattr"), o$window) else txt(paste0("note_", measure)))
                for (k in seq_along(short))
                    table$setNote(paste0("short", k), .nl_plural(short[k]))
            }
            if (isTRUE(o$showReading)) {
                table$setNote("formula", txt(paste0("formula_", o$language)))
                self$results$documentsEase$setNote("formula", txt(paste0("formula_", o$language)))
            }
            table$setNote("sd", txt("note_sd"))
            if (o$source == "box" && isTRUE(o$perDoc)) {
                shown <- values
                shown$moment <- corpus$docs$moment
                shown$person <- corpus$docs$person
                .nl_fill_rows(self$results$documents, shown)
                .nl_fill_rows(self$results$documentsEase, shown)
            }
        },

        # The two plots of the chosen measure. A plot with nothing to draw is hidden, and the
        # notice that is returned says why.
        # ES: Los dos gráficos de la medida elegida. Un gráfico sin nada que dibujar se oculta, y
        # el aviso que se devuelve dice por qué.
        .drawMeasure = function(lang, corpus) {
            o <- self$options
            txt <- function(key) .nl_text(lang, "textdesc", key)
            value <- corpus$measures[[o$measure]]
            title <- txt(paste0("m_", o$measure))
            here <- !is.na(value)
            notices <- NULL
            if (isTRUE(o$plotDocs)) {
                group <- corpus$group$group
                if (!is.null(group))
                    here <- here & !is.na(group)
                else
                    group <- factor(rep("", length(value)))
                d <- data.frame(name = .nl_doc_names(corpus$input, self$data, lang), value = value, group = group)[here, ]
                if (nrow(d) > 0) {
                    d$group <- droplevels(d$group)
                    # Up to 30 documents each one can be named; above that, only their distribution.
                    # ES: Hasta 30 documentos se puede nombrar cada uno; más allá, su distribución.
                    named <- nrow(d) <= 30
                    if (!named)
                        d$name <- NULL
                    self$results$docsPlot$setState(list(named = named, values = d, labels = list(measure = title, group = o$group)))
                } else {
                    self$results$docsPlot$setVisible(FALSE)
                    notices <- sprintf(txt("no_docs_plot"), title)
                }
            }
            if (isTRUE(o$plotChange)) {
                moments <- .nl_moment_order(corpus$docs$moment)
                here <- !is.na(value) & !is.na(corpus$docs$person)
                d <- data.frame(person = corpus$docs$person, place = match(corpus$docs$moment, moments), value = value)[here, ]
                if (length(unique(d$place)) < 2) {
                    self$results$changePlot$setVisible(FALSE)
                    notices <- c(notices, txt("no_change_plot"))
                } else
                    self$results$changePlot$setState(list(
                        moments = ifelse(nzchar(moments), moments, txt("words_unmarked")), values = d,
                        labels = list(moment = txt("axis_moment"), measure = title, median = txt("thick_line"))))
            }
            notices
        },

        # ---------------------------------------------------------------------
        # The columns of the data set, aligned on jamovi's own row numbers: one per measure, or
        # one per interview of each person (R/corpus-input.R). Returns the notice, if any.
        # ES: Las columnas de los datos, alineadas con los números de fila de jamovi: una por
        # medida, o una por entrevista de cada persona. Devuelve el aviso, si lo hay.
        # ---------------------------------------------------------------------
        .saveColumns = function(lang, corpus) {
            txt <- function(key) .nl_text(lang, "textdesc", key)
            input <- corpus$input
            outputs <- c(words = "wordsOV", mattr = "mattrOV", mtld = "mtldOV", entropy = "entropyOV", readability = "readingOV")
            wanted <- Filter(function(name) isTRUE(self$results[[name]]$enabled), outputs)
            if (length(wanted) > 0 && is.null(input$rows))
                return(.nl_text(lang, "corpus", "save_id"))
            named <- ifelse(nzchar(input$columns), input$columns, txt("words_unmarked"))
            for (measure in names(wanted)) {
                output <- self$results[[wanted[[measure]]]]
                if (!output$isNotFilled())
                    next
                title <- txt(paste0("save_", measure))
                titles <- if (length(named) == 1) title else sprintf(txt("save_of"), title, named)
                n <- length(titles)
                output$set(as.list(seq_len(n)), titles, rep(txt(paste0("m_", measure)), n), rep("continuous", n))
                output$setRowNums(rownames(self$data))
                for (i in seq_len(n))
                    output$setValues(index = i, .nl_to_rows(corpus$measures[[measure]], input$rows[[i]]))
            }
            NULL
        },

        # ---------------------------------------------------------------------
        # What these results mean, block by block (R/interpret.R).
        # ES: Qué significan estos resultados, bloque a bloque (R/interpret.R).
        # ---------------------------------------------------------------------
        .fillInterpretation = function(lang, corpus) {
            o <- self$options
            res <- self$results
            if (!isTRUE(o$showInterpretation))
                return()
            say <- .nl_say(lang)
            names <- .nl_doc_names(corpus$input, self$data, lang)
            persons <- .nl_person_names(corpus, names)
            kept <- if (isTRUE(o$removeStop))
                quanteda::colSums(quanteda::dfm(.nl_drop_stop(corpus$toks, corpus$stop_words), tolower = FALSE))
            box <- corpus$input$box$interviews
            count <- function(x) unname(quanteda::ntoken(.nl_tokens(x, o$removeNumbers)))
            .nl_set_text(res$corpusReading, .nl_read_size(
                say, lang, corpus$words, corpus$people, names, persons, kept,
                if (!is.null(box)) count(box$asked), if (!is.null(box)) count(box$said), box$code))
            .nl_set_text(res$termsReading, .nl_read_terms(
                say, lang, corpus$terms, length(unique(corpus$people)), levels(corpus$group$group)))
            .nl_set_text(res$measuresReading, .nl_read_measures(
                say, corpus$measures, names, corpus$people, corpus$docs$moment, corpus$group$group, o$window,
                private$.levelOf(lang), private$.measureTitles(lang), isTRUE(o$showVocab), isTRUE(o$showReading)))
            private$.readPlots(lang, corpus, names)
        },

        # What each plot shows. A plot that was hidden has nothing to read.
        # ES: Lo que muestra cada gráfico. Un gráfico oculto no tiene nada que leer.
        .readPlots = function(lang, corpus, names) {
            o <- self$options
            res <- self$results
            say <- .nl_say(lang)
            title <- .nl_text(lang, "textdesc", paste0("m_", o$measure))
            digits <- c(words = "%.0f", types = "%.0f", readability = "%.0f", mtld = "%.0f", sentence_length = "%.1f")[o$measure]
            if (is.na(digits))
                digits <- "%.2f"
            value <- corpus$measures[[o$measure]]
            if (isTRUE(o$plotTerms))
                .nl_set_text(res$termsPlotReading, .nl_read_terms_plot(say, lang, utils::head(corpus$terms, 25), levels(corpus$group$group)))
            if (isTRUE(o$plotZipf))
                .nl_set_text(res$zipfPlotReading, .nl_read_zipf_plot(say, corpus$toks))
            if (isTRUE(o$plotDocs)) {
                group <- corpus$group$group
                values <- data.frame(name = names, value = value, group = if (is.null(group)) factor("") else group)
                values <- droplevels(values[!is.na(values$value) & !is.na(values$group), ])
                .nl_set_text(res$docsPlotReading, if (nrow(values) > 0) .nl_read_documents_plot(say, lang, title, digits, values))
            }
            if (isTRUE(o$plotChange)) {
                moments <- .nl_moment_order(corpus$docs$moment)
                values <- data.frame(person = corpus$docs$person, place = match(corpus$docs$moment, moments), value = value)
                values <- values[!is.na(value) & !is.na(corpus$docs$person), ]
                named <- ifelse(nzchar(moments), moments, .nl_text(lang, "textdesc", "words_unmarked"))
                .nl_set_text(res$changePlotReading, if (length(unique(values$place)) > 1) .nl_read_change_plot(say, title, digits, values, named))
            }
        },

        # The words for a value of readability, on the scale of its language.
        # ES: Las palabras para un valor de legibilidad, en la escala de su idioma.
        .levelOf = function(lang) function(value) .nl_text(
            lang, "textdesc", paste0("level_", self$options$language, "_", .nl_reading_level(value, self$options$language))),

        .measureTitles = function(lang) list(
            mattr = .nl_text(lang, "textdesc", "save_mattr"), readability = .nl_text(lang, "textdesc", "m_readability")),

        .fillReport = function(lang, corpus) {
            o <- self$options
            txt <- function(key) .nl_text(lang, "textdesc", key)
            say <- .nl_say(lang)
            res <- self$results
            w <- corpus$words
            terms <- corpus$terms
            level <- private$.levelOf(lang)
            reading <- stats::median(corpus$measures$readability, na.rm = TRUE)
            findings <- c(
                sprintf(txt("key_size"), length(w), sum(w), length(quanteda::types(corpus$toks))),
                if (corpus$docs$empty > 0) sprintf(txt("key_empty"), corpus$docs$empty),
                if (any(w < 10)) sprintf(txt("key_short"), sum(w < 10)),
                if (nrow(terms) > 0) sprintf(txt("key_terms"), paste(utils::head(terms$term, 5), collapse = ", ")),
                if (isTRUE(o$showReading) && !is.na(reading)) sprintf(txt("key_reading"), reading, level(reading)))
            .nl_write(res$keySummary, .nl_guide_md(items = findings))
            vocab <- isTRUE(o$showVocab)
            reading_too <- isTRUE(o$showReading)
            .nl_close(res, say,
                .nl_conclude_corpus(say, lang, corpus$measures, corpus$people, terms, level, vocab, reading_too),
                .nl_report_corpus(say, corpus$measures, corpus$people, o$window, o$language, level, vocab, reading_too),
                .nl_method(say, lang, o, corpus, .nl_method_corpus(say, o, levels(corpus$group$group))))
            .nl_show_choices(res, lang, .nl_textdesc_choices(o, corpus, lang))
            .nl_write(res$reproducibility, .nl_versions(o, lang))
            res$reproducibilityCode$setContent(private$.code())
        },

        .fillGuides = function(lang) {
            o <- self$options
            .nl_show_guides(self$results, lang, "textdesc", list(
                guideCorpus = c("guide_title", if (o$source == "box") "guide_box", "guide_docs", "guide_words", "guide_kept",
                                "guide_length", "guide_once", "guide_corpus_matter"),
                guideTerms = c("guide_terms_title", "guide_rate", "guide_people", if (isTRUE(o$plotTerms)) "guide_terms_plot",
                               if (isTRUE(o$plotZipf)) "guide_zipf",
                               "guide_mistake", "guide_terms_matter", "guide_terms_report"),
                guideMeasures = c("guide_measures_title",
                    if (isTRUE(o$showVocab)) c("guide_ttr", "guide_mattr", "guide_mtld", "guide_entropy", "guide_which"),
                    if (isTRUE(o$showReading)) c(paste0("guide_reading_", o$language), "guide_transcript"),
                    if (isTRUE(o$plotDocs)) "guide_docs_plot", if (isTRUE(o$plotChange)) "guide_change_plot",
                    "guide_measures_report")))
        },

        .code = function() {
            o <- self$options
            paste(c(
                .nl_corpus_code(o),
                "kept <- quanteda::tokens_remove(words, stop_words, valuetype = \"fixed\")",
                "c(documents = length(n_words), words = sum(n_words),",
                "  distinct = length(quanteda::types(words)), kept = sum(quanteda::ntoken(kept)),",
                "  distinct_kept = length(quanteda::types(kept)))",
                "summary(n_words)",
                .nl_padded_code(o),
                sprintf("terms <- NarrativeLab:::.nl_ngrams(padded, size = %s, stop_words)", o$ngram),
                sprintf("NarrativeLab:::.nl_frequencies(\n  terms, n_words, people, min_count = %d, top = %d)", o$minCount, o$topTerms),
                sprintf("NarrativeLab:::.nl_measures(docs$text, words, %s, window = %d)", .nl_quote(o$language), o$window)),
                collapse = "\n")
        },

        .plotTerms = function(image, ggtheme, theme, ...) {
            if (is.null(image$state)) return(FALSE)
            .nl_safe_plot(self, .nl_plot_terms(image$state, ggtheme, theme))
        },
        .plotZipf = function(image, ggtheme, theme, ...) {
            if (is.null(image$state)) return(FALSE)
            .nl_safe_plot(self, .nl_plot_zipf(image$state, ggtheme, theme))
        },
        .plotDocuments = function(image, ggtheme, theme, ...) {
            if (is.null(image$state)) return(FALSE)
            .nl_safe_plot(self, .nl_plot_documents(image$state, ggtheme, theme))
        },
        .plotChange = function(image, ggtheme, theme, ...) {
            if (is.null(image$state)) return(FALSE)
            .nl_safe_plot(self, .nl_plot_change(image$state, ggtheme, theme))
        }
    )
)
