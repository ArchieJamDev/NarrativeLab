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
# First step of the module: it takes the texts (a box or a column) through the whole path that the
# other analyses will follow (corpus, tables, report text, saved columns).
#
# ES: Primer paso del módulo: lleva los textos (de una caja o una columna) por todo el recorrido que
# seguirán los demás análisis (corpus, tablas, texto del informe, columnas guardadas).
#
# Workflow
# 1. Read the texts and validate them (R/corpus-input.R)
# 2. Prepare the corpus (R/corpus.R)
# 3. Fill the tables
# 4. Save the columns
# 5. Write the report text and the reproducibility record
#
# ES: Flujo: validar la columna, preparar el corpus, llenar las tablas, guardar las
# columnas y escribir el texto del informe y el registro de reproducibilidad.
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
            txt <- function(key) .nl_text(lang, "textdesc", key)
            intro <- txt("intro")
            box <- self$options$source == "box"
            private$.layOutInterviews(lang)
            if (!private$.hasTexts()) {
                intro <- c(intro, txt(if (box) "choose_box" else "choose"))
                # Sections with nothing to say yet: R only hides, it never shows what an
                # option hides (docs/DESIGN.md).
                # ES: Secciones que aún no tienen nada que decir: R solo oculta, nunca
                # muestra lo que oculta una opción.
                for (name in c("interviews", "speakers", "keySummary", "choicesGuide", "reproducibility", "reproducibilityCode"))
                    self$results[[name]]$setVisible(FALSE)
            }
            self$results$intro$setContent(.nl_guide_md(paragraphs = intro))
            .nl_set_guide(self$results$guideCorpus, txt("guide_title"),
                          items = c(if (box) txt("guide_box"), txt("guide_docs"), txt("guide_words"), txt("guide_kept"), txt("guide_length")),
                          label = txt("guide"))
        },

        .run = function() {
            if (!private$.hasTexts())
                return()
            lang <- .nl_lang(self$options)
            corpus <- private$.prepareCorpus(lang)
            private$.fillInterviews(corpus)
            private$.fillTables(corpus)
            private$.saveWords(lang, corpus)
            .nl_insert_notices(self$results, self$options, corpus$notices)
            private$.fillReport(lang, corpus)
        },

        .hasTexts = function() {
            if (self$options$source == "box") nzchar(trimws(self$options$transcripts))
            else !is.null(self$options$text)
        },

        # The interviews of the box, read once per run.
        # ES: Las entrevistas de la caja, leídas una vez por ejecución.
        .box = NULL,
        .readBox = function(lang) {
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
            if (self$options$source != "box" || !private$.hasTexts())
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
        # The corpus of this run. Texts that are missing or have no words stop the analysis
        # (Category A); what can be read in more than one way only gives a notice.
        # ES: El corpus de esta ejecución. Si no hay textos o no tienen palabras, el análisis se
        # detiene (Categoría A); lo que se puede leer de más de un modo solo da un aviso.
        # ---------------------------------------------------------------------
        .prepareCorpus = function(lang) {
            txt <- function(key) .nl_text(lang, "corpus", key)
            o <- self$options
            input <- .nl_read_corpus(o, self$data, lang, if (o$source == "box") private$.readBox(lang))
            docs <- input$docs
            toks <- .nl_tokens(docs$text, o$removeNumbers)
            words <- unname(quanteda::ntoken(toks))
            if (sum(words) == 0)
                jmvcore::reject(if (o$source == "box") txt("box_no_words") else sprintf(txt("no_words"), o$text))
            stop_words <- if (isTRUE(o$removeStop)) .nl_stopwords(o$language, o$extraStop, o$keepWords) else character()
            kept <- .nl_drop_stop(toks, stop_words)
            notices <- input$notices
            if (isTRUE(self$results$wordsOV$enabled) && is.null(input$rows))
                notices <- c(notices, txt("save_id"))
            if (sum(quanteda::ntoken(kept)) == 0)
                notices <- c(notices, txt("none_kept"))
            list(input = input, docs = docs, words = words, stop_words = stop_words, notices = notices,
                 n_types = length(quanteda::types(toks)),
                 n_kept = sum(quanteda::ntoken(kept)), n_kept_types = length(quanteda::types(kept)))
        },

        .fillTables = function(corpus) {
            w <- corpus$words
            self$results$corpus$setRow(rowNo = 1, values = list(
                docs = length(w), empty = corpus$docs$empty, words = sum(w), types = corpus$n_types,
                kept = corpus$n_kept, keptTypes = corpus$n_kept_types))
            self$results$length$setRow(rowNo = 1, values = list(
                mean = mean(w), median = stats::median(w), sd = if (length(w) > 1) stats::sd(w) else NaN,
                min = min(w), max = max(w)))
        },

        # ---------------------------------------------------------------------
        # The columns of the data set, aligned on jamovi's own row numbers: one, or one per
        # interview of each person (R/corpus-input.R).
        # ES: Las columnas de los datos, alineadas con los números de fila de jamovi: una, o una
        # por entrevista de cada persona.
        # ---------------------------------------------------------------------
        .saveWords = function(lang, corpus) {
            output <- self$results$wordsOV
            input <- corpus$input
            if (is.null(input$rows) || !isTRUE(output$enabled) || !output$isNotFilled())
                return()
            txt <- function(key) .nl_text(lang, "textdesc", key)
            named <- ifelse(nzchar(input$columns), input$columns, txt("words_unmarked"))
            titles <- if (length(named) == 1) txt("words_title") else sprintf(txt("words_title_of"), named)
            n <- length(titles)
            output$set(as.list(seq_len(n)), titles, rep(txt("words_desc"), n), rep("continuous", n))
            output$setRowNums(rownames(self$data))
            for (i in seq_len(n))
                output$setValues(index = i, .nl_to_rows(corpus$words, input$rows[[i]]))
        },

        .fillReport = function(lang, corpus) {
            txt <- function(key) .nl_text(lang, "textdesc", key)
            res <- self$results
            w <- corpus$words
            findings <- sprintf(txt("key_size"), length(w), sum(w), corpus$n_types)
            if (corpus$docs$empty > 0)
                findings <- c(findings, sprintf(txt("key_empty"), corpus$docs$empty))
            if (any(w < 10))
                findings <- c(findings, sprintf(txt("key_short"), sum(w < 10)))
            res$keySummary$setContent(.nl_guide_md(items = findings))
            res$choicesGuide$setContent(.nl_guide_md(pairs = private$.choices(lang, corpus)))
            version <- function(pkg) as.character(utils::packageVersion(pkg))
            res$reproducibility$setContent(.nl_guide_md(paragraphs = c(
                sprintf(txt("repro"), version("NarrativeLab"), version("quanteda"), R.version.string,
                        format(Sys.Date())),
                txt(if (self$options$source == "box") "repro_box" else "repro_code"))))
            res$reproducibilityCode$setContent(private$.code())
        },

        # One paragraph per decision currently selected.
        # ES: Un párrafo por cada decisión seleccionada.
        .choices = function(lang, corpus) {
            txt <- function(key) .nl_text(lang, "corpus", key)
            o <- self$options
            Filter(Negate(is.null), list(
                if (corpus$docs$unit == "interview") c(txt("h_interview"), txt("interview"))
                else if (o$source == "box") c(txt("h_box_person"), txt("box_person"))
                else if (is.null(o$docId)) c(txt("h_unit_row"), txt("unit_row"))
                else c(sprintf(txt("h_unit_id"), o$docId), txt("unit_id")),
                if (o$source == "box") {
                    if (isTRUE(o$dropInterviewer)) c(txt("h_drop_asked"), txt("drop_asked"))
                    else c(txt("h_keep_asked"), txt("keep_asked"))
                },
                if (o$source == "box" && isTRUE(o$dropNotes)) c(txt("h_drop_notes"), txt("drop_notes")),
                if (isTRUE(o$removeStop)) c(sprintf(txt("h_stop"), length(corpus$stop_words)), txt("stop"))
                else c(txt("h_nostop"), txt("nostop")),
                if (isTRUE(o$removeNumbers)) c(txt("h_numbers"), txt("numbers"))
                else c(txt("h_nonumbers"), txt("nonumbers"))))
        },

        # ---------------------------------------------------------------------
        # The equivalent R code. It names the columns and never holds a text: the
        # answers of the participants stay in the data set.
        # ES: El código R equivalente. Nombra las columnas y nunca contiene un texto: las
        # respuestas de los participantes se quedan en los datos.
        # ---------------------------------------------------------------------
        .code = function() {
            o <- self$options
            q <- function(x) encodeString(x, quote = "\"")
            column <- function(x) if (is.null(x)) "NULL" else sprintf("data[[%s]]", q(x))
            read <- if (o$source == "box") c(
                "# interviews.txt: the content of the box, saved as UTF-8",
                "box <- readLines(\"interviews.txt\", encoding = \"UTF-8\")",
                sprintf("box <- NarrativeLab:::.nl_transcripts(\n  box,\n  interviewer = %s,\n  participant = %s,\n  drop_notes = %s)",
                        q(o$interviewerLabels), q(o$participantLabels), isTRUE(o$dropNotes)),
                sprintf("docs <- NarrativeLab:::.nl_interview_documents(\n  box$interviews, unit = %s, drop_interviewer = %s)",
                        q(o$unit), isTRUE(o$dropInterviewer)))
            else c(
                "# data: the data set, with the columns of this analysis",
                sprintf("docs <- NarrativeLab:::.nl_documents(\n  data[[%s]], id = %s, moment = %s, unit = %s)",
                        q(o$text), column(o$docId), column(o$moment), q(o$unit)))
            code <- c(
                read,
                sprintf("words <- quanteda::tokens(\n  docs$text, remove_punct = TRUE, remove_symbols = TRUE,\n  remove_url = TRUE, remove_numbers = %s)",
                        isTRUE(o$removeNumbers)),
                "words <- quanteda::tokens_tolower(words)",
                "n_words <- quanteda::ntoken(words)")
            if (isTRUE(o$removeStop))
                code <- c(code,
                    sprintf("stop_words <- NarrativeLab:::.nl_stopwords(%s, extra = %s, keep = %s)",
                            q(o$language), q(o$extraStop), q(o$keepWords)),
                    "kept <- quanteda::tokens_remove(words, stop_words, valuetype = \"fixed\")")
            else
                code <- c(code, "kept <- words")
            paste(c(code,
                "c(documents = length(n_words), words = sum(n_words), distinct = length(quanteda::types(words)),",
                "  kept = sum(quanteda::ntoken(kept)), distinct_kept = length(quanteda::types(kept)))",
                "summary(n_words)"), collapse = "\n")
        }
    )
)
