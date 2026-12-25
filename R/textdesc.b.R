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
# First step of the module: it takes one text column through the whole path that the
# other analyses will follow (corpus, tables, report text, saved columns).
#
# ES: Primer paso del módulo: lleva una columna de texto por todo el recorrido que
# seguirán los demás análisis (corpus, tablas, texto del informe, columnas guardadas).
#
# Workflow
# 1. Validate the text column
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
        }
    ),
    private = list(

        .init = function() {
            lang <- .nl_lang(self$options)
            txt <- function(key) .nl_text(lang, "textdesc", key)
            intro <- txt("intro")
            if (is.null(self$options$text)) {
                intro <- c(intro, txt("choose"))
                # Sections with nothing to say yet: R only hides, it never shows what an
                # option hides (docs/DESIGN.md).
                # ES: Secciones que aún no tienen nada que decir: R solo oculta, nunca
                # muestra lo que oculta una opción.
                for (name in c("keySummary", "choicesGuide", "reproducibility", "reproducibilityCode"))
                    self$results[[name]]$setVisible(FALSE)
            }
            self$results$intro$setContent(.nl_guide_md(paragraphs = intro))
            .nl_set_guide(self$results$guideCorpus, txt("guide_title"),
                          items = c(txt("guide_docs"), txt("guide_words"), txt("guide_kept"), txt("guide_length")),
                          label = txt("guide"))
        },

        .run = function() {
            column <- self$options$text
            if (is.null(column))
                return()
            lang <- .nl_lang(self$options)
            corpus <- private$.prepareCorpus(lang, column)
            private$.fillTables(corpus)
            private$.saveWords(corpus)
            .nl_insert_notices(self$results, self$options, corpus$notices)
            private$.fillReport(lang, corpus)
        },

        # ---------------------------------------------------------------------
        # The corpus of this run. A column without texts or without words stops the
        # analysis (Category A); rows without an identifier only give a notice.
        # ES: El corpus de esta ejecución. Una columna sin textos o sin palabras detiene
        # el análisis (Categoría A); las filas sin identificador solo dan un aviso.
        # ---------------------------------------------------------------------
        .prepareCorpus = function(lang, column) {
            txt <- function(key) .nl_text(lang, "corpus", key)
            o <- self$options
            id <- if (is.null(o$docId)) NULL else self$data[[o$docId]]
            docs <- .nl_documents(self$data[[column]], id)
            if (length(docs$text) == 0)
                jmvcore::reject(sprintf(txt("no_text"), column))
            toks <- .nl_tokens(docs$text, o$removeNumbers)
            words <- unname(quanteda::ntoken(toks))
            if (sum(words) == 0)
                jmvcore::reject(sprintf(txt("no_words"), column))
            stop_words <- if (isTRUE(o$removeStop)) .nl_stopwords(o$language, o$extraStop, o$keepWords) else character()
            kept <- .nl_drop_stop(toks, stop_words)
            notices <- character()
            if (docs$no_id > 0)
                notices <- c(notices, sprintf(txt("no_id"), docs$no_id))
            if (sum(quanteda::ntoken(kept)) == 0)
                notices <- c(notices, txt("none_kept"))
            list(docs = docs, words = words, stop_words = stop_words, notices = notices,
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
        # One column of the data set, aligned on jamovi's own row numbers.
        # ES: Una columna de los datos, alineada con los números de fila de jamovi.
        # ---------------------------------------------------------------------
        .saveWords = function(corpus) {
            output <- self$results$wordsOV
            if (isTRUE(output$enabled) && output$isNotFilled()) {
                output$setRowNums(rownames(self$data))
                output$setValues(.nl_to_rows(corpus$words, corpus$docs$row_doc))
            }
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
                txt("repro_code"))))
            res$reproducibilityCode$setContent(private$.code())
        },

        # One paragraph per decision currently selected.
        # ES: Un párrafo por cada decisión seleccionada.
        .choices = function(lang, corpus) {
            txt <- function(key) .nl_text(lang, "corpus", key)
            o <- self$options
            list(
                if (is.null(o$docId)) c(txt("h_unit_row"), txt("unit_row"))
                else c(sprintf(txt("h_unit_id"), o$docId), txt("unit_id")),
                if (isTRUE(o$removeStop)) c(sprintf(txt("h_stop"), length(corpus$stop_words)), txt("stop"))
                else c(txt("h_nostop"), txt("nostop")),
                if (isTRUE(o$removeNumbers)) c(txt("h_numbers"), txt("numbers"))
                else c(txt("h_nonumbers"), txt("nonumbers")))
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
            id <- if (is.null(o$docId)) "NULL" else sprintf("data[[%s]]", q(o$docId))
            code <- c(
                "# data: the data set, with the columns of this analysis",
                sprintf("docs <- NarrativeLab:::.nl_documents(data[[%s]], id = %s)", q(o$text), id),
                sprintf("words <- quanteda::tokens(docs$text, remove_punct = TRUE, remove_symbols = TRUE, remove_url = TRUE, remove_numbers = %s)",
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
