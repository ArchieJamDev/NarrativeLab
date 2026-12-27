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
# Words in Context analysis.
# ES: Análisis de Palabras en contexto.
#
# How a word is used and which words go with it. Two parts that need different things: the
# words the user looks for, and the words that go together in the whole corpus, with their
# network, which need none.
#
# ES: Cómo se usa una palabra y con cuáles aparece. Son dos partes: las palabras que busca el
# usuario, y las que van juntas en todo el corpus, con su red, que no necesitan ninguna.
#
# Workflow
# 1. Lay out the tables from the options
# 2. Read and prepare the corpus (R/corpus-input.R)
# 3. Find the words, the places, the passages and the words near them (R/context.R)
# 4. Find the words that go together, and the network
# 5. Interpret the results (R/interpret.R)
# 6. Write the report text and the reproducibility record
#
# ES: Flujo: disponer las tablas; preparar el corpus; buscar las palabras, sus lugares, los
# pasajes y las palabras cercanas; buscar las que van juntas y la red;
# interpretar los resultados; y escribir el informe.
# -----------------------------------------------------------------------------
wordcontextClass <- if (requireNamespace("jmvcore", quietly = TRUE)) R6::R6Class(
    "wordcontextClass",
    inherit = wordcontextBase,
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
            txt <- function(key) .nl_text(lang, "context", key)
            prompt <- NULL
            res <- self$results
            hide <- function(names) for (name in names) res[[name]]$setVisible(FALSE)
            searched <- c("targets", "dispersionPlot", "dispersionPlotReading", "passages", "neighbours", "searchReading")
            ready <- .nl_has_texts(o)
            terms <- .nl_search_terms(o$search)
            if (!ready) {
                prompt <- .nl_text(lang, "corpus", if (o$source == "box") "choose_box" else "choose")
                hide(c("guideSearch", "guideTogether", "keySummary", "choicesGuide", "togetherReading",
                       "collocations", "networkPlot", "networkPlotReading", "central", "conclusion", "method", "reproducibility", "reproducibilityCode"))
            } else {
                .nl_lay_rows(res$collocations, o$topColloc)
                .nl_lay_rows(res$central, o$netSize)
            }
            if (length(terms) == 0) {
                if (ready)
                    prompt <- txt("choose_word")
                hide(searched)
            } else if (!ready) {
                hide(searched)
            } else {
                for (i in seq_along(terms))
                    res$targets$addRow(rowKey = i, values = list(term = terms[i]))
                .nl_lay_rows(res$passages, o$topPassages)
                .nl_lay_rows(res$neighbours, o$topNear)
            }
            .nl_set_text(res$start, prompt)
            .nl_show_guides(res, lang, "context", list(
                guideSearch = if (length(terms) > 0) c("guide_search_title", "guide_targets", "guide_place", "guide_strength", "guide_near_people", "guide_winner", "guide_search_example",
                                "guide_search_matter", if (isTRUE(o$showPassages)) "guide_passages", "guide_search_report"),
                guideTogether = c("guide_together_title", if (isTRUE(o$showColloc)) c("guide_colloc", "guide_z", "guide_winner"),
                                  "guide_network", "guide_central", "guide_mistake", "guide_together_report")))
        },

        .run = function() {
            o <- self$options
            if (!.nl_has_texts(o))
                return()
            lang <- .nl_lang(o)
            box <- if (o$source == "box") .nl_read_box(o, lang)
            corpus <- .nl_prepare_corpus(o, self$data, lang, box)
            corpus$names <- .nl_doc_names(corpus$input, self$data, lang)
            private$.checkpoint()
            findings <- private$.searchWords(lang, corpus)
            private$.checkpoint()
            findings <- c(findings, private$.findTogether(lang, corpus))
            .nl_insert_notices(self$results, o, corpus$notices)
            private$.fillReport(lang, corpus, findings)
        },

        # ---------------------------------------------------------------------
        # The words the user looks for. Returns the sentences for the key findings.
        # ES: Las palabras que busca el usuario. Devuelve las frases de los hallazgos clave.
        # ---------------------------------------------------------------------
        .searchWords = function(lang, corpus) {
            o <- self$options
            res <- self$results
            txt <- function(key) .nl_text(lang, "context", key)
            terms <- .nl_search_terms(o$search)
            if (length(terms) == 0)
                return(NULL)
            hits <- .nl_find(corpus$padded, terms)
            for (i in seq_along(terms)) {
                mine <- hits[hits$term == i, ]
                forms <- .nl_forms(corpus$padded, hits, i)
                res$targets$setRow(rowKey = i, values = list(
                    forms = if (length(forms) == 0) txt("not_found") else .nl_enumerate(forms, lang, 6L),
                    count = nrow(mine), rate = 1000 * nrow(mine) / sum(corpus$words),
                    docs = length(unique(mine$doc)), people = length(unique(corpus$people[mine$doc]))))
            }
            if (nrow(hits) == 0) {
                for (name in c("dispersionPlot", "dispersionPlotReading", "passages", "neighbours", "searchReading"))
                    res[[name]]$setVisible(FALSE)
                return(txt("key_not_found"))
            }
            if (isTRUE(o$plotDispersion)) {
                res$dispersionPlot$setState(private$.dispersion(txt, corpus, hits))
                if (isTRUE(o$showInterpretation))
                    .nl_set_text(res$dispersionPlotReading, .nl_read_dispersion_plot(
                        .nl_say(lang), lang, hits, corpus$names, lengths(unclass(corpus$padded))))
            }
            if (isTRUE(o$showPassages)) {
                found <- .nl_passages(corpus$docs$text, terms, o$window, o$topPassages)
                found$doc <- corpus$names[found$doc]
                .nl_fill_rows(res$passages, found)
                if (nrow(hits) > o$topPassages)
                    res$passages$setNote("some", sprintf(txt("some_passages"), o$topPassages, nrow(hits)))
            }
            near <- .nl_neighbours(corpus$padded, hits, corpus$people, o$window, corpus$stop_words, o$minNear, o$topNear,
                                   o$neighbourBy)
            if (isTRUE(o$showNeighbours)) {
                .nl_fill_rows(res$neighbours, near)
                res$targets$setNote("pooled", .nl_text(lang, "corpus", "pooled_note"))
                res$neighbours$setNote("what", if (nrow(near) == 0) sprintf(txt("no_near"), o$window, o$minNear)
                                       else sprintf(txt("near_note"), o$window))
            }
            if (isTRUE(o$showInterpretation))
                .nl_set_text(res$searchReading, .nl_read_search(
                    .nl_say(lang), lang, terms, hits, corpus$people, .nl_person_names(corpus, corpus$names),
                    lengths(unclass(corpus$padded)), near))
            if (corpus$docs$empty > 0)
                res$targets$setNote("empty", sprintf(.nl_text(lang, "compare", "empty"), corpus$docs$empty))
            private$.found$hits <- hits
            private$.found$near <- near
            c(sprintf(txt("key_found"), nrow(hits), length(unique(hits$doc)), length(corpus$words)),
              if (nrow(near) > 0) sprintf(txt("key_near"), paste(utils::head(near$term, 5), collapse = ", ")))
        },

        # What was found, for the conclusion.
        # ES: Lo que se encontró, para la conclusión.
        .found = list(),

        # With many documents, the ones that use the words most.
        # ES: Si hay muchos documentos, los que más usan las palabras.
        .dispersion = function(txt, corpus, hits) {
            uses <- tabulate(hits$doc, length(corpus$words))
            shown <- seq_along(uses)
            if (length(shown) > 30)
                shown <- sort(utils::head(order(-uses), min(30, sum(uses > 0))))
            here <- hits[hits$doc %in% shown, ]
            length_of <- lengths(unclass(corpus$padded))
            list(marks = data.frame(position = 100 * (here$from - 0.5) / length_of[here$doc], place = match(here$doc, shown)),
                 names = corpus$names[shown], labels = list(position = txt("axis_position")))
        },

        # ---------------------------------------------------------------------
        # The words that go together in the whole corpus, and their network.
        # ES: Las palabras que van juntas en todo el corpus, y su red.
        # ---------------------------------------------------------------------
        .findTogether = function(lang, corpus) {
            o <- self$options
            res <- self$results
            txt <- function(key) .nl_text(lang, "context", key)
            findings <- found <- NULL
            if (isTRUE(o$showColloc)) {
                found <- .nl_collocations(corpus$padded, corpus$stop_words, corpus$people, o$collocSize, o$minColloc, o$topColloc)
                .nl_fill_rows(res$collocations, found)
                if (nrow(found) > 0)
                    res$collocations$setNote("lambda", txt("lambda_note"))
                res$collocations$setNote("z", if (nrow(found) == 0) sprintf(txt("no_colloc"), o$minColloc) else txt("z_note"))
                if (nrow(found) > 0)
                    findings <- sprintf(txt("key_together"), paste(utils::head(found$term, 3), collapse = ", "))
            }
            if (isTRUE(o$showInterpretation))
                .nl_set_text(res$togetherReading, .nl_read_together(.nl_say(lang), lang, found, length(unique(corpus$people))))
            private$.found$pairs <- found
            if (!isTRUE(o$plotNetwork) && !isTRUE(o$showCentral))
                return(findings)
            net <- .nl_word_network(corpus$padded, corpus$stop_words, o$window, o$netSize, o$minLink)
            private$.found$net <- net
            if (isTRUE(o$showInterpretation))
                .nl_set_text(res$networkPlotReading, .nl_read_network(.nl_say(lang), net, o$window, o$minLink))
            if (nrow(net$nodes) == 0) {
                res$networkPlot$setVisible(FALSE)
                res$central$setVisible(FALSE)
                return(c(findings, sprintf(txt("no_network"), o$window, o$minLink)))
            }
            res$networkPlot$setState(net)
            nodes <- net$nodes
            .nl_fill_rows(res$central, nodes[order(-nodes$between, -nodes$weight, nodes$term), ])
            left_out <- min(o$netSize, length(setdiff(quanteda::types(corpus$toks), corpus$stop_words))) - nrow(nodes)
            if (left_out > 0)
                res$central$setNote("alone", sprintf(txt("alone"), left_out, o$window, o$minLink))
            bridge <- nodes$term[order(-nodes$between, nodes$term)][1]
            c(findings, sprintf(txt("key_network"), nrow(nodes), max(nodes$community)),
              if (max(nodes$between) > 0) sprintf(txt("key_bridge"), bridge))
        },

        .fillReport = function(lang, corpus, findings) {
            o <- self$options
            .nl_write(self$results$keySummary, .nl_guide_md(items = findings))
            say <- .nl_say(lang)
            terms <- .nl_search_terms(o$search)
            found <- private$.found
            .nl_close(self$results, say,
                .nl_conclude_context(say, lang, terms, found$hits, found$near, corpus$people, found$pairs, found$net),
                .nl_report_context(say, terms, found$hits, found$near, corpus$people, corpus$words),
                .nl_method(say, lang, o, corpus, .nl_method_context(say, lang, o, terms, !is.null(found$net))))
            .nl_show_choices(self$results, lang, .nl_context_choices(o, corpus, lang))
            .nl_write(self$results$reproducibility, .nl_versions(o, lang))
            self$results$reproducibilityCode$setContent(private$.code())
        },

        .code = function() {
            o <- self$options
            paste(c(
                .nl_corpus_code(o), .nl_padded_code(o),
                if (length(.nl_search_terms(o$search)) > 0) c(
                    sprintf("terms <- NarrativeLab:::.nl_search_terms(%s)", .nl_code_text(o$search)),
                    "hits <- NarrativeLab:::.nl_find(padded, terms)",
                    sprintf("near <- NarrativeLab:::.nl_neighbours(\n  padded, hits, people, window = %d, stop_words,\n  min_count = %d, top = %d, by = %s)",
                            o$window, o$minNear, o$topNear, .nl_quote(o$neighbourBy)),
                    "near",
                    if (isTRUE(o$showPassages))
                        sprintf("NarrativeLab:::.nl_passages(docs$text, terms, window = %d, most = %d)", o$window, o$topPassages)),
                sprintf("NarrativeLab:::.nl_collocations(\n  padded, stop_words, people, size = %s, min_count = %d, top = %d)",
                        o$collocSize, o$minColloc, o$topColloc),
                sprintf("network <- NarrativeLab:::.nl_word_network(\n  padded, stop_words, window = %d, size = %d, min_link = %d)",
                        o$window, o$netSize, o$minLink),
                "network$nodes"), collapse = "\n")
        },

        .plotDispersion = function(image, ggtheme, theme, ...) {
            if (is.null(image$state)) return(FALSE)
            .nl_safe_plot(self, .nl_plot_dispersion(image$state, ggtheme, theme))
        },
        .plotNetwork = function(image, ggtheme, theme, ...) {
            if (is.null(image$state)) return(FALSE)
            .nl_safe_plot(self, .nl_plot_network(image$state, ggtheme, theme))
        }
    )
)
