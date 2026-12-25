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
# Shared, purely structural helpers used across the .b.R files of the module.
# ES: Helpers compartidos y puramente estructurales de los archivos .b.R.
#
# Same contract as ItemSemanticLab's shared-helpers.R, from which they come:
# translation, Markdown, notices and guides. Report text
# lives in texts.R; the preparation of the texts in corpus.R; statistical decisions in
# each analysis. Every helper uses the `.nl_` prefix so that the module can be loaded
# next to the other Lab modules without name clashes. The helpers for plots, error
# capture, saved results and permutation tests are ported with the first analysis that needs them
# (docs/DESIGN.md).
#
# ES: Mismo contrato que el shared-helpers.R de ItemSemanticLab, de donde vienen:
# traducción, Markdown, avisos y guías. El
# texto del informe vive en texts.R; la preparación de los textos, en corpus.R; las
# decisiones estadísticas, en cada análisis. Los helpers de gráficos, captura de
# errores, resultados guardados y pruebas de permutación se traen con el primer análisis que los necesite.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# .nl_lang()
#
# Input: options - self$options of the running analysis.
# Output: an environment with `tr`, the translator of this run (jamovi's
#   Options$translate(), which uses the language jamovi sends with every run).
#
# ES: Entrada: options de la ejecución. Salida: un entorno con `tr`, el
# traductor de esta ejecución (Options$translate() de jamovi).
# -----------------------------------------------------------------------------
.nl_lang <- function(options) {
    lang <- new.env(parent = emptyenv())
    lang$tr <- function(text) {
        if (is.null(text) || length(text) != 1 || is.na(text) || !nzchar(text))
            return(text)
        tryCatch(options$translate(text), error = function(e) text)
    }
    lang
}

# -----------------------------------------------------------------------------
# .nl_md_escape() / .nl_md_strong()
#
# Text for jamovi's Text results (markdown, jamovi 28.12): the characters that
# markdown would read as formatting are escaped, and a paragraph that starts like
# a list, heading or quote stays plain text. Text that goes into a native Table
# cell is never escaped: Table cells are plain text.
# ES: Texto para los resultados Text de jamovi (markdown, jamovi 28.12): se escapan
# los caracteres que markdown leería como formato, y un párrafo que empieza como
# lista, encabezado o cita sigue siendo texto. El texto de una celda de Table
# nunca se escapa.
# -----------------------------------------------------------------------------
.nl_md_escape <- function(x) {
    x <- gsub("\\", "\\\\", as.character(x), fixed = TRUE)
    x <- gsub("([*_~`\\[\\]|])", "\\\\\\1", x, perl = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    x <- gsub("\r?\n", " ", x, perl = TRUE)
    x <- sub("^(\\s*)([0-9]+)([.)])", "\\1\\2\\\\\\3", x, perl = TRUE)
    sub("^(\\s*)([-+#>])", "\\1\\\\\\2", x, perl = TRUE)
}

.nl_md_strong <- function(x) paste0("**", .nl_md_escape(x), "**")

# -----------------------------------------------------------------------------
# .nl_insert_notices()
#
# Input: results - the results group; options - self$options; messages - the
#   messages of this run, already translated.
# Output: one jmvcore Notice of type WARNING for each message, at the top of the
#   results, where jamovi shows warnings in every analysis.
#
# ES: Salida: un Notice de jmvcore de tipo WARNING por mensaje, arriba de los
# resultados, donde jamovi muestra las advertencias en todos los análisis.
# -----------------------------------------------------------------------------
.nl_insert_notices <- function(results, options, messages, tag = "nlNote",
                                 type = jmvcore::NoticeType$WARNING) {
    messages <- unique(trimws(gsub("[\r\n]+", " ", as.character(messages))))
    messages <- utils::head(messages[nzchar(messages)], 10)
    for (k in rev(seq_along(messages)))
        results$insert(1, jmvcore::Notice$new(options, name = paste0(".", tag, k),
                                              type = type, content = messages[k]))
    invisible(NULL)
}

# -----------------------------------------------------------------------------
# .nl_set_guide() / .nl_guide_md()
#
# Input: item - a Text result of the guides; title - the heading of the block;
#   items - the points of the guide (plain text); paragraphs - plain text shown as
#   paragraphs before the points; pairs - list of c(heading, body) shown as
#   paragraphs with a bold heading; label - the translated template of the
#   heading ("Guide: %s").
# Output: the guide as a native jamovi Text result (Markdown), without HTML or
#   inline styles, as jamovi asked AssumptionsLab (second review) and PLSsemLab
#   (1.2.0). Its title, "Guide: <title>", is the result's title, which sets the
#   guide apart from the tables and plots (jamovi, 2026-12-16: guidance may stay
#   in the results if it is clearly separated). Whether the guides go into a
#   report is the user's choice (two options of "Report Content"). Every text is
#   escaped for Markdown.
#
# ES: Salida: la guía como resultado Text nativo de jamovi (Markdown), sin HTML ni
# estilos en línea, como jamovi pidió a AssumptionsLab y PLSsemLab. Su título,
# «Guía: <título>», es el título del resultado, y es lo que separa la guía de las
# tablas y gráficos. Si las guías van al informe lo decide el usuario. Todo texto
# se escapa para Markdown.
# -----------------------------------------------------------------------------
.nl_guide_md <- function(items = character(), paragraphs = character(), pairs = list()) {
    body <- c(
        .nl_md_escape(paragraphs),
        vapply(pairs, function(p) paste(.nl_md_strong(p[1]), .nl_md_escape(p[2])), character(1)),
        if (length(items) > 0)
            paste0("- ", .nl_md_escape(items), collapse = "\n"))
    paste(body, collapse = "\n\n")
}

.nl_set_guide <- function(item, title, items = character(), paragraphs = character(), pairs = list(),
                          label = "Guide: %s") {
    item$setTitle(sprintf(label, title))
    item$setContent(.nl_guide_md(items, paragraphs, pairs))
    invisible(item)
}
