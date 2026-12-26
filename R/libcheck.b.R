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
# Installation Check analysis.
# ES: Análisis de Comprobación de la instalación.
#
# Shows, inside jamovi, that every library of the module loads and calculates on this
# computer. It uses invented texts and never reads the data set. It is a tool for the
# development versions: it leaves the menu in 1.0.0 (docs/DESIGN.md).
#
# ES: Muestra, dentro de jamovi, que cada librería del módulo carga y calcula en este
# equipo. Usa textos inventados y nunca lee los datos. Es una herramienta para las
# versiones de desarrollo: sale del menú en la 1.0.0 (docs/DESIGN.md).
#
# Workflow
# 1. Lay out one row per library
# 2. Run its check (R/library-checks.R); a failure stays in its row, with a note
# 3. Draw the test plot
# 4. Write the summary and the versions
#
# ES: Flujo: una fila por librería; ejecutar su comprobación (un fallo queda en su fila,
# con una nota); dibujar el gráfico de prueba; escribir el resumen y las versiones.
# -----------------------------------------------------------------------------
libcheckClass <- if (requireNamespace("jmvcore", quietly = TRUE)) R6::R6Class(
    "libcheckClass",
    inherit = libcheckBase,
    public = list(
        # No variable is used, and jmvcore fails to read a data set without columns.
        # ES: No se usa ninguna variable, y jmvcore falla al leer datos sin columnas.
        readDataset = function(headerOnly = FALSE) data.frame()
    ),
    private = list(

        .init = function() {
            lang <- .nl_lang(self$options)
            txt <- function(key) .nl_text(lang, "libcheck", key)
            .nl_write(self$results$intro, .nl_guide_md(paragraphs = txt("intro")))
            table <- self$results$libraries
            for (name in names(.nl_library_checks()))
                table$addRow(rowKey = name, values = list(
                    library = name, purpose = txt(paste0("use_", gsub(".", "_", name, fixed = TRUE)))))
        },

        .run = function() {
            lang <- .nl_lang(self$options)
            txt <- function(key) .nl_text(lang, "libcheck", key)
            checks <- .nl_library_checks()
            works <- vapply(names(checks), function(name) private$.checkLibrary(txt, name, checks[[name]]), NA)
            private$.fillReport(txt, works)
            if (works[["igraph"]] && works[["ggplot2"]])
                self$results$plot$setState(.nl_check_network(self$options$language))
        },

        # ---------------------------------------------------------------------
        # One library. Its row always stays; the note gives the reason of a failure.
        # ES: Una librería. Su fila siempre se conserva; la nota da la razón de un fallo.
        # ---------------------------------------------------------------------
        .checkLibrary = function(txt, name, check) {
            private$.checkpoint()
            table <- self$results$libraries
            reason <- NULL
            seconds <- system.time(
                right <- tryCatch(isTRUE(suppressWarnings(check())), error = function(e) {
                    .nl_keep_restart(e)
                    reason <<- conditionMessage(e)
                    FALSE
                }))[["elapsed"]]
            version <- tryCatch(as.character(utils::packageVersion(name)), error = function(e) "")
            table$setRow(rowKey = name, values = list(
                version = version, status = if (right) txt("works") else txt("fails"), seconds = seconds))
            if (!right)
                table$addFootnote(rowKey = name, col = "status",
                                  if (is.null(reason)) txt("unexpected") else sprintf(txt("reason"), reason))
            right
        },

        .fillReport = function(txt, works) {
            res <- self$results
            summary <- if (all(works)) sprintf(txt("all_work"), length(works))
                       else c(sprintf(txt("some_fail"), sum(!works), length(works), paste(names(works)[!works], collapse = ", ")),
                              txt("report_it"))
            .nl_write(res$keySummary, .nl_guide_md(items = summary))
            .nl_write(res$reproducibility, .nl_guide_md(paragraphs = sprintf(
                txt("versions"), as.character(utils::packageVersion("NarrativeLab")),
                as.character(utils::packageVersion("jmvcore")), R.version.string, R.version$platform)))
        },

        .plotNetwork = function(image, ggtheme, theme, ...) {
            if (is.null(image$state))
                return(FALSE)
            .nl_safe_plot(self, .nl_network_plot(image$state, .nl_global_palette(2, theme)) + ggtheme + .nl_no_axes())
        }
    )
)
