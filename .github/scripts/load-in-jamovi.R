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
# Loads the packages of the .jmo with the R that jamovi bundles.
# ES: Carga los paquetes del .jmo con el R que trae jamovi.
#
# Usage: <jamovi's Rscript> --vanilla load-in-jamovi.R <module>/R <jamovi home>
#
# The library holds only the module and what jamovi brings, never the packages of
# the machine that builds: a dependency left out of the .jmo fails here.
#
# It then runs the Installation Check of the module as jamovi would and draws its plot, so
# that a library that loads but does not calculate fails here too.
#
# ES: La biblioteca tiene solo el módulo y lo que trae jamovi, nunca los paquetes de la
# máquina que compila: una dependencia que falte en el .jmo falla aquí. Después ejecuta la
# Comprobación de la instalación del módulo y dibuja su gráfico, para que una librería que
# carga pero no calcula también falle aquí.
# -----------------------------------------------------------------------------

args <- commandArgs(trailingOnly = TRUE)
module <- normalizePath(args[1], winslash = "/")
home <- normalizePath(args[2], winslash = "/")
bundled <- list.dirs(file.path(home, "Resources", "modules"), recursive = FALSE)
bundled <- file.path(bundled, "R")
.libPaths(c(module, bundled[dir.exists(bundled)]), include.site = FALSE)
cat(R.version.string, "\nLibrary:\n", paste0("  ", .libPaths(), "\n"), sep = "")

failed <- character()
for (pkg in sort(list.dirs(module, recursive = FALSE, full.names = FALSE))) {
    seconds <- system.time(problem <- tryCatch({ loadNamespace(pkg); "" }, error = conditionMessage))[["elapsed"]]
    if (nzchar(problem))
        failed <- c(failed, pkg)
    cat(sprintf("%-22s %-12s %5.1f s  %s\n", pkg,
                tryCatch(as.character(utils::packageVersion(pkg)), error = function(e) "?"), seconds,
                if (nzchar(problem)) paste("FAILED:", problem) else "loaded"))
}
if (length(failed) > 0) {
    cat(sprintf("::error title=Packages that do not load in jamovi::%s\n", paste(failed, collapse = ", ")))
    quit(status = 1)
}

analysis <- NarrativeLab:::libcheckClass$new(options = NarrativeLab:::libcheckOptions$new(), data = data.frame())
analysis$init()
analysis$run()
table <- analysis$results$libraries$asDF
print(table, right = FALSE)
cat(analysis$results$keySummary$content, "\n", analysis$results$reproducibility$content, "\n")
if (any(table$status != "Works")) {
    print(analysis$results$libraries)
    cat(sprintf("::error title=Libraries that do not calculate in jamovi::%s\n",
                paste(table$library[table$status != "Works"], collapse = ", ")))
    quit(status = 1)
}
image <- tempfile(fileext = ".png")
grDevices::png(image, width = 560, height = 400)
print(NarrativeLab:::.nl_network_plot(analysis$results$plot$state, NarrativeLab:::.nl_global_palette(2, NULL)))
invisible(grDevices::dev.off())
stopifnot(file.size(image) > 5000)
cat("The test plot was drawn.\n")
