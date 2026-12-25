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
# ES: La biblioteca tiene solo el módulo y lo que trae jamovi, nunca los paquetes de la
# máquina que compila: una dependencia que falte en el .jmo falla aquí.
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
