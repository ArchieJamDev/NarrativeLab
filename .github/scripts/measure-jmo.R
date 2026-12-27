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
# Weight of the .jmo, package by package.
# ES: Peso del .jmo, paquete por paquete.
#
# Usage: Rscript .github/scripts/measure-jmo.R NarrativeLab_<version>.jmo
#
# Prints the size of the installer and, for each package it carries, the size
# inside the installer (compressed) and once installed. In GitHub Actions the same
# table goes to the summary of the run.
#
# ES: Imprime el tamaño del instalador y, por cada paquete que lleva, el tamaño
# dentro del instalador (comprimido) y ya instalado. En GitHub Actions la misma tabla
# va al resumen de la ejecución.
# -----------------------------------------------------------------------------

jmo <- commandArgs(trailingOnly = TRUE)[1]
# unzip -v is not on every Windows machine; tar -tvf does not give the compressed
# size. Python's zipfile is on every GitHub machine.
# ES: Python está en todas las máquinas de GitHub y da el tamaño comprimido.
reader <- tempfile(fileext = ".py")
writeLines(c("import sys, zipfile",
             "for i in zipfile.ZipFile(sys.argv[1]).infolist():",
             "    print(i.compress_size, i.file_size, i.filename, sep='\\t')"), reader)
python <- Sys.which(c("python3", "python"))
listing <- system2(python[nzchar(python)][1], shQuote(c(reader, jmo)), stdout = TRUE)
files <- utils::read.delim(text = listing, header = FALSE, quote = "",
                           col.names = c("packed", "installed", "path"))
parts <- strsplit(files$path, "/", fixed = TRUE)
files$package <- vapply(parts, function(p) if (length(p) > 3 && p[2] == "R") p[3] else "(module files)", "")
sizes <- stats::aggregate(cbind(packed, installed) ~ package, files, sum)
sizes <- sizes[order(-sizes$packed), ]

mb <- function(bytes) sprintf("%.1f", bytes / 1e6)
lines <- c(sprintf("**%s: %s MB; installed: %s MB; %d packages**", basename(jmo), mb(file.size(jmo)),
                   mb(sum(files$installed)), sum(sizes$package != "(module files)")), "",
           "| Package | In the .jmo (MB) | Installed (MB) |", "| --- | ---: | ---: |",
           sprintf("| %s | %s | %s |", sizes$package, mb(sizes$packed), mb(sizes$installed)))
writeLines(lines)
summary_file <- Sys.getenv("GITHUB_STEP_SUMMARY")
if (nzchar(summary_file))
    cat(lines, "", sep = "\n", file = summary_file, append = TRUE)
