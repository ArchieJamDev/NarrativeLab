# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# Writes R/stopword-lists.R from the Snowball lists of the package stopwords.
# ES: Escribe R/stopword-lists.R con las listas Snowball del paquete stopwords.
#
# Run from the root of the repository: Rscript data-raw/make_stopwords.R
# ES: Se ejecuta desde la raíz del repositorio.
# -----------------------------------------------------------------------------

escape <- function(words) vapply(words, function(w) {
    code <- utf8ToInt(enc2utf8(w))
    paste(ifelse(code < 128, intToUtf8(code, multiple = TRUE), sprintf("\\u%04x", code)), collapse = "")
}, "", USE.NAMES = FALSE)
as_code <- function(language) {
    words <- escape(stopwords::stopwords(language, source = "snowball"))
    lines <- strwrap(paste(words, collapse = " "), width = 84)
    c(sprintf("    %s = strsplit(paste(", language),
      paste0("        \"", lines, "\"", c(rep(",", length(lines) - 1), "")),
      "    ), \" \", fixed = TRUE)[[1]]")
}

header <- readLines("data-raw/stopword-lists-header.txt", encoding = "UTF-8")
spanish <- as_code("es")
spanish[length(spanish)] <- paste0(spanish[length(spanish)], ",")
con <- file("R/stopword-lists.R", "w", encoding = "UTF-8")
writeLines(c(header, ".nl_stopword_lists <- list(", spanish, as_code("en"), ")"), con, useBytes = TRUE)
close(con)
