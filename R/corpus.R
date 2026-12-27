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
# Preparation of the corpus.
# ES: Preparación del corpus.
#
# From a text column to the counts that every analysis of the module uses:
# cleaning, one document per row or per participant, tokens and stop words. This
# file does not depend on jmvcore, so it is tested on its own and the equivalent R
# code of the report can follow it step by step.
#
# ES: De una columna de texto a los recuentos que usan todos los análisis del
# módulo: limpieza, un documento por fila o por participante, palabras y palabras
# vacías. Este archivo no depende de jmvcore, así que se prueba por separado y el
# código R equivalente del informe puede seguirlo paso a paso.
#
# Workflow
# 1. .nl_clean_text()   one valid UTF-8 string per cell
# 2. .nl_documents()    rows -> documents
# 3. .nl_tokens()       documents -> words
# 4. .nl_drop_stop()    words -> words kept
# 5. .nl_to_rows()      one value per document -> one value per row of the data
#
# ES: Flujo: limpiar cada celda, pasar de filas a documentos, de documentos a
# palabras, de palabras a palabras conservadas y, de vuelta, de un valor por
# documento a un valor por fila de los datos.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# .nl_clean_text()
#
# Input: x - a vector of texts (character or factor).
# Output: a character vector of the same length, valid UTF-8, without the invisible
#   characters that copying from a word processor, a PDF or a web page leaves
#   behind; NA becomes "". Adapted from ItemSemanticLab's .is_clean_text(), which
#   takes one editor text; this one is vectorised. Text that is not valid UTF-8 is
#   read as Windows-1252 instead of failing in the regular expressions.
#
# The zero-width characters matter: "casa" with one of them glued to it would be
# counted as a different word. Every line break and Unicode space becomes a space.
#
# ES: Salida: un vector de la misma longitud, en UTF-8 válido y sin los caracteres
# invisibles que deja copiar desde un procesador de texto, un PDF o una página web;
# NA pasa a "". Adaptado de .is_clean_text() de ItemSemanticLab, aquí vectorizado.
# Los caracteres de ancho cero importan: «casa» con uno de ellos pegado contaría
# como otra palabra. Todo salto de línea o espacio Unicode pasa a espacio.
# -----------------------------------------------------------------------------
.nl_clean_text <- function(x) {
    x <- as.character(x)
    x[is.na(x)] <- ""
    bad <- !validUTF8(x)
    if (any(bad))
        x[bad] <- iconv(x[bad], from = "windows-1252", to = "UTF-8", sub = " ")
    # A letter and its accent can come as two characters (texts from a PDF or a Mac): they would not be the same word.
    # ES: Una letra y su tilde pueden venir como dos caracteres (textos de un PDF o de un Mac): no serían la misma palabra.
    x <- stringi::stri_trans_nfc(enc2utf8(x))
    x <- gsub("[\uFEFF\u200B\u200C\u200D\u2060\u00AD]", "", x, perl = TRUE)
    x <- gsub("[\u00A0\u2000-\u200A\u202F\u205F\u3000\u2028\u2029\u0085]", " ", x, perl = TRUE)
    x <- gsub("[[:cntrl:]]", " ", x, perl = TRUE)
    trimws(gsub(" +", " ", x, perl = TRUE))
}

# The mark between two turns, or two rows, joined into one document. It is punctuation, so it
# never counts as a word, and it keeps apart what was not said together: a group of words
# or a sentence never goes from one turn to the next.
# ES: La marca entre dos turnos, o dos filas, unidos en un documento. Es puntuación, así que
# nunca cuenta como palabra, y separa lo que no se dijo junto: un grupo de palabras o una
# frase nunca pasa de un turno al siguiente.
.nl_turn <- "\u00b6"

# What a participant said, to be read in a table: no turn mark at the ends, and an ellipsis when it stops halfway.
# ES: Lo que dijo un participante, para leerlo en una tabla: sin marca de turno en los extremos y con puntos
# suspensivos si se corta a media frase.
.nl_said <- function(text) {
    text <- gsub(paste0("^[\\s", .nl_turn, "]+|[\\s", .nl_turn, "]+$"), "", text, perl = TRUE)
    text <- sub("\\s*[,;:]$", "\u2026", text, perl = TRUE)
    gsub(.nl_turn, "/", text, fixed = TRUE)
}

# -----------------------------------------------------------------------------
# .nl_documents()
#
# Input: text - the text column; id - NULL or the participant column; moment - NULL or the
#   column that says which interview of the participant the row belongs to; unit - "person"
#   or "interview".
# Output: list(text, row_doc, empty, no_id, person, moment, unit). `text` has one element per document that has
#   text, named "d1", "d2"...; `row_doc` gives, for every row of the data, the
#   position of its document in `text` (NA when the document has no text); `empty` is
#   the number of documents without text; `no_id` the number of rows with text and no
#   identifier. `person` and `moment` say whose each document is: two interviews of one
#   person are not independent, and any test between documents has to know it.
#
# Without `id` every row is a document. With `id`, the rows with the same identifier
# are joined in the order of the data. A row without an identifier cannot be assigned
# to anyone, so it stays as a document of its own and the report says how many there
# are: rows are never dropped in silence.
#
# ES: Sin `id`, cada fila es un documento. Con `id`, las filas con el mismo
# identificador se unen en el orden de los datos. Una fila sin identificador no se
# puede asignar a nadie, así que queda como documento propio y el informe dice cuántas
# hay: nunca se descartan filas en silencio. `person` y `moment` dicen de quién es cada
# documento: dos entrevistas de una persona no son independientes, y toda prueba entre
# documentos tiene que saberlo.
# -----------------------------------------------------------------------------
.nl_documents <- function(text, id = NULL, moment = NULL, unit = "person") {
    text <- .nl_clean_text(text)
    n <- length(text)
    key <- sprintf("row%d", seq_len(n))
    person <- rep(NA_character_, n)
    moment <- if (is.null(moment) || is.null(id)) rep("", n) else .nl_clean_text(moment)
    no_id <- 0L
    if (!is.null(id)) {
        known <- !is.na(id) & nzchar(trimws(as.character(id)))
        person[known] <- trimws(as.character(id)[known])
        key[known] <- paste0("id", person[known])
        if (unit == "interview")
            key[known] <- paste(key[known], tolower(moment[known]), sep = "|")
        no_id <- sum(!known & nzchar(text))
    }
    group <- match(key, unique(key))
    joined <- vapply(split(text, factor(group, levels = seq_len(max(0L, group)))),
                     function(x) paste(x[nzchar(x)], collapse = paste0(" ", .nl_turn, " ")), character(1))
    has_text <- unname(nzchar(joined))
    position <- rep(NA_integer_, length(joined))
    position[has_text] <- seq_len(sum(has_text))
    docs <- unname(joined[has_text])
    names(docs) <- sprintf("d%d", seq_along(docs))
    first <- match(seq_along(joined), group)[has_text]
    list(text = docs, row_doc = position[group], empty = sum(!has_text), no_id = no_id,
         person = person[first], moment = if (unit == "interview") moment[first] else rep("", length(first)),
         unit = unit)
}

# -----------------------------------------------------------------------------
# .nl_tokens()
#
# Input: docs - the texts of .nl_documents(); remove_numbers; padding - leave a gap where
#   something was removed, for what depends on which words are next to each other.
# Output: a quanteda tokens object in lower case, without punctuation, symbols or
#   web addresses. It is the only place where the module splits a text into words, so
#   that a word is the same thing in every analysis.
# ES: Es el único lugar donde el módulo divide un texto en palabras, para que una
# palabra sea lo mismo en todos los análisis.
# -----------------------------------------------------------------------------
.nl_tokens <- function(docs, remove_numbers = TRUE, padding = FALSE) {
    toks <- quanteda::tokens(docs, remove_punct = TRUE, remove_symbols = TRUE,
                             remove_url = TRUE, remove_numbers = remove_numbers, padding = padding)
    quanteda::tokens_tolower(toks)
}

# -----------------------------------------------------------------------------
# .nl_word_list() / .nl_stopwords() / .nl_drop_stop()
#
# The stop words are the Snowball list of the language, plus the words the user adds,
# minus the words the user keeps. Snowball lists hold pronouns and negations (yo, me,
# no), which can be the object of study in a narrative: hence the box to keep them.
# In Spanish the list lacks "si" and "cada", whose English pairs (if, each) are in its own.
#
# ES: Las palabras vacías son la lista Snowball del idioma, más las que añade el
# usuario, menos las que conserva. Esas listas incluyen pronombres y negaciones (yo,
# me, no), que pueden ser el objeto de estudio de una narración: de ahí la caja para
# conservarlas. En español faltan «si» y «cada», cuyas parejas en inglés (if, each) sí están.
# -----------------------------------------------------------------------------
.nl_word_list <- function(x) {
    words <- unlist(strsplit(tolower(.nl_clean_text(x)), "[,;[:space:]]+"))
    unique(words[nzchar(words)])
}

.nl_more_stopwords <- list(es = c("si", "cada"))

.nl_stopwords <- function(language, extra = "", keep = "") {
    words <- unique(c(.nl_stopword_lists[[language]], .nl_more_stopwords[[language]], .nl_word_list(extra)))
    setdiff(words, .nl_word_list(keep))
}

.nl_drop_stop <- function(toks, words)
    quanteda::tokens_remove(toks, words, valuetype = "fixed")

# -----------------------------------------------------------------------------
# .nl_to_rows()
#
# Input: values - one number per document; row_doc - from .nl_documents().
# Output: one number per row of the data, ready to be saved as a column. When a
#   participant has several rows, only the first one receives the value and the others
#   are missing: repeating it would count the same person several times in an ANOVA, a
#   regression or a correlation.
#
# ES: Cuando un participante tiene varias filas, solo la primera recibe el valor y las
# demás quedan vacías: repetirlo contaría varias veces a la misma persona en un ANOVA,
# una regresión o una correlación.
# -----------------------------------------------------------------------------
.nl_to_rows <- function(values, row_doc) {
    out <- as.numeric(values)[row_doc]
    out[duplicated(row_doc)] <- NA_real_
    out
}
