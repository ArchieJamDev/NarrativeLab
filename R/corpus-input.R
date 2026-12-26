# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# From the options of an analysis to its documents.
# ES: De las opciones de un análisis a sus documentos.
#
# Every analysis opens with the same options (docs/DESIGN.md), so every analysis reads its
# texts here: from the box (R/transcripts.R) or from a column (R/corpus.R).
# ES: Todos los análisis abren con las mismas opciones, así que todos leen aquí sus textos:
# de la caja o de una columna.
# -----------------------------------------------------------------------------

# The interviews of the box, with the labels and choices of the panel.
# ES: Las entrevistas de la caja, con las etiquetas y decisiones del panel.
.nl_read_box <- function(o, lang)
    .nl_transcripts(o$transcripts, o$interviewerLabels, o$participantLabels,
                    drop_notes = isTRUE(o$dropNotes), unnamed = .nl_text(lang, "corpus", "unnamed"))

# A list inside a sentence: the first ten, and how many more.
# ES: Una lista dentro de una frase: los diez primeros y cuántos más.
.nl_enumerate <- function(x, lang, most = 10L) {
    shown <- paste(utils::head(x, most), collapse = ", ")
    if (length(x) <= most) shown
    else sprintf(.nl_text(lang, "corpus", "and_more"), shown, length(x) - most)
}

# -----------------------------------------------------------------------------
# .nl_read_corpus()
#
# Input: o - self$options; data - self$data; lang - .nl_lang(); box - .nl_read_box(), or NULL
#   when the texts are a column.
# Output: list(docs, box, rows, columns, notices). `rows` holds, for each column that can be
#   saved, the document of every row of the data (NULL when nothing can be saved);
#   `columns`, the interview of each one. Notices name lines and codes, never what a
#   participant said.
# ES: Salida: los documentos; las entrevistas leídas; por cada columna que se puede guardar,
# el documento de cada fila; y los avisos, que nombran líneas y códigos, nunca lo que dijo
# un participante.
# -----------------------------------------------------------------------------
.nl_read_corpus <- function(o, data, lang, box = NULL) {
    txt <- function(key) .nl_text(lang, "corpus", key)
    notices <- character()
    note <- function(key, x) if (length(x) > 0)
        notices <<- c(notices, sprintf(txt(key), .nl_enumerate(x, lang)))
    column <- function(name) if (is.null(name)) NULL else data[[name]]
    id <- column(o$docId)
    moment <- column(o$moment)

    if (is.null(box)) {
        docs <- .nl_documents(data[[o$text]], id, moment, o$unit)
        if (length(docs$text) == 0)
            jmvcore::reject(sprintf(txt("no_text"), o$text))
        if (docs$no_id > 0)
            notices <- c(notices, sprintf(txt("no_id"), docs$no_id))
        if (o$unit == "interview" && (is.null(id) || is.null(moment)))
            notices <- c(notices, txt("need_moment"))
        rows <- list(docs$row_doc)
        columns <- ""
    } else {
        docs <- .nl_interview_documents(box$interviews, o$unit, isTRUE(o$dropInterviewer))
        if (length(docs$text) == 0)
            jmvcore::reject(txt("box_no_text"))
        found <- box$issues
        if (found$no_head)
            notices <- c(notices, txt("no_head"))
        if (found$nameless > 0)
            notices <- c(notices, sprintf(txt("nameless"), found$nameless))
        note("repeated", found$repeated)
        note("label_both", found$both)
        silent <- !nzchar(box$interviews$said)
        note("silent", unique(box$interviews$code[silent]))
        note("before_head", found$before)
        note("unlabelled", found$unlabelled)
        note("unknown_label", found$unknown)
        note("one_hash", found$one_hash)
        if (sum(nchar(box$interviews$asked)) > sum(nchar(box$interviews$said)))
            notices <- c(notices, txt("swapped"))
        rows <- columns <- NULL
        if (!is.null(id)) {
            link <- .nl_link(box$interviews, docs, id, moment)
            note("no_row", link$no_row)
            note("no_interview", link$no_text)
            rows <- link$rows
            columns <- link$columns
        }
    }
    people <- docs$person[!is.na(docs$person)]
    if (docs$unit == "interview" && anyDuplicated(tolower(people)) > 0)
        notices <- c(notices, sprintf(txt("dependent"), length(people), length(unique(tolower(people)))))
    list(docs = docs, box = box, rows = rows, columns = columns, notices = notices)
}
