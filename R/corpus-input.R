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
.nl_read_box <- function(o, lang, by_phase = FALSE)
    .nl_transcripts(o$transcripts, o$interviewerLabels, o$participantLabels, drop_notes = isTRUE(o$dropNotes),
                    unnamed = .nl_text(lang, "corpus", "unnamed"), by_phase = by_phase)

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
#   when the texts are a column; paired - the analysis compares within each person.
# Output: list(docs, box, rows, columns, notices). `rows` holds, for each column that can be
#   saved, the document of every row of the data (NULL when nothing can be saved);
#   `columns`, the interview of each one. Notices name lines and codes, never what a
#   participant said.
# ES: Salida: los documentos; las entrevistas leídas; por cada columna que se puede guardar,
# el documento de cada fila; y los avisos, que nombran líneas y códigos, nunca lo que dijo
# un participante.
# -----------------------------------------------------------------------------
.nl_read_corpus <- function(o, data, lang, box = NULL, paired = FALSE) {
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
        # Without an ID nothing shows that two rows are of one person, and the tests would count them as two.
        # ES: Sin ID nada muestra que dos filas son de una persona, y las pruebas las contarían como dos.
        if (is.null(id) && length(docs$text) > 1)
            notices <- c(notices, sprintf(txt("no_id_all"), length(docs$text)))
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
    # Compare Groups compares the interviews within each person: there it needs no warning.
    # ES: Comparar grupos compara las entrevistas dentro de cada persona: ahí no hace falta el aviso.
    if (docs$unit == "interview" && !paired && anyDuplicated(tolower(people)) > 0)
        notices <- c(notices, sprintf(txt("dependent"), length(people), length(unique(tolower(people)))))
    list(docs = docs, box = box, rows = rows, columns = columns, notices = notices)
}

# Is there anything to analyse yet?
# ES: ¿Hay ya algo que analizar?
.nl_has_texts <- function(o) {
    if (o$source == "box") nzchar(trimws(o$transcripts)) else !is.null(o$text)
}

# -----------------------------------------------------------------------------
# .nl_prepare_corpus()
#
# Input: as .nl_read_corpus().
# Output: what every analysis starts from: input (.nl_read_corpus()), docs, toks (every word),
#   padded (the same with a gap where something was removed), words (per document), people
#   (.nl_people()), stop_words, notices. Texts that are missing or have no words stop the
#   analysis (Category A); what can be read in more than one way only gives a notice.
# ES: El punto de partida de todos los análisis. Si no hay textos o no tienen palabras, el
# análisis se detiene (Categoría A); lo que se puede leer de más de un modo solo da un aviso.
# -----------------------------------------------------------------------------
.nl_prepare_corpus <- function(o, data, lang, box = NULL, paired = FALSE) {
    txt <- function(key) .nl_text(lang, "corpus", key)
    input <- .nl_read_corpus(o, data, lang, box, paired)
    docs <- input$docs
    toks <- .nl_tokens(docs$text, o$removeNumbers)
    words <- unname(quanteda::ntoken(toks))
    if (sum(words) == 0)
        jmvcore::reject(if (o$source == "box") txt("box_no_words") else sprintf(txt("no_words"), o$text))
    stop_words <- if (isTRUE(o$removeStop)) .nl_stopwords(o$language, o$extraStop, o$keepWords) else character()
    notices <- input$notices
    if (all(quanteda::types(toks) %in% stop_words))
        notices <- c(notices, txt("none_kept"))
    # The list of the wrong language leaves out almost nothing, and the readability would be wrong too.
    # ES: La lista del idioma equivocado apenas quita nada, y la legibilidad también saldría mal.
    listed <- vapply(c("es", "en"), function(language) 100 * sum(quanteda::ntoken(
        quanteda::tokens_select(toks, .nl_stopwords(language), valuetype = "fixed"))) / sum(words), 0)
    other <- setdiff(names(listed), o$language)
    if (sum(words) >= 50 && listed[[other]] > listed[[o$language]])
        notices <- c(notices, sprintf(txt("wrong_language"), listed[[other]], listed[[o$language]]))
    list(input = input, docs = docs, toks = toks, padded = .nl_tokens(docs$text, o$removeNumbers, padding = TRUE),
         words = words, people = .nl_people(docs), stop_words = stop_words, notices = notices)
}

# -----------------------------------------------------------------------------
# .nl_doc_names()
# The name of each document in tables and plots: the code of the person, with the interview
# when that is the unit, or the row of the data when nobody is named.
# ES: El nombre de cada documento: el código de la persona, con la entrevista si es la unidad,
# o la fila de los datos si no se nombra a nadie.
# -----------------------------------------------------------------------------
.nl_doc_names <- function(input, data, lang) {
    docs <- input$docs
    out <- ifelse(nzchar(docs$moment), paste(docs$person, docs$moment, sep = " | "), docs$person)
    if (anyNA(out)) {
        first <- match(seq_along(out), input$rows[[1]])
        out[is.na(out)] <- sprintf(.nl_text(lang, "corpus", "row"), rownames(data)[first[is.na(out)]])
    }
    unname(out)
}

# -----------------------------------------------------------------------------
# .nl_corpus_code()
# The equivalent R code up to the words of each document. It names the columns and never
# holds a text: the answers of the participants stay in the data set.
# ES: El código R equivalente hasta las palabras de cada documento. Nombra las columnas y
# nunca contiene un texto: las respuestas de los participantes se quedan en los datos.
# -----------------------------------------------------------------------------
.nl_quote <- function(x) encodeString(x, quote = "\"")

.nl_corpus_code <- function(o) {
    q <- .nl_quote
    column <- function(x) if (is.null(x)) "NULL" else sprintf("data[[%s]]", q(x))
    c(if (o$source == "box") c(
          "# interviews.txt: the content of the box, saved as UTF-8",
          "box <- readLines(\"interviews.txt\", encoding = \"UTF-8\")",
          sprintf("box <- NarrativeLab:::.nl_transcripts(\n  box,\n  interviewer = %s,\n  participant = %s,\n  drop_notes = %s)",
                  q(o$interviewerLabels), q(o$participantLabels), isTRUE(o$dropNotes)),
          sprintf("docs <- NarrativeLab:::.nl_interview_documents(\n  box$interviews, unit = %s, drop_interviewer = %s)",
                  q(o$unit), isTRUE(o$dropInterviewer)))
      else c(
          "# data: the data set, with the columns of this analysis",
          sprintf("docs <- NarrativeLab:::.nl_documents(\n  data[[%s]], id = %s, moment = %s, unit = %s)",
                  q(o$text), column(o$docId), column(o$moment), q(o$unit))),
      sprintf("words <- NarrativeLab:::.nl_tokens(docs$text, remove_numbers = %s)", isTRUE(o$removeNumbers)),
      "n_words <- quanteda::ntoken(words)",
      if (isTRUE(o$removeStop))
          sprintf("stop_words <- NarrativeLab:::.nl_stopwords(%s, extra = %s, keep = %s)",
                  q(o$language), q(o$extraStop), q(o$keepWords))
      else "stop_words <- character()")
}

# The same with the gaps of what was removed, for what depends on the order of the words.
# ES: Lo mismo con los huecos de lo que se quitó, para lo que depende del orden.
.nl_padded_code <- function(o) c(
    sprintf("padded <- NarrativeLab:::.nl_tokens(\n  docs$text, remove_numbers = %s, padding = TRUE)", isTRUE(o$removeNumbers)),
    "people <- NarrativeLab:::.nl_people(docs)")

# The versions, and how to run the code.
# ES: Las versiones y cómo ejecutar el código.
.nl_versions <- function(o, lang) {
    txt <- function(key) .nl_text(lang, "corpus", key)
    version <- function(pkg) as.character(utils::packageVersion(pkg))
    .nl_guide_md(paragraphs = c(
        sprintf(txt("repro"), version("NarrativeLab"), version("quanteda"), R.version.string, format(Sys.Date())),
        txt(if (o$source == "box") "repro_box" else "repro_code"),
        # In a PDF the code goes to the next page and jamovi cuts the foot of the line before it (seen in
        # 28.21): the last line is an empty one, a space of no width.
        # ES: En un PDF el código pasa a la página siguiente y jamovi corta el pie de la línea anterior (visto en
        # la 28.21): la última línea es una vacía, un espacio sin ancho.
        "\u200b"))
}

# -----------------------------------------------------------------------------
# .nl_fill_rows()
# Fills a table that was laid out with the rows the user asked for. With fewer results the
# table is shortened; with none, it keeps one empty row over the note that says why.
# ES: Llena una tabla dispuesta con las filas pedidas. Si hay menos resultados, la tabla se
# acorta; si no hay ninguno, queda una fila vacía sobre la nota que dice por qué.
# -----------------------------------------------------------------------------
.nl_fill_rows <- function(table, values) {
    names <- vapply(table$columns, function(column) column$name, "")
    values <- values[intersect(names(values), names)]
    other <- nrow(values) != table$rowCount
    if (other)
        table$deleteRows()
    if (nrow(values) == 0)
        values <- values[NA_integer_, , drop = FALSE]
    for (i in seq_len(nrow(values))) {
        row <- .nl_blank(as.list(values[i, , drop = FALSE]))
        if (other) table$addRow(rowKey = i, values = row) else table$setRow(rowNo = i, values = row)
    }
}

# Titles of the columns class_1, class_2... added for each result: the ones left without a result are hidden.
# ES: Títulos de las columnas class_1, class_2...: las que se quedan sin resultado se ocultan.
.nl_name_columns <- function(table, titles) {
    names <- vapply(table$columns, function(column) column$name, "")
    for (name in grep("^class_[0-9]+$", names, value = TRUE)) {
        i <- as.integer(sub("class_", "", name, fixed = TRUE))
        column <- table$getColumn(name)
        if (i <= length(titles)) column$setTitle(titles[i]) else column$setVisible(FALSE)
    }
}

# What has no value is an empty cell: jamovi writes NaN for a missing number.
# ES: Lo que no tiene valor es una celda vacía: jamovi escribe NaN si falta un número.
.nl_blank <- function(values) lapply(values, function(x) if (is.na(x)) "" else x)

# A row for each result asked for, so that the table has its shape before the calculation.
# ES: Una fila por resultado pedido, para que la tabla tenga su forma antes del cálculo.
.nl_lay_rows <- function(table, n) for (i in seq_len(n)) table$addRow(rowKey = i)
