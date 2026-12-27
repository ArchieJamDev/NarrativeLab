# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# Interviews pasted in the box of the panel.
# ES: Entrevistas pegadas en la caja del panel.
#
#   ### P01
#   E: How did you start caring for your mother?
#   P: At first I thought it would be temporary.
#
#   ### P01 | after
#   E: ...
#
# "##" or more opens an interview and gives the code of the person; after "|", which
# interview of that person it is (a number, "before", "after"), when there are several. A third
# part, "### P01 | 8 | B", is the phase of a single-case design, for the analysis of that name.
# A label at the start of a line says
# who speaks; the user writes the labels of each side, because "P:" is the participant in
# some transcripts and the question (pregunta) in others. A line without a label goes on
# with the turn above it. Nothing is dropped in silence: every line that cannot be given
# to someone is returned with its number, the one that the editor shows.
#
# This file does not depend on jmvcore: like corpus.R, it is tested on its own.
#
# ES: «##» o más abre una entrevista y da el código de la persona; tras «|», cuál de sus
# entrevistas es (un número, «antes», «después»), cuando hay varias. Una tercera parte,
# «### P01 | 8 | B», es la fase de un diseño de caso único, para el análisis de ese nombre.
# Una etiqueta al inicio de la línea dice
# quién habla; el usuario escribe las etiquetas de cada parte, porque «P:» es el participante
# en unas transcripciones y la pregunta en otras. Una línea sin etiqueta continúa el turno
# anterior. Nada se descarta en silencio: toda línea que no se puede asignar a alguien se
# devuelve con su número, el que muestra el editor.
# -----------------------------------------------------------------------------

# A time as transcription programs write it: 0:03, 00:12:33, 00:00:01.250.
# ES: Un tiempo como lo escriben los programas de transcripción.
.nl_time <- "[0-9]{1,2}:[0-9]{2}(?::[0-9]{2})?(?:[.,][0-9]{1,3})?"

# -----------------------------------------------------------------------------
# .nl_split_lines()
#
# The lines of the box, with the same numbers as in the editor. A tab is kept as one
# private character, because Word tables leave "E<tab>text" when they are pasted.
# ES: Las líneas de la caja, con los mismos números que en el editor. El tabulador se
# conserva como un carácter privado, porque las tablas de Word dejan «E<tab>texto».
# -----------------------------------------------------------------------------
.nl_split_lines <- function(x) {
    x <- paste(x, collapse = "\n")
    if (!validUTF8(x))
        x <- iconv(x, from = "windows-1252", to = "UTF-8", sub = " ")
    x <- gsub("\r\n?", "\n", enc2utf8(x), perl = TRUE)
    lines <- strsplit(x, "\n", fixed = TRUE)[[1]]
    .nl_clean_text(gsub("\t", "\uE000", lines, fixed = TRUE))
}

# -----------------------------------------------------------------------------
# .nl_speaker_labels() / .nl_speaker_role()
#
# The labels of a box, separated by commas, and the side each label belongs to:
# "interviewer", "participant" or NA. A label also stands for itself with a number
# (P1, E 2, Participant 3), except when the user wrote that number in the other box.
# ES: Las etiquetas de una casilla y la parte a la que pertenece cada una. Una etiqueta
# vale también con un número (P1, E 2, Participante 3), salvo que el usuario haya escrito
# ese número en la otra casilla.
# -----------------------------------------------------------------------------
.nl_speaker_labels <- function(x) {
    labels <- unlist(strsplit(tolower(.nl_clean_text(x)), "[,;]+"))
    labels <- sub("\\s*(:|\\.-)$", "", trimws(labels))
    unique(labels[nzchar(labels)])
}

.nl_speaker_role <- function(label, interviewer, participant, codes) {
    label <- tolower(label)
    stem <- sub("\\s*[0-9]{1,3}$", "", label)
    side <- function(x) ifelse(x %in% interviewer, "interviewer", ifelse(x %in% participant, "participant", NA))
    role <- side(label)
    role[is.na(role) & label %in% codes] <- "participant"
    role <- ifelse(is.na(role), side(stem), role)
    ifelse(is.na(role), unname(.nl_known_labels[stem]), role)
}

# Whole words that can only be one side. They are read without being in the boxes, whose
# lists must be short enough to be seen whole in the panel; what the user writes there wins.
# ES: Palabras completas que solo pueden ser de una parte. Se leen aunque no estén en las
# casillas, cuyas listas deben caber enteras en el panel; lo que escriba el usuario manda.
.nl_known_labels <- c(
    entrevistador = "interviewer", entrevistadora = "interviewer", interviewer = "interviewer",
    moderador = "interviewer", moderadora = "interviewer", moderator = "interviewer",
    pregunta = "interviewer", question = "interviewer",
    entrevistado = "participant", entrevistada = "participant", interviewee = "participant",
    participante = "participant", participant = "participant", respondent = "participant",
    respuesta = "participant", answer = "participant")

# -----------------------------------------------------------------------------
# .nl_transcripts()
#
# Input: text - the content of the box, one string or its lines; interviewer, participant -
#   the labels of each side, separated by commas; drop_notes - leave out what the
#   transcriber wrote in [square brackets]; unnamed - template of the code of a person
#   without one; by_phase - the same person and moment in another phase is another session.
# Output: list with
#   interviews  one row per interview: code, moment and phase ("" without one), turns of each side,
#               and the text of the participant (said), of the interviewer (asked) and of
#               both in their order (all);
#   speakers    one row per label found: label, role, turns;
#   issues      the numbers of the lines, or the codes, of each problem.
#
# ES: Entrada: el contenido de la caja; las etiquetas de cada parte; si se quitan las notas
# entre corchetes; y la plantilla del código de una persona sin código. Salida: una fila por
# entrevista, con sus turnos y sus textos; una fila por etiqueta encontrada; y los
# problemas, con sus números de línea o sus códigos.
# -----------------------------------------------------------------------------
.nl_transcripts <- function(text, interviewer, participant, drop_notes = TRUE,
                            unnamed = "Interview %d", by_phase = FALSE) {
    lines <- .nl_split_lines(text)
    interviewer <- .nl_speaker_labels(interviewer)
    participant <- .nl_speaker_labels(participant)
    both <- intersect(interviewer, participant)

    # What transcription programs add: subtitle headers, times, numbers of cues.
    # ES: Lo que añaden los programas de transcripción: cabeceras de subtítulos, tiempos y
    # números de cada subtítulo.
    arrow <- grepl(paste0("^", .nl_time, "\\s*-->"), lines, perl = TRUE)
    cue <- grepl("^[0-9]+$", lines) & c(arrow[-1], FALSE)
    lines[arrow | cue | lines == "WEBVTT"] <- ""
    lines <- sub(paste0("^[\\[(]?", .nl_time, "[\\])]?(?=\\s|\uE000|$)[-\\s\uE000]*"), "", lines, perl = TRUE)

    # Interviews. The same code with another moment is another interview of that person; the
    # same code and moment again may be a double paste: it is joined, and reported.
    # ES: Entrevistas. El mismo código con otro momento es otra entrevista de esa persona; el
    # mismo código y momento otra vez puede ser un pegado doble: se une y se avisa.
    is_head <- grepl("^#{2,}", lines)
    head <- trimws(gsub("^#+|[#:]+$|[*\uE000]", " ", trimws(lines[is_head])))
    parts <- strsplit(paste0(head, "|||"), "|", fixed = TRUE)
    part <- function(k) .nl_clean_text(vapply(parts, `[`, "", k))
    code <- part(1)
    moment <- part(2)
    phase <- part(3)
    nameless <- !nzchar(code)
    code[nameless] <- sprintf(unnamed, which(nameless))
    interview <- cumsum(is_head)
    no_head <- !any(is_head)
    if (no_head) {
        code <- sprintf(unnamed, 1L)
        moment <- phase <- ""
        interview <- rep(1L, length(lines))
    }
    # One spelling per person and per moment: the first one.
    # ES: Una sola forma de escribir cada persona y cada momento: la primera.
    code <- code[match(tolower(code), tolower(code))]
    moment <- moment[match(tolower(moment), tolower(moment))]
    # In a single case the sessions may be numbered again in each phase.
    # ES: En un caso único las sesiones pueden numerarse de nuevo en cada fase.
    phase <- phase[match(tolower(phase), tolower(phase))]
    key <- paste(code, moment, if (by_phase) phase else "", sep = "|")
    again <- duplicated(key)
    repeated <- unique(ifelse(nzchar(moment), paste(code, moment, sep = " | "), code)[again])
    inside <- interview > 0
    interview[inside] <- match(key, unique(key))[interview[inside]]
    code <- code[!again]
    moment <- moment[!again]
    phase <- phase[!again]

    # Labels: "E:", "E.-", "**E:**", "- E:", "E (00:12):", "E<tab>", or alone on their line.
    # ES: Etiquetas: con dos puntos, con punto y raya, en negrita, con guion, con el tiempo,
    # con tabulador, o solas en su línea.
    name <- "([\\p{L}][\\p{L}\\p{N} .'\u2019-]{0,39}?)"
    pattern <- paste0("^[-\u2013\u2014\u2022*_>\\s]*", name, "[*_\\s]*(?:[\\[(]?", .nl_time,
                      "[\\])]?)?[*_\\s]*(?:(?<![0-9]):|:(?![0-9]{2})|\\.[-\u2013\u2014]|\uE000)[*_\\s\uE000]*(.*)$")
    alone <- paste0("^[*_\\s]*", name, "[*_\\s\uE000]*(?:[\\[(]?", .nl_time, "[\\])]?)?[*_\\s]*$")
    label <- rep(NA_character_, length(lines))
    rest <- lines
    marked <- !is_head & grepl(pattern, lines, perl = TRUE)
    label[marked] <- trimws(sub(pattern, "\\1", lines[marked], perl = TRUE))
    rest[marked] <- sub(pattern, "\\2", lines[marked], perl = TRUE)
    role <- .nl_speaker_role(label, interviewer, participant, tolower(code))
    # Alone on its line, a label needs four letters or a time: "No" may be an answer.
    # ES: Sola en su línea, una etiqueta necesita cuatro letras o un tiempo: «No» puede ser
    # una respuesta.
    single <- !is_head & !marked & nzchar(lines) & grepl(alone, lines, perl = TRUE)
    timed <- single & grepl(paste0(.nl_time, "[\\])]?[*_\\s]*$"), lines, perl = TRUE)
    title <- trimws(sub(alone, "\\1", lines, perl = TRUE))
    single <- single & (timed | nchar(title) >= 4)
    single_role <- .nl_speaker_role(title, interviewer, participant, tolower(code))
    take <- single & !is.na(single_role)
    label[take] <- title[take]
    role[take] <- single_role[take]
    rest[take] <- ""
    # A short start that comes back at least three times looks like a label nobody declared.
    # ES: Un inicio corto que vuelve al menos tres veces parece una etiqueta sin declarar.
    guess <- ifelse(marked & is.na(role), tolower(label), ifelse(timed & !take, tolower(title), NA))
    guess <- as.character(guess)
    guess[!is.na(guess) & lengths(strsplit(guess, " ", fixed = TRUE)) > 3] <- NA
    times <- table(guess)
    unknown <- which(guess %in% names(times)[times >= 3])
    rest[is.na(role)] <- lines[is.na(role)]
    label[is.na(role)] <- NA

    # Who speaks in each line.
    # ES: Quién habla en cada línea.
    has_labels <- seq_along(code) %in% interview[!is.na(role)]
    speaker <- rep(NA_character_, length(lines))
    turn_start <- rep(FALSE, length(lines))
    now <- NA_character_
    last <- NA_character_
    for (i in seq_along(lines)) {
        if (is_head[i]) {
            now <- last <- NA_character_
        } else if (!is.na(role[i])) {
            now <- role[i]
            turn_start[i] <- !identical(last, tolower(label[i]))
            last <- tolower(label[i])
        }
        speaker[i] <- if (interview[i] > 0 && !has_labels[interview[i]]) "participant" else now
    }
    speaker[is_head | interview == 0] <- NA

    rest <- gsub(paste0("[\\[(]", .nl_time, "[\\])]"), " ", rest, perl = TRUE)
    if (drop_notes)
        rest <- gsub("\\[[^\\[\\]]*\\]", " ", rest, perl = TRUE)
    rest <- .nl_clean_text(gsub("\uE000", " ", rest, fixed = TRUE))
    filled <- nzchar(rest) & !is_head

    n <- length(code)
    of <- function(who) {
        here <- which(filled & speaker %in% who)
        # The lines of one turn are one text; between two turns goes the mark.
        # ES: Las líneas de un turno son un solo texto; entre dos turnos va la marca.
        turn <- cumsum(turn_start)[here]
        opens <- c(FALSE, diff(turn) > 0)[seq_along(here)]
        vapply(split(paste0(ifelse(opens, paste0(.nl_turn, " "), ""), rest[here], recycle0 = TRUE),
                     factor(interview[here], levels = seq_len(n))),
               function(x) sub(paste0("^", .nl_turn, " "), "", paste(x, collapse = " ")), "", USE.NAMES = FALSE)
    }
    turns <- function(who) tabulate(interview[turn_start & speaker %in% who], n)
    said <- of("participant")
    interviews <- data.frame(
        code = code, moment = moment, phase = phase, asked_turns = turns("interviewer"),
        said_turns = ifelse(has_labels, turns("participant"), as.integer(nzchar(said))),
        said = said, asked = of("interviewer"), all = of(c("participant", "interviewer")),
        stringsAsFactors = FALSE)
    known <- which(!is.na(role) & interview > 0)
    first <- known[!duplicated(tolower(label[known]))]
    speakers <- data.frame(
        label = label[first], role = role[first],
        turns = vapply(tolower(label[first]), function(x) sum(turn_start & tolower(label) %in% x), 1L,
                       USE.NAMES = FALSE),
        stringsAsFactors = FALSE)
    list(interviews = interviews, speakers = speakers,
         issues = list(
             no_head = no_head, nameless = sum(nameless), repeated = repeated, both = both,
             before = which(filled & interview == 0),
             unlabelled = which(filled & interview > 0 & is.na(speaker)),
             unknown = unknown,
             one_hash = which(grepl("^#(?!#)\\s*\\S+(\\s+\\S+){0,2}$", lines, perl = TRUE))))
}

# -----------------------------------------------------------------------------
# .nl_interview_documents()
#
# Input: interviews - from .nl_transcripts(); unit - "person" or "interview";
#   drop_interviewer - leave the turns of the interviewer out.
# Output: the documents, as .nl_documents() gives them (text, empty, no_id), with the person
#   and the moment of each one and `of`, the document of each interview (NA without text).
#   Someone who only has questions did not speak: they have no document either way.
# ES: Los documentos, como los da .nl_documents(), con la persona y el momento de cada uno.
# Quien solo tiene preguntas no habló: no tiene documento en ningún caso.
# -----------------------------------------------------------------------------
.nl_interview_documents <- function(interviews, unit = "person", drop_interviewer = TRUE) {
    spoke <- nzchar(interviews$said)
    text <- ifelse(spoke, if (drop_interviewer) interviews$said else interviews$all, "")
    docs <- .nl_documents(text, interviews$code, interviews$moment, unit)
    docs$of <- docs$row_doc
    docs$row_doc <- NULL
    docs
}

# -----------------------------------------------------------------------------
# .nl_link()
#
# Input: interviews, docs - from the two functions above; id, moment - the columns of the
#   data with the code of the person and, optionally, the interview.
# Output: list(rows, columns, no_row, no_text). `rows` has one column per variable to save
#   and one row per row of the data, with the document of each one (NA without one):
#   one column when a document is a person, or when the data say which interview each row
#   is; otherwise one column per moment, which is the layout that jamovi's repeated
#   measures ANOVA reads. `columns` holds the moment of each column ("" for a single one).
#   Capitals and spaces at the ends do not matter.
# ES: Une cada documento con su fila por el código. Si el documento es la entrevista y los
# datos no dicen cuál es cada fila, da una columna por momento, que es la forma que lee el
# ANOVA de medidas repetidas de jamovi. Las mayúsculas y los espacios de los extremos no
# importan.
# -----------------------------------------------------------------------------
.nl_link <- function(interviews, docs, id, moment = NULL) {
    norm <- function(x) tolower(.nl_clean_text(x))
    code <- norm(interviews$code)
    row <- norm(id)
    if (docs$unit == "person") {
        # The first interview of a person may be empty and the others not.
        # ES: La primera entrevista de una persona puede estar vacía y las demás no.
        full <- !is.na(docs$of)
        rows <- list(docs$of[full][match(row, code[full])])
        columns <- ""
    } else if (!is.null(moment)) {
        rows <- list(docs$of[match(paste(row, norm(moment), sep = "|"),
                                   paste(code, norm(interviews$moment), sep = "|"))])
        columns <- ""
    } else {
        columns <- .nl_moment_order(interviews$moment)
        rows <- lapply(columns, function(m) {
            here <- interviews$moment == m
            docs$of[here][match(row, code[here])]
        })
    }
    list(rows = rows, columns = columns,
         no_row = unique(interviews$code[!code %in% row]),
         no_text = unique(as.character(id)[nzchar(row) & !row %in% code]))
}

# The moments in the order of the texts or, when they are numbers, in theirs: 2 goes before 10.
# ES: Los momentos en el orden de los textos o, si son números, en el suyo: el 2 antes que el 10.
.nl_moment_order <- function(moment) {
    moment <- unique(moment)
    numbers <- suppressWarnings(as.numeric(sub(",", ".", moment, fixed = TRUE)))
    if (anyNA(numbers)) moment else moment[order(numbers)]
}
