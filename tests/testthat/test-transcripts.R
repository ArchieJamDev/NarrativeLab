# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# The interviews of the box, from the pasted text to the results (R/transcripts.R,
# R/corpus-input.R).
# ES: Las entrevistas de la caja, del texto pegado a los resultados.
# -----------------------------------------------------------------------------
defaults <- NarrativeLab:::textdescOptions$new()
parse_box <- function(..., interviewer = defaults$interviewerLabels, participant = defaults$participantLabels,
                      drop_notes = TRUE, marks = FALSE) {
    box <- NarrativeLab:::.nl_transcripts(paste(c(...), collapse = "\n"), interviewer, participant, drop_notes)
    # Most tests look at the words; the mark between turns has a test of its own.
    # ES: Casi todas las pruebas miran las palabras; la marca entre turnos tiene la suya.
    if (!marks)
        for (side in c("said", "asked", "all"))
            box$interviews[[side]] <- gsub(" \u00b6 ", " ", box$interviews[[side]], fixed = TRUE)
    box
}
documents <- function(box, ...) NarrativeLab:::.nl_interview_documents(box$interviews, ...)
box_analysis <- function(text, data = data.frame(), save = FALSE, ...) {
    opts <- NarrativeLab:::textdescOptions$new(source = "box", transcripts = paste(text, collapse = "\n"), ...)
    if (save)
        opts$.__enclos_env__$private$..wordsOV$value <- list(value = TRUE, synced = FALSE)
    a <- NarrativeLab:::textdescClass$new(options = opts, data = data)
    a$init()
    a$run()
    a
}
notices <- function(a) vapply(Filter(function(x) inherits(x, "Notice"), a$results$items), function(x) x$content, "")
saved <- function(a) a$results$wordsOV$.__enclos_env__$private

two <- c("### P01 | antes", "E: \u00bfC\u00f3mo empez\u00f3?", "P: Al principio pens\u00e9 que ser\u00eda", "algo temporal.",
         "### P02 | antes", "E: \u00bfY usted?", "P: Yo trabajaba.",
         "### P01 | despu\u00e9s", "E: \u00bfY ahora?", "P: Ahora descanso m\u00e1s que antes.")

test_that("people, turns and interviews are read from the marks", {
    box <- parse_box(two)
    expect_equal(box$interviews$code, c("P01", "P02", "P01"))
    expect_equal(box$interviews$moment, c("antes", "antes", "despu\u00e9s"))
    expect_equal(box$interviews$said[1], "Al principio pens\u00e9 que ser\u00eda algo temporal.")
    expect_equal(box$interviews$asked[2], "\u00bfY usted?")
    expect_equal(box$speakers$role, c("interviewer", "participant"))
    expect_equal(box$speakers$turns, c(3, 3))
    expect_equal(sum(lengths(box$issues[c("before", "unlabelled", "unknown", "one_hash", "repeated", "both")])), 0)
})

test_that("a document is a person or an interview, and knows whose it is", {
    box <- parse_box(two)
    person <- documents(box)
    expect_equal(person$person, c("P01", "P02"))
    expect_match(person$text[1], "temporal.*descanso")
    interview <- documents(box, unit = "interview")
    expect_equal(interview$person, c("P01", "P02", "P01"))
    expect_equal(interview$moment, c("antes", "antes", "despu\u00e9s"))
    expect_no_match(paste(person$text, collapse = " "), "usted")
    expect_match(paste(documents(box, drop_interviewer = FALSE)$text, collapse = " "), "usted")
})

test_that("the phase of a session is kept, and numbered interviews go in their order", {
    box <- parse_box("### P01 | 10 | B", "P: uno", "### P01 | 2 | A", "P: dos tres", "### P01 | 1", "P: cuatro")
    expect_equal(box$interviews$moment, c("10", "2", "1"))
    expect_equal(box$interviews$phase, c("B", "A", ""))
    link <- NarrativeLab:::.nl_link(box$interviews, documents(box, unit = "interview"), "P01")
    expect_equal(link$columns, c("1", "2", "10"))
    expect_equal(link$rows, list(3L, 2L, 1L))
})

test_that("the ways in which transcripts write a label are read", {
    for (line in c("P: hola mundo", "P : hola mundo", "p: hola mundo", "P1: hola mundo", "P 2: hola mundo",
                   "P.- hola mundo", "P\thola mundo", "**P:** hola mundo", "**P**: hola mundo", "- P: hola mundo",
                   "\u2014P: hola mundo", "[00:01:02] P: hola mundo", "00:01:02 P: hola mundo", "P (0:03): hola mundo",
                   "P [00:01:02]: hola mundo", "Participante 3: hola mundo", "PARTICIPANTE: hola mundo",
                   "P01: hola mundo", "Entrevistada\nhola mundo", "Entrevistada   0:03\nhola mundo", "P:\nhola mundo")) {
        box <- parse_box("### P01", "E: uno", line, "E: dos")
        expect_equal(box$interviews$said, "hola mundo", info = line)
        expect_equal(box$interviews$asked, "uno dos", info = line)
    }
})

test_that("the labels are the user's: P can be the question", {
    text <- c("### P01", "P: \u00bfQu\u00e9 hace?", "R: Trabajo.")
    expect_equal(parse_box(text, interviewer = "P", participant = "R")$interviews$said, "Trabajo.")
    both <- parse_box(text, interviewer = "P:", participant = "R, P")
    expect_equal(both$issues$both, "p")
    expect_equal(both$interviews$said, "Trabajo.")
})

test_that("ordinary sentences with a colon are not taken for labels", {
    box <- parse_box("### P01", "E: uno", "P: Mi madre", "siempre dec\u00eda: hija, a las 7:30 en casa.",
                     "Eso era todo: nada m\u00e1s.")
    expect_equal(box$interviews$said,
                 "Mi madre siempre dec\u00eda: hija, a las 7:30 en casa. Eso era todo: nada m\u00e1s.")
    expect_equal(box$issues$unknown, integer())
})

test_that("every line that belongs to no one is reported with its number", {
    box <- parse_box("Estudio 1", "", "### P01", "Lugar: su casa", "E: uno", "P: dos", "# P02", "P: tres",
                     "Mar\u00eda: a", "P: b", "Mar\u00eda: c", "P: d", "Mar\u00eda: e")
    expect_equal(box$issues$before, 1)
    expect_equal(box$issues$unlabelled, 4)
    expect_equal(box$issues$one_hash, 7)
    expect_equal(box$issues$unknown, c(9, 11, 13))
})

test_that("a text without marks is one interview of the participant", {
    box <- parse_box("Nac\u00ed en un pueblo.", "Luego me fui.")
    expect_true(box$issues$no_head)
    expect_equal(box$interviews$said, "Nac\u00ed en un pueblo. Luego me fui.")
    expect_equal(box$interviews$said_turns, 1)
})

test_that("a double paste is joined and reported, another moment is another interview", {
    box <- parse_box("### P01", "P: uno", "### p01", "P: uno", "### P01 | 2", "P: dos", "### P01|2", "P: tres", "###", "P: x")
    expect_equal(box$issues$repeated, c("P01", "P01 | 2"))
    expect_equal(box$interviews$code, c("P01", "P01", "Interview 5"))
    expect_equal(box$issues$nameless, 1)
})

test_that("notes and times are not words, and subtitle files are read", {
    text <- c("### P01", "P: Bueno [risas] s\u00ed (00:01:02) claro.")
    expect_equal(parse_box(text)$interviews$said, "Bueno s\u00ed claro.")
    expect_equal(parse_box(text, drop_notes = FALSE)$interviews$said, "Bueno [risas] s\u00ed claro.")
    vtt <- c("### P01", "WEBVTT", "", "1", "00:00:01.000 --> 00:00:04.000", "E: Hola", "", "2",
             "00:00:05.000 --> 00:00:09.000", "P: Tengo 12", "12")
    expect_equal(parse_box(vtt)$interviews$said, "Tengo 12 12")
})

test_that("invisible characters and other line breaks do not change what is read", {
    clean <- parse_box("### P01", "E: uno", "P: dos tres")$interviews
    dirty <- "\ufeff### P01\r\nE:\u00a0uno\rP:\u200b dos\u2003tres\r\n"
    expect_equal(parse_box(dirty)$interviews, clean)
    latin <- iconv("### P01\nP: ni\u00f1o", "UTF-8", "windows-1252")
    Encoding(latin) <- "unknown"
    expect_equal(parse_box(latin)$interviews$said, "ni\u00f1o")
})

test_that("each interview goes to its row by the code of the person", {
    box <- parse_box(two)
    link <- function(unit, ...) NarrativeLab:::.nl_link(box$interviews, documents(box, unit), ...)
    person <- link("person", c("p02", " P01 ", "P09", NA))
    expect_equal(person$rows, list(c(2L, 1L, NA, NA)))
    expect_equal(person$no_text, "P09")
    # One row per person: a column per moment, for a repeated measures ANOVA.
    # ES: Una fila por persona: una columna por momento, para un ANOVA de medidas repetidas.
    wide <- link("interview", c("P02", "P01"))
    expect_equal(wide$columns, c("antes", "despu\u00e9s"))
    expect_equal(wide$rows, list(c(2L, 1L), c(NA, 3L)))
    # One row per interview: a single column.
    # ES: Una fila por entrevista: una sola columna.
    long <- link("interview", c("P01", "P01", "P02"), c("Antes", "Despu\u00e9s", "Antes"))
    expect_equal(long$rows, list(c(1L, 3L, 2L)))
    expect_equal(link("person", "P02")$no_row, "P01")
})

test_that("the analysis shows what was read and counts only the participant", {
    a <- box_analysis(two)
    table <- a$results$interviews$asDF
    expect_equal(table$person, c("P01", "P02", "P01"))
    expect_equal(table$saidWords, c(7, 2, 5))
    expect_equal(table$askedWords, c(2, 2, 2))
    expect_equal(as.list(a$results$corpus$asDF[1, ])[c("docs", "words")], list(docs = 2L, words = 14L))
    expect_equal(as.list(box_analysis(two, unit = "interview")$results$corpus$asDF[1, ])$docs, 3L)
    expect_equal(as.list(box_analysis(two, dropInterviewer = FALSE)$results$corpus$asDF[1, ])$words, 20L)
    expect_length(notices(a), 0)
})

test_that("interviews of one person are said not to be independent", {
    expect_match(notices(box_analysis(two, unit = "interview")), "3 interviews come from 2 people", all = FALSE)
})

test_that("the words are saved in one column per interview, or in one", {
    people <- data.frame(code = c("P02", "P01", "P03"), age = c(40, 50, 60), stringsAsFactors = FALSE)
    a <- box_analysis(two, people, save = TRUE, docId = "code", unit = "interview")
    expect_equal(saved(a)$.titles, c("Words: antes", "Words: despu\u00e9s"))
    expect_equal(saved(a)$.values, list(c(2, 7, NA), c(NA, 5, NA)))
    expect_match(notices(a), "P03", all = FALSE)
    a <- box_analysis(two, people, save = TRUE, docId = "code")
    expect_equal(saved(a)$.titles, "Words")
    expect_equal(saved(a)$.values, list(c(2, 12, NA)))
    expect_match(notices(box_analysis(two, save = TRUE)), "Participant ID", all = FALSE)
})

test_that("a column can hold several interviews of a person too", {
    data <- data.frame(id = c("A", "A", "A", "B"), when = c(1, 1, 2, 1), story = c("uno dos", "tres", "cuatro", "cinco seis"),
                       stringsAsFactors = FALSE)
    opts <- NarrativeLab:::textdescOptions$new(source = "column", text = "story", docId = "id", moment = "when", unit = "interview")
    opts$.__enclos_env__$private$..wordsOV$value <- list(value = TRUE, synced = FALSE)
    a <- NarrativeLab:::textdescClass$new(options = opts, data = data)
    a$init()
    a$run()
    expect_equal(saved(a)$.values, list(c(3, NA, 1, 2)))
    expect_match(notices(a), "3 interviews come from 2 people", all = FALSE)
    opts <- NarrativeLab:::textdescOptions$new(source = "column", text = "story", docId = "id", unit = "interview")
    a <- NarrativeLab:::textdescClass$new(options = opts, data = data)
    a$init()
    a$run()
    expect_match(notices(a), "Interview or Moment", all = FALSE)
})

test_that("no mistake in the box ends in an error of R", {
    cases <- list("###", "###\n###", "### P01", "### P01\nE: hola", ":", "|", "### |", "### | 2\nP: hola", "[", "P:", "[[[ ]",
                  "### P01\nP: 100% %s %d \\n <b>x</b> $1", "### (P01\nP: [a", strrep("a ", 20000), "\t\t", "####", "12", "### P01\n12:30",
                  "\u4f60\u597d", "### \U0001F600\nP: \U0001F600 hola", "-->\n### P\nWEBVTT")
    for (text in cases) for (unit in c("person", "interview")) {
        result <- tryCatch(box_analysis(text, unit = unit), error = identity)
        # The analysis only stops with one of its own two messages.
        # ES: El análisis solo se detiene con uno de sus dos mensajes.
        if (inherits(result, "error"))
            expect_match(conditionMessage(result), "^(The box has no words|No words are left)", info = substr(text, 1, 30))
        else
            expect_s3_class(result, "textdescClass")
    }
})

test_that("an empty box says what to do", {
    a <- box_analysis("  \n ")
    expect_match(a$results$start$content, "Paste your interviews")
    expect_false(a$results$interviews$visible)
    expect_false(a$results$speakers$visible)
})

test_that("only single words of the texts reach the results, in the list of frequent words and what is said of it", {
    a <- box_analysis(c(two, "P: xilofonista", "Mar\u00eda: xilofonista", "Mar\u00eda: b", "Mar\u00eda: c", "# xilofonista"),
                      showGuides = TRUE)
    items <- Filter(function(x) !x$name %in% c("terms", "keySummary", "termsReading", "termsPlotReading", "conclusion"), a$results$items)
    texts <- c(vapply(items, function(x) paste(utils::capture.output(print(x)), collapse = " "), ""), a$asSource())
    expect_false(any(grepl("xilofonista|temporal", texts)))
    expect_match(a$asSource(), 'transcripts = "..."', fixed = TRUE)
})

test_that("the equivalent R code gives the numbers of the table", {
    a <- box_analysis(two, unit = "interview", dropInterviewer = FALSE)
    withr::with_dir(withr::local_tempdir(), {
        writeLines(enc2utf8(two), "interviews.txt", useBytes = TRUE)
        lines <- strsplit(a$results$reproducibilityCode$content, "\n")[[1]]
        lines <- lines[seq_len(grep("^summary", lines) - 1)]
        counts <- eval(parse(text = lines), new.env(parent = globalenv()))
    })
    expect_equal(unname(counts), unname(unlist(a$results$corpus$asDF[1, c("docs", "words", "types", "kept", "keptTypes")])))
})

test_that("the example of the box holds the same words as the example data", {
    lines <- readLines(test_path("..", "..", "jamovi", "js", "example-interviews.js"), encoding = "UTF-8")
    files <- c(es = "narrativelab_entrevistas_es.csv", en = "narrativelab_interviews_en.csv")
    for (lang in names(files)) {
        start <- paste0("^    ", lang, ": ")
        text <- jsonlite::fromJSON(paste0("[", sub(",$", "", sub(start, "", grep(start, lines, value = TRUE))), "]"))
        data <- utils::read.csv(test_path("..", "..", "data", files[[lang]]), fileEncoding = "UTF-8-BOM", encoding = "UTF-8")
        box <- parse_box(text, marks = TRUE)
        expect_equal(nrow(box$interviews), 16)
        column <- NarrativeLab:::.nl_documents(data[[6]], data[[2]])
        expect_equal(documents(box)$text, column$text, info = lang)
        expect_equal(box$issues$unknown, integer())
    }
})

test_that("a box as full as jamovi allows is read in seconds", {
    turn <- c("E: \u00bfY c\u00f3mo fue eso?", paste("P:", strrep("palabra otra cosa m\u00e1s ", 20)))
    text <- unlist(lapply(1:110, function(i) c(sprintf("### P%03d", i), rep(turn, 17))))
    expect_gt(sum(nchar(text, "bytes")), 850000)
    expect_lt(system.time(parse_box(text))[["elapsed"]], 10)
})

test_that("whole words that can only be one side need not be in the boxes, and the boxes win", {
    text <- "### P01\nModerator: How are you?\nRespondent: Tired."
    read <- NarrativeLab:::.nl_transcripts(text, "E", "P")
    expect_equal(read$interviews$said, "Tired.")
    expect_equal(read$interviews$asked, "How are you?")
    swapped <- NarrativeLab:::.nl_transcripts(text, "Respondent", "Moderator")
    expect_equal(swapped$interviews$asked, "Tired.")
})

test_that("a mark separates the turns, and never the lines of one turn", {
    box <- parse_box("### P01", "E: Hola", "P: uno", "dos", "E: \u00bfY?", "P: tres", "### P02", "P: cuatro", marks = TRUE)
    expect_equal(box$interviews$said, c("uno dos \u00b6 tres", "cuatro"))
    expect_equal(box$interviews$all[1], "Hola \u00b6 uno dos \u00b6 \u00bfY? \u00b6 tres")
    expect_equal(unname(quanteda::ntoken(NarrativeLab:::.nl_tokens(box$interviews$said))), c(3, 1))
})
