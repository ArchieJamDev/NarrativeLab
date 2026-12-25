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
# Synthetic example texts of the Data Library (data/*.csv).
# ES: Textos sintéticos de ejemplo de la biblioteca de datos (data/*.csv).
#
# Run from the root of the repository: Rscript data-raw/make_example_texts.R
# ES: Se ejecuta desde la raíz del repositorio.
#
# No text comes from a real person or from a published source. The sentences of
# data-raw/example-texts/ were written by an AI assistant (Claude, Anthropic) for this
# module, in Spanish and in English. The interviews are used as they were written; the
# open answers and the stories are assembled here, at random and with a fixed seed.
#
# ES: Ningún texto procede de una persona real ni de una fuente publicada. Las frases de
# data-raw/example-texts/ las escribió un asistente de IA (Claude, de Anthropic) para este
# módulo, en español y en inglés. Las entrevistas se usan tal como se escribieron; las
# respuestas abiertas y los relatos se arman aquí, al azar y con una semilla fija.
#
# Both languages come from one design: the same row has the same variables, the same
# topics and the same sentences, translated. The two files are therefore not two
# independent samples. The effects put in on purpose are described in data/README.md;
# whoever changes a number here must change it there.
#
# ES: Los dos idiomas salen de un solo diseño: la misma fila tiene las mismas variables,
# los mismos temas y las mismas frases, traducidas. No son, por tanto, dos muestras
# independientes. Los efectos introducidos a propósito se describen en data/README.md;
# quien cambie aquí un número debe cambiarlo allí.
# -----------------------------------------------------------------------------

example_languages <- c("es", "en")

# -----------------------------------------------------------------------------
# read_bank() / fill()
#
# A bank is a text file with sections, "[topic]", and one sentence per line. "{a|b|c}"
# is a place where one of the alternatives is chosen. The two languages must have the
# same sections, sentences and number of alternatives, or the design cannot be shared.
#
# ES: Un banco es un archivo con secciones, "[topic]", y una frase por línea. "{a|b|c}"
# es un lugar donde se elige una de las alternativas. Los dos idiomas deben tener las
# mismas secciones, frases y número de alternativas, o no pueden compartir el diseño.
# -----------------------------------------------------------------------------
read_bank <- function(dir, name) {
    banks <- lapply(stats::setNames(nm = example_languages), function(lang) {
        x <- readLines(file.path(dir, sprintf("%s_%s.txt", name, lang)), encoding = "UTF-8", warn = FALSE)
        x <- x[nzchar(x)]
        head <- grepl("^\\[.*\\]$", x)
        split(x[!head], factor(cumsum(head)[!head], labels = gsub("[][]", "", x[head])))
    })
    if (!identical(lapply(banks$es, slots), lapply(banks$en, slots)))
        stop("The Spanish and English banks of '", name, "' do not match.")
    banks
}

slots <- function(lines) unname(lapply(lines, function(line) {
    found <- regmatches(line, gregexpr("\\{[^}]*\\}", line))[[1]]
    lengths(strsplit(found, "|", fixed = TRUE))
}))

# One choice per slot, to use in both languages.
# ES: Una elección por hueco, para usarla en los dos idiomas.
choose_slots <- function(line)
    vapply(slots(line)[[1]], function(k) sample.int(k, 1L), integer(1))

fill <- function(line, choice) {
    place <- gregexpr("\\{[^}]*\\}", line)
    options <- strsplit(gsub("[{}]", "", regmatches(line, place)[[1]]), "|", fixed = TRUE)
    regmatches(line, place) <- list(mapply(function(o, i) o[i], options, choice))
    line
}

# n different sentences of a section: list(es = , en = ).
# ES: n frases distintas de una sección.
draw <- function(banks, section, n) {
    rows <- sample.int(length(banks$es[[section]]), n)
    choices <- lapply(banks$es[[section]][rows], choose_slots)
    lapply(banks, function(bank)
        unlist(Map(fill, bank[[section]][rows], choices), use.names = FALSE))
}

label <- function(x, lang, labels) unname(labels[[lang]][as.character(x)])

capital <- function(x) paste0(toupper(substr(x, 1, 1)), substring(x, 2))

synthetic <- c(es = "texto sint\u00e9tico", en = "synthetic text")

# -----------------------------------------------------------------------------
# Interviews: 8 caregivers, 8 answers each, one row per answer.
# ES: Entrevistas: 8 personas que cuidan a un familiar, 8 respuestas cada una, una fila
# por respuesta.
# -----------------------------------------------------------------------------
make_interviews <- function(dir) {
    worlds <- list(
        es = c(routine = "rutina", health = "sanidad", work = "trabajo", feelings = "sentimientos"),
        en = c(routine = "routine", health = "health care", work = "work", feelings = "feelings"))
    lapply(stats::setNames(nm = example_languages), function(lang) {
        x <- readLines(file.path(dir, sprintf("interviews_%s.txt", lang)), encoding = "UTF-8", warn = FALSE)
        head <- strsplit(sub("^## ", "", x[c(TRUE, FALSE)]), " ")
        id <- vapply(head, `[`, "", 1L)
        lives <- id %in% c("E01", "E02", "E03", "E04")
        out <- data.frame(
            synthetic[[lang]], id, stats::ave(seq_along(id), id, FUN = seq_along),
            ifelse(lives, c(es = "s\u00ed", en = "yes")[[lang]], "no"),
            label(vapply(head, `[`, "", 2L), lang, worlds), x[c(FALSE, TRUE)])
        names(out) <- list(
            es = c("origen", "participante", "turno", "convive", "mundo_introducido", "respuesta"),
            en = c("origin", "participant", "turn", "lives_with", "planted_world", "answer"))[[lang]]
        out
    })
}

# -----------------------------------------------------------------------------
# Open answers: 300 people on working from home, one row per person.
# ES: Respuestas abiertas: 300 personas sobre el trabajo desde casa, una fila por persona.
# -----------------------------------------------------------------------------
make_remote <- function(dir, n = 300L) {
    banks <- read_bank(dir, "remote")
    topics <- setdiff(names(banks$es), "family_no_children")
    age <- sample(20:71, n, replace = TRUE)
    children <- sample(c("yes", "no"), n, replace = TRUE)
    mode <- sample(c("remote", "hybrid"), n, replace = TRUE)
    # No effect: answers of the morning and of the afternoon are alike.
    # ES: Sin efecto: las respuestas de la mañana y de la tarde son equivalentes.
    session <- sample(c("morning", "afternoon"), n, replace = TRUE)
    repeater <- 137L
    mode[repeater] <- "hybrid"
    blank <- c(41L, 118L, 203L, 266L)

    logit <- cbind(family = 1.3 * (children == "yes"), isolation = 1.1 * (mode == "remote"),
                   technology = 0.7 * (age - 45) / 15, overload = 0, autonomy = 0)[, topics]
    weight <- exp(logit + stats::rnorm(length(logit), sd = 0.4))
    main <- character(n)
    share <- matrix(0, n, length(topics), dimnames = list(NULL, topics))
    text <- list(es = character(n), en = character(n))
    for (i in seq_len(n)) {
        main[i] <- sample(topics, 1L, prob = weight[i, ])
        size <- sample(3:6, 1L)
        other <- sample(topics, size, replace = TRUE, prob = weight[i, ])
        topic <- ifelse(stats::runif(size) < 0.7, main[i], other)
        share[i, ] <- tabulate(match(topic, topics), length(topics)) / size
        # Nobody without children talks about their children.
        # ES: Nadie sin hijos habla de sus hijos.
        blocks <- lapply(unique(topic), function(k) {
            section <- if (k == "family" && children[i] == "no") "family_no_children" else k
            draw(banks, section, sum(topic == k))
        })
        for (lang in example_languages)
            text[[lang]][i] <- paste(unlist(lapply(blocks, `[[`, lang)), collapse = " ")
    }
    # One person who repeats a word that hardly anybody else uses.
    # ES: Una persona que repite una palabra que casi nadie más usa.
    main[repeater] <- "technology"
    share[repeater, ] <- as.numeric(topics == "technology")
    for (lang in example_languages)
        text[[lang]][repeater] <- readLines(file.path(dir, sprintf("repeater_%s.txt", lang)),
                                            encoding = "UTF-8", warn = FALSE)
    satisfaction <- 55 + drop(share %*% c(family = 15, isolation = -30, technology = 0,
                                          overload = -35, autonomy = 35)[topics]) + stats::rnorm(n, sd = 10)
    satisfaction <- as.integer(pmin(100, pmax(0, round(satisfaction))))

    labels <- list(
        es = c(yes = "s\u00ed", no = "no", remote = "remoto", hybrid = "h\u00edbrido",
               morning = "ma\u00f1ana", afternoon = "tarde", family = "familia", isolation = "aislamiento",
               technology = "tecnolog\u00eda", overload = "sobrecarga", autonomy = "autonom\u00eda"),
        en = c(yes = "yes", no = "no", remote = "remote", hybrid = "hybrid",
               morning = "morning", afternoon = "afternoon", family = "family", isolation = "isolation",
               technology = "technology", overload = "overload", autonomy = "autonomy"))
    out <- lapply(stats::setNames(nm = example_languages), function(lang) {
        planted <- label(main, lang, labels)
        text[[lang]][blank] <- NA
        planted[blank] <- NA
        d <- data.frame(synthetic[[lang]], sprintf("R%03d", seq_len(n)), age, label(children, lang, labels),
                        label(mode, lang, labels), label(session, lang, labels), satisfaction, planted, text[[lang]])
        names(d) <- list(
            es = c("origen", "id", "edad", "hijos", "modalidad", "momento_encuesta", "satisfaccion",
                   "tema_introducido", "respuesta"),
            en = c("origin", "id", "age", "children", "work_mode", "survey_time", "satisfaction",
                   "planted_topic", "answer"))[[lang]]
        d
    })
    attr(out, "share") <- share
    out
}

# -----------------------------------------------------------------------------
# Stories: 120 people on the year they moved to another city, one row per person.
# ES: Relatos: 120 personas sobre el año en que se mudaron de ciudad, una fila por persona.
# -----------------------------------------------------------------------------
make_stories <- function(dir, n = 120L) {
    banks <- read_bank(dir, "stories")
    resources <- c("autonomy", "competence", "relatedness")
    path <- sample(rep(c("improves", "worsens"), length.out = n))
    main <- sample(rep(resources, length.out = n))
    negated <- sample(rep(c("yes", "no", "no"), length.out = n))
    amount <- integer(n)
    text <- list(es = character(n), en = character(n))
    connect <- list(es = c("Al principio ", "Con los meses "), en = c("At first ", "As the months went by, "))
    # The feelings of one part of the story, in one paragraph with its connector.
    # ES: Los sentimientos de una parte del relato, con su conector.
    part <- function(tone, which, with_negation) {
        s <- draw(banks, tone, sample(2:3, 1L))
        if (with_negation)
            s <- Map(c, s, draw(banks, paste0("negated_", setdiff(c("positive", "negative"), tone)), 1L))
        Map(function(x, lang) {
            x[-1] <- capital(x[-1])
            paste0(connect[[lang]][which], paste0(x, ".", collapse = " "))
        }, s, names(s))
    }
    for (i in seq_len(n)) {
        tones <- if (path[i] == "improves") c("negative", "positive") else c("positive", "negative")
        amount[i] <- sample(1:4, 1L)
        blocks <- c(list(draw(banks, "opening", 1L), part(tones[1], 1L, FALSE), draw(banks, main[i], amount[i])),
                    list(draw(banks, sample(setdiff(resources, main[i]), 1L), 1L)),
                    list(part(tones[2], 2L, negated[i] == "yes")))
        for (lang in example_languages)
            text[[lang]][i] <- paste(unlist(lapply(blocks, `[[`, lang)), collapse = " ")
    }
    wellbeing <- 2.7 + 1.2 * (path == "improves") + 0.4 * amount + stats::rnorm(n, sd = 0.6)
    wellbeing <- round(pmin(7, pmax(1, wellbeing)), 1)

    labels <- list(
        es = c(improves = "mejora", worsens = "empeora", yes = "s\u00ed", no = "no", autonomy = "autonom\u00eda",
               competence = "competencia", relatedness = "v\u00ednculo"),
        en = c(improves = "improves", worsens = "worsens", yes = "yes", no = "no", autonomy = "autonomy",
               competence = "competence", relatedness = "relatedness"))
    lapply(stats::setNames(nm = example_languages), function(lang) {
        d <- data.frame(synthetic[[lang]], sprintf("N%03d", seq_len(n)), label(path, lang, labels), wellbeing,
                        label(main, lang, labels), amount, label(negated, lang, labels), text[[lang]])
        names(d) <- list(
            es = c("origen", "id", "trayectoria", "bienestar", "recurso_introducido", "frases_recurso",
                   "emocion_negada", "relato"),
            en = c("origin", "id", "path", "wellbeing", "planted_resource", "resource_sentences",
                   "negated_emotion", "story"))[[lang]]
        d
    })
}

# -----------------------------------------------------------------------------
# All the files, each with a seed of its own, so that changing one does not change the
# others. The generator of the session is left as it was.
# ES: Todos los archivos, cada uno con su semilla, para que cambiar uno no cambie los
# demás. El generador de la sesión queda como estaba.
# -----------------------------------------------------------------------------
make_example_texts <- function(dir = file.path("data-raw", "example-texts")) {
    seeded <- function(seed, make)
        withr::with_seed(seed, make(dir), .rng_kind = "Mersenne-Twister",
                         .rng_normal_kind = "Inversion", .rng_sample_kind = "Rejection")
    interviews <- make_interviews(dir)
    remote <- seeded(20261225, make_remote)
    stories <- seeded(20261226, make_stories)
    list(narrativelab_entrevistas_es.csv = interviews$es, narrativelab_interviews_en.csv = interviews$en,
         narrativelab_respuestas_es.csv = remote$es, narrativelab_answers_en.csv = remote$en,
         narrativelab_relatos_es.csv = stories$es, narrativelab_stories_en.csv = stories$en)
}

# UTF-8 with a byte order mark: jamovi guesses the encoding from the first bytes of the
# file, and the mark leaves nothing to guess. Excel needs it too.
# ES: UTF-8 con marca de orden de bytes: jamovi deduce la codificación de los primeros
# bytes del archivo, y la marca no deja nada que deducir. Excel también la necesita.
write_example <- function(data, path) {
    quoted <- function(x) paste0("\"", gsub("\"", "\"\"", x, fixed = TRUE), "\"")
    cells <- lapply(data, function(x) ifelse(is.na(x), "", if (is.character(x)) quoted(x) else as.character(x)))
    lines <- c(paste(quoted(names(data)), collapse = ","), do.call(paste, c(unname(cells), sep = ",")))
    con <- file(path, open = "wb")
    on.exit(close(con))
    writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), con)
    writeLines(enc2utf8(lines), con, sep = "\n", useBytes = TRUE)
}

if (sys.nframe() == 0L) {
    files <- make_example_texts()
    dir.create("data", showWarnings = FALSE)
    for (name in names(files))
        write_example(files[[name]], file.path("data", name))
}
