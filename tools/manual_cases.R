# -----------------------------------------------------------------------------
# The solved cases of the manual (docs/manual/): each analysis on the example data, in the language asked for. Its findings and conclusion are
# the ones the manual quotes.
# ES: Los casos resueltos del manual: cada análisis con los datos de ejemplo, en el idioma pedido.
#
# Run from the root, with the module installed: LANGUAGE=es Rscript tools/manual_cases.R es
# -----------------------------------------------------------------------------
suppressMessages(library(NarrativeLab))
ns <- asNamespace("NarrativeLab")
language <- c(commandArgs(TRUE), "es")[1]
es <- language == "es"
read <- function(es_name, en_name) utils::read.csv(file.path("data", if (es) es_name else en_name), fileEncoding = "UTF-8-BOM", stringsAsFactors = TRUE)
answers <- read("narrativelab_respuestas_es.csv", "narrativelab_answers_en.csv")
interviews <- read("narrativelab_entrevistas_es.csv", "narrativelab_interviews_en.csv")
stories <- read("narrativelab_relatos_es.csv", "narrativelab_stories_en.csv")
sessions <- read("narrativelab_sesiones_es.csv", "narrativelab_sessions_en.csv")
pick <- function(a, b) if (es) a else b
js <- paste(readLines("jamovi/js/example-dictionaries.js", encoding = "UTF-8"), collapse = "\n")
dictionary <- sub(paste0("(?s).*\\b", language, ": `(.*?)`.*"), "\\1", js, perl = TRUE)
constructs <- if (es) {
    list(list(name = "Autonomía", words = "decid*, eleg*, elij*, escog*, libertad"),
         list(name = "Competencia", words = "aprend*, logr*, resolv*, resuelv*, consegu*, consig*"),
         list(name = "Vínculo", words = "amig*, vecin*, familia, compañer*"))
} else {
    list(list(name = "Autonomy", words = "decid*, choos*, chose, freedom"),
         list(name = "Competence", words = "learn*, achiev*, solv*, managed"),
         list(name = "Relatedness", words = "friend*, neighbo*, family, colleague*"))
}

cases <- list(
    methodguide = list(answers, list(source = "column", text = pick("respuesta", "answer"), docId = "id", language = language, question = "topics")),
    textdesc = list(answers, list(source = "column", text = pick("respuesta", "answer"), docId = "id", language = language,
                                  group = pick("modalidad", "work_mode"), showReading = TRUE)),
    wordcontext = list(interviews, list(source = "column", text = pick("respuesta", "answer"), docId = pick("participante", "participant"),
                                        language = language, search = pick("noche*", "night*"))),
    comparegroups = list(answers, list(source = "column", text = pick("respuesta", "answer"), docId = "id", language = language,
                                       group = pick("modalidad", "work_mode"))),
    lexicalworlds = list(interviews, list(source = "column", text = pick("respuesta", "answer"), docId = pick("participante", "participant"),
                                          language = language, classes = 4)),
    topics = list(answers, list(source = "column", text = pick("respuesta", "answer"), docId = "id", language = language,
                                group = pick("modalidad", "work_mode"), topics = pick(5, 6))),
    constructs = list(stories, list(source = "column", text = pick("relato", "story"), docId = "id", language = language,
                                    group = pick("trayectoria", "path"), constructs = constructs)),
    emotions = list(stories, list(source = "column", text = pick("relato", "story"), docId = "id", language = language,
                                  group = pick("trayectoria", "path"), dictionary = dictionary)),
    singlecase = list(sessions, list(source = "column", text = pick("diario", "diary"), docId = pick("caso", "case"), language = language,
                                     moment = pick("semana", "week"), phase = pick("fase", "phase"), categoryName = pick("Malestar", "Distress"),
                                     categoryWords = pick("agobi*, insomnio, ansiedad, angusti*, cansancio, agotamiento, tensión, llor*, lloré, miedo, preocup*, presión, irritable, desbord*",
                                                          "overwhelm*, insomnia, anxi*, anguish, exhaust*, tension, cried, afraid, worry, pressure, irritable"),
                                     direction = "down", randomStart = TRUE)))

for (name in names(cases)) {
    a <- ns[[paste0(name, "Class")]]$new(options = do.call(ns[[paste0(name, "Options")]]$new, cases[[name]][[2]]), data = cases[[name]][[1]])
    a$init()
    a$run()
    cat("\n################", name, "\n")
    for (item in a$results$items)
        if (item$visible && (item$name %in% c("keySummary", "conclusion") || inherits(item, "Notice")))
            cat("\n", item$content, "\n", sep = "")
}
