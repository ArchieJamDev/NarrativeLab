# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# Method Guide: which analysis answers the question, what it needs and whether the texts in front are enough for it (R/guide.R). Without
# texts it shows the map and the advice; with them, it adds what they hold. It reads them and counts them: nothing of what they say is shown.
# ES: Guía de métodos: qué análisis responde la pregunta, qué necesita y si los textos que hay alcanzan. Sin textos muestra el mapa y los
# consejos; con ellos, añade lo que tienen. Los lee y los cuenta: no muestra nada de lo que dicen.
# -----------------------------------------------------------------------------
methodguideClass <- if (requireNamespace("jmvcore", quietly = TRUE)) R6::R6Class(
    "methodguideClass",
    inherit = methodguideBase,
    public = list(
        readDataset = function(headerOnly = FALSE) {
            if (length(self$options$varsRequired) == 0)
                return(data.frame())
            super$readDataset(headerOnly)
        },
        asSource = function() {
            source <- super$asSource()
            option <- self$options$option("transcripts")
            if (!nzchar(option$value))
                return(source)
            sub(option$valueAsSource, "\"...\"", source, fixed = TRUE)
        }
    ),
    private = list(

        .init = function() {
            o <- self$options
            lang <- .nl_lang(o)
            res <- self$results
            txt <- function(key) .nl_text(lang, "guide", key)
            .nl_show_guides(res, lang, "guide", list(guideChoose = c("guide_title", "guide_question", "guide_design", "guide_repeat",
                                                                     "guide_length", "guide_limits", "guide_read")))
            .nl_set_text(res$start, if (!.nl_has_texts(o)) txt("choose"))
            for (item in c("documents", "people", "moments", "words", "content", "middle", "segments"))
                res$facts$addRow(rowKey = item, values = list(item = txt(paste0("item_", item))))
            for (name in .nl_guide_analyses) {
                res$map$addRow(rowKey = name, values = list(analysis = txt(paste0("name_", name)), answers = txt(paste0("answers_", name)),
                                                            needs = txt(paste0("needs_", name))))
                res$mistakes$addRow(rowKey = name, values = list(analysis = txt(paste0("name_", name)), mistake = txt(paste0("mistake_", name)),
                                                                 instead = txt(paste0("instead_", name))))
            }
            if (!.nl_has_texts(o))
                res$facts$setVisible(FALSE)
        },

        .run = function() {
            o <- self$options
            lang <- .nl_lang(o)
            say <- .nl_say(lang)
            txt <- function(key) .nl_text(lang, "guide", key)
            res <- self$results
            facts <- NULL
            notices <- character()
            if (.nl_has_texts(o)) {
                read <- private$.read(lang)
                docs <- read$docs
                notices <- read$notices
                toks <- .nl_tokens(docs$text, TRUE)
                content <- quanteda::ntoken(.nl_drop_stop(toks, .nl_stopwords(o$language)))
                facts <- .nl_guide_facts(docs, unname(quanteda::ntoken(toks)), unname(content))
                for (key in names(facts))
                    res$facts$setRow(rowKey = key, values = list(value = facts[[key]]))
            }
            verdicts <- if (!is.null(facts)) .nl_guide_verdicts(facts, o$follow)
            for (name in .nl_guide_analyses)
                res$map$setRow(rowKey = name, values = list(verdict = if (is.null(facts)) "" else txt(verdicts[[name]])))
            .nl_insert_notices(res, o, notices)
            picked <- if (o$question == "any") (if (o$follow == "person") "followup") else o$question
            key <- c(if (is.null(picked)) txt("key_any") else sprintf(txt("key_pick"), txt(paste0("name_", picked))),
                     if (!is.null(facts)) sprintf(txt("key_data"), facts$documents, facts$people, as.integer(facts$content)))
            .nl_set_text(res$keySummary, key)
            .nl_set_text(res$advice, .nl_read_guide(say, txt, o, picked, facts, verdicts))
            .nl_close(res, say, .nl_conclude_guide(say, txt, picked, facts, verdicts), NULL, .nl_method_guide(say, o, facts))
            .nl_write(res$reproducibility, .nl_versions(list(source = o$source), lang))
            res$reproducibilityCode$setContent(.nl_guide_code(o))
        },

        # The documents, one per interview when there are moments, otherwise one per person.
        # ES: Los documentos: uno por entrevista si hay momentos; si no, uno por persona.
        .read = function(lang) {
            o <- self$options
            as <- list(source = o$source, text = o$text, docId = o$docId, moment = o$moment, dropInterviewer = o$dropInterviewer,
                       unit = if (o$source == "box" || !is.null(o$moment)) "interview" else "person")
            box <- if (o$source == "box") .nl_read_box(o, lang)
            .nl_read_corpus(as, self$data, lang, box, paired = TRUE)
        }
    )
)
