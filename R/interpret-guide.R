# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# The advice, the conclusion, the Method paragraph and the code of the Method Guide.
# ES: El consejo, la conclusión, el párrafo de método y el código de la Guía de métodos.
# -----------------------------------------------------------------------------
.nl_read_guide <- function(say, txt, o, picked, facts, verdicts) {
    repeated <- if (!is.null(facts) && facts$moments > 1) say("guide_repeated", facts$moments)
    enough <- if (!is.null(facts)) names(verdicts)[verdicts == "fits"]
    .nl_paragraphs(say,
        list("lead_question", if (is.null(picked)) say("guide_none")
                              else c(say(paste0("guide_pick_", picked)),
                                     if (!is.null(facts)) say("guide_verdict", txt(paste0("name_", picked)), txt(verdicts[[picked]])),
                                     if (o$follow == "person" && picked %in% c("compare", "worlds", "topics")) say("guide_person"))),
        list("lead_texts", if (!is.null(facts)) c(say("guide_data", facts$documents, facts$people, as.integer(facts$middle)), repeated,
                                                  if (length(enough) > 0) say("guide_enough", .nl_and(say, unname(vapply(enough, function(x) txt(paste0("name_", x)), "")))))),
        list("lead_next", say(if (is.null(picked)) "guide_next_question" else if (is.null(facts)) "guide_next_texts" else "guide_next_open")))
}

.nl_conclude_guide <- function(say, txt, picked, facts, verdicts) {
    c(if (is.null(picked)) say("guide_close_none") else say("guide_close_pick", txt(paste0("name_", picked))),
      if (!is.null(facts) && !is.null(picked) && verdicts[[picked]] != "fits") say("guide_close_caution"),
      say("guide_close_limits"))
}

.nl_method_guide <- function(say, o, facts) {
    paste(c(say("guide_method", as.character(utils::packageVersion("NarrativeLab"))),
            if (!is.null(facts)) say("guide_method_data", facts$documents, facts$people, as.integer(facts$content)),
            say("guide_method_limits")), collapse = " ")
}

.nl_guide_code <- function(o) paste(c(
    "# The guide only counts words.",
    if (o$source == "box") "# The interviews of the box are not written here."
    else c(sprintf("text <- data[[%s]]", .nl_quote(if (is.null(o$text)) "text" else o$text)),
           "words <- quanteda::ntoken(quanteda::tokens(text, remove_punct = TRUE))",
           "c(texts = length(text), words = sum(words), middle = stats::median(words))")), collapse = "\n")
