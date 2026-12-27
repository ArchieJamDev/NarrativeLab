# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# What the analyses that give each text a score have in common in jamovi: the moments, what separates the bars, the table and the plot of
# the differences, and the saved columns. Used by Topics and Variables and by Guided Constructs.
# ES: Lo que tienen en común en jamovi los análisis que dan a cada texto una puntuación: los momentos, lo que separa las barras, la
# tabla y el gráfico de las diferencias, y las columnas guardadas. Lo usan Temas y variables y Constructos guiados.
#
# `self` is the analysis: these functions read its options and write in its results, which have the same names in both.
# ES: `self` es el análisis: estas funciones leen sus opciones y escriben en sus resultados, que se llaman igual en ambos.
# -----------------------------------------------------------------------------

# The interviews in their order, when each document is one of them. box - .nl_read_box(), or NULL.
# ES: Las entrevistas en su orden, cuando cada documento es una de ellas.
.nl_interview_moments <- function(o, box, data) {
    if (o$unit != "interview")
        return(character())
    moment <- if (!is.null(box)) box$interviews$moment
        else if (!is.null(o$moment) && !is.null(o$docId)) levels(as.factor(data[[o$moment]]))
    .nl_moment_order(moment[nzchar(moment)])
}
.nl_moment_of <- function(corpus) factor(corpus$docs$moment, .nl_moment_order(corpus$docs$moment[nzchar(corpus$docs$moment)]))

# What separates the bars: the group or, without one, the moment.
# ES: Lo que separa las barras: el grupo o, si no lo hay, el momento.
.nl_bar_level <- function(o, data, corpus) {
    if (!is.null(o$group) && !is.null(corpus$input$rows))
        return(.nl_doc_groups(data[[o$group]], corpus$input$rows, length(corpus$words))$group)
    if (o$unit == "interview")
        .nl_moment_of(corpus)
}

# -----------------------------------------------------------------------------
# .nl_fill_effects()
#
# Which scores go with the variables of the people or with time, tested by people (R/effects.R).
# Input: scores - documents by topics or constructs; names - the variables; moments - .nl_interview_moments(); kinds - how each score is
#   called in the table; labels - and in the plot; section - of the texts, for what is called a topic or a construct.
# Output: list(rows, people, dropped, notices, time); rows is NULL when nothing is tested.
# ES: Qué puntuaciones van con las variables de las personas o con el tiempo, probado por personas. rows es NULL si no se prueba nada.
# -----------------------------------------------------------------------------
.nl_fill_effects <- function(self, lang, corpus, scores, names, moments, kinds, labels, section = "topics", shaky = character()) {
    txt <- function(key) .nl_text(lang, "topics", key)
    o <- self$options
    res <- self$results
    hide <- function(notices = NULL) {
        for (name in c("effects", "effectsPlot", "effectsPlotReading"))
            res[[name]]$setVisible(FALSE)
        list(notices = notices)
    }
    if (!isTRUE(o$showEffects) || (length(names) == 0 && length(moments) < 2))
        return(hide())
    if (length(names) > 0 && is.null(corpus$input$rows) && length(moments) < 2)
        return(hide(.nl_text(lang, "textdesc", "group_needs_id")))
    made <- res$effects$state
    if (is.null(made)) {
        made <- .nl_effects(scores, corpus$people, .nl_doc_variables(self$data, names, corpus$input$rows, length(corpus$words)),
                            if (length(moments) > 1) .nl_moment_of(corpus), isTRUE(o$interaction), o$shuffles, o$seed, o$ciWidth)
        res$effects$setState(made)
    }
    notices <- vapply(made$why, function(why) txt(paste0("why_", why)), "")
    if (is.null(made$rows))
        return(hide(notices))
    time <- if (o$source == "box" || is.null(o$moment)) txt("time") else o$moment
    rows <- .nl_effect_names(made$rows, txt, time)
    shown <- data.frame(variable = rows$variable_shown, class = kinds[rows$score], rows[c("contrast", "estimate", "lower", "upper", "p", "adjusted")])
    .nl_fill_rows(res$effects, shown)
    res$effects$setNote("points", .nl_text(lang, section, "points_note"))
    if (any(!is.na(rows$spread) | !is.na(rows$with_spread)))
        res$effects$setNote("sd", txt("sd_note"))
    res$effects$setNote("test", paste(sprintf(txt("test_note"), o$shuffles), .nl_text(lang, "corpus", "family_note")))
    res$effects$setNote("person", .nl_text(lang, "corpus", "person_mean_note"))
    # Parts of a whole, and which of them did not hold when the calculation was repeated.
    # ES: Partes de un todo, y cuáles no se sostuvieron al repetir el cálculo.
    if (section != "emotions")
        res$effects$setNote("composition", .nl_text(lang, "corpus", "composition_note"))
    if (length(shaky) > 0)
        res$effects$setNote("unsteady", sprintf(.nl_text(lang, "corpus", "unsteady_note"), paste(shaky, collapse = ", ")))
    if (any(rows$kind == "change"))
        res$effects$setNote("change", txt("change_note"))
    if (made$dropped > 0)
        res$effects$setNote("dropped", sprintf(txt("dropped"), made$dropped, made$people))
    panels <- unique(paste0(rows$variable_shown, ": ", rows$contrast))
    if (isTRUE(o$plotEffects)) {
        rows$panel <- factor(paste0(rows$variable_shown, ": ", rows$contrast), panels)
        rows$verdict <- factor(rows$adjusted <= 0.05, c(TRUE, FALSE), c(txt("differs"), txt("not_clear")))
        drawn <- rows[as.integer(rows$panel) <= 8, c("estimate", "lower", "upper", "score", "verdict", "panel")]
        drawn$panel <- droplevels(drawn$panel)
        res$effectsPlot$setSize(640, 90 + min(length(panels), 8) * (54 + 24 * length(labels)))
        res$effectsPlot$setState(list(rows = drawn, names = labels, label = txt("points_axis")))
    }
    c(made[c("people", "dropped")], list(rows = rows, notices = notices, time = time))
}

# -----------------------------------------------------------------------------
# .nl_save_scores()
#
# The columns of the data set, aligned on jamovi's own row numbers.
# Input: saved - for each output, list(values: documents by columns; titles; long: what each column is; type: "nominal" or "continuous").
# ES: Las columnas de los datos, alineadas con los números de fila de jamovi.
# -----------------------------------------------------------------------------
.nl_save_wanted <- function(self, names) Filter(function(name) isTRUE(self$results[[name]]$enabled), names)
.nl_save_scores <- function(self, lang, corpus, saved) {
    input <- corpus$input
    if (is.null(input$rows))
        return(invisible())
    named <- ifelse(nzchar(input$columns), input$columns, .nl_text(lang, "textdesc", "words_unmarked"))
    for (name in .nl_save_wanted(self, names(saved))) {
        output <- self$results[[name]]
        if (!output$isNotFilled())
            next
        one <- saved[[name]]
        each <- expand.grid(value = seq_along(one$titles), column = seq_along(named))
        shown <- if (length(named) == 1) one$titles[each$value]
            else sprintf(.nl_text(lang, "textdesc", "save_of"), one$titles[each$value], named[each$column])
        n <- nrow(each)
        output$set(as.list(seq_len(n)), shown, rep(one$long, n), rep(one$type, n))
        output$setRowNums(rownames(self$data))
        for (i in seq_len(n))
            output$setValues(index = i, .nl_to_rows(one$values[, each$value[i]], input$rows[[each$column[i]]]))
    }
}

# The equivalent R code of the test by people.
# ES: El código R equivalente de la prueba por personas.
.nl_effects_code <- function(o, names) if (isTRUE(o$showEffects) && (length(names) > 0 || o$unit == "interview")) c(
    if (length(names) > 0) c(
        if (o$source == "box") c("# data: the data set, with the columns of this analysis", sprintf(
            "rows <- NarrativeLab:::.nl_link(\n  box$interviews, docs, data[[%s]])$rows", .nl_quote(o$docId)))
        else "rows <- list(docs$row_doc)",
        sprintf("variables <- NarrativeLab:::.nl_doc_variables(\n  data, c(%s),\n  rows, length(docs$text))",
                paste(vapply(names, .nl_quote, ""), collapse = ",\n          "))),
    sprintf("NarrativeLab:::.nl_effects(\n  scores, people, %s,\n  moment = %s, interaction = %s,\n  shuffles = %d, seed = %d, width = %s)$rows",
            if (length(names) > 0) "variables" else "NULL", if (o$unit == "interview") "factor(docs$moment)" else "NULL",
            isTRUE(o$interaction), o$shuffles, o$seed, format(o$ciWidth)))
