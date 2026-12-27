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
# Compare Groups analysis.
# ES: Análisis de Comparar grupos.
#
# Which words tell groups of people apart, or the interviews of the same people, and by how much.
# The people are the unit of every test (R/compare.R).
# ES: Qué palabras distinguen a grupos de personas, o a las entrevistas de las mismas personas, y
# cuánto. Las personas son la unidad de todas las pruebas (R/compare.R).
#
# Workflow
# 1. Lay out the tables from the options and the levels
# 2. Read and prepare the corpus: a document is a person (groups) or an interview (moments)
# 3. Leave out the documents and the groups that cannot be compared, and say which
# 4. Compare the words, and the groups as a whole
# 5. Write the report text and the reproducibility record
#
# ES: Flujo: disponer las tablas; preparar el corpus (un documento es una persona o una
# entrevista); apartar lo que no se puede comparar y decirlo; comparar las palabras y los grupos
# enteros; y escribir el informe.
# -----------------------------------------------------------------------------
comparegroupsClass <- if (requireNamespace("jmvcore", quietly = TRUE)) R6::R6Class(
    "comparegroupsClass",
    inherit = comparegroupsBase,
    public = list(
        # Before a column is chosen no variable is required, and jmvcore fails to read a
        # data set without columns (found in ItemSemanticLab): an empty one is returned.
        # ES: Antes de elegir una columna no se requiere ninguna variable, y jmvcore falla
        # al leer un conjunto de datos sin columnas (visto en ItemSemanticLab): se
        # devuelve uno vacío.
        readDataset = function(headerOnly = FALSE) {
            if (length(self$options$varsRequired) == 0)
                return(data.frame())
            super$readDataset(headerOnly)
        },
        # jamovi's syntax mode writes the value of every option: the interviews are left out,
        # so that copying the syntax never copies them.
        # ES: El modo sintaxis de jamovi escribe el valor de cada opción: se quitan las
        # entrevistas, para que copiar la sintaxis nunca las copie.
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
            txt <- function(key) .nl_text(lang, "compare", key)
            res <- self$results
            missing <- private$.missing()
            several <- is.null(missing) && length(private$.levels(lang)) > 2
            .nl_show_guides(res, lang, "compare", list(
                guideWords = c("guide_words_title", "guide_three", "guide_ratio", "guide_interval", "guide_p", "guide_people",
                               "guide_example", "guide_zero", "guide_no_difference", if (several) "guide_rest",
                               if (isTRUE(o$plotRatio)) "guide_ratio_plot", if (isTRUE(o$plotEffect)) "guide_effect_plot",
                               if (isTRUE(o$showKeyness)) "guide_keyness", if (isTRUE(o$showInterpretation)) "guide_sets",
                               if (private$.within()) "guide_conclude_moments" else "guide_conclude_groups", "guide_mistake",
                               "guide_words_matter", "guide_words_report"),
                guideSimilarity = c("guide_similarity_title", "guide_cosine", "guide_shuffled", "guide_distance",
                                    if (several && isTRUE(o$plotSimilarity)) "guide_map", "guide_similarity_mistake",
                                    "guide_similarity_report")))
            .nl_set_text(res$start, if (!is.null(missing))
                if (missing %in% c("choose", "choose_box")) .nl_text(lang, "corpus", missing) else txt(missing))
            if (!is.null(missing)) {
                for (name in c("guideWords", "guideSimilarity", "keySummary", "choicesGuide", "groups", "words",
                               "ratioPlot", "ratioPlotReading", "effectPlot", "effectPlotReading", "passages", "wordsReading",
                               "similarity", "similarityPlot", "similarityPlotReading", "similarityReading", "conclusion", "method", "reproducibility", "reproducibilityCode"))
                    res[[name]]$setVisible(FALSE)
                return()
            }
            res$words$getColumn("adjusted")$setVisible(o$adjust != "none")
            private$.layOut(lang, private$.levels(lang))
        },

        .run = function() {
            if (!is.null(private$.missing()))
                return()
            o <- self$options
            lang <- .nl_lang(o)
            corpus <- .nl_prepare_corpus(private$.corpusOptions(), self$data, lang, private$.readBox(lang), private$.within())
            corpus$names <- .nl_doc_names(corpus$input, self$data, lang)
            corpus <- private$.chooseDocuments(lang, corpus)
            private$.layOut(lang, levels(corpus$level))
            private$.fillGroups(lang, corpus)
            private$.checkpoint()
            terms <- .nl_ngrams(corpus$padded, o$ngram, corpus$stop_words)
            corpus$counts <- quanteda::dfm(terms, tolower = FALSE)[corpus$keep, ]
            # Kept with the table: showing one more plot does not shuffle everything again.
            # What is saved names each word by its place, so that the file does not hold words that the table does not show.
            # ES: Se guarda con la tabla: mostrar un gráfico más no vuelve a barajar todo. Lo guardado nombra cada
            # palabra por su lugar, para que el archivo no lleve palabras que la tabla no muestra.
            names <- quanteda::featnames(corpus$counts)
            found <- self$results$words$state
            if (!is.null(found)) {
                found$words$term <- names[found$words$term]
            } else {
                found <- .nl_compare(corpus$counts, corpus$words, corpus$people, corpus$level, private$.within(), o$minCount,
                                     o$minPeople, o$adjust, o$ciWidth / 100, o$shuffles, o$seed,
                                     checkpoint = function() private$.checkpoint())
                kept <- found
                kept$words$term <- match(found$words$term, names)
                self$results$words$setState(kept)
            }
            if (nrow(found$words) > 0)
                corpus$portraits <- .nl_portraits(corpus$counts, corpus$people, corpus$level, found$words)
            findings <- private$.fillWords(lang, corpus, found)
            private$.checkpoint()
            findings <- c(findings, private$.fillSimilarity(lang, corpus, found$words))
            .nl_insert_notices(self$results, o, c(corpus$notices, private$.warnings(lang, found)))
            private$.fillReport(lang, corpus, found, findings)
        },

        .within = function() self$options$compare == "moments",

        # The options of the corpus, with the document that this comparison needs.
        # ES: Las opciones del corpus, con el documento que necesita esta comparación.
        .corpusOptions = function() {
            names <- c("source", "transcripts", "interviewerLabels", "participantLabels", "dropInterviewer", "dropNotes",
                       "text", "docId", "moment", "language", "removeStop", "removeNumbers", "extraStop", "keepWords")
            out <- lapply(stats::setNames(names, names), function(name) self$options[[name]])
            out$unit <- if (private$.within()) "interview" else "person"
            out
        },

        # What the user still has to choose: the key of its sentence, or NULL.
        # ES: Lo que falta por elegir: la clave de su frase, o NULL.
        .missing = function() {
            o <- self$options
            if (!.nl_has_texts(o))
                return(if (o$source == "box") "choose_box" else "choose")
            if (private$.within())
                return(if (o$source == "column" && (is.null(o$docId) || is.null(o$moment))) "choose_moment")
            if (is.null(o$group))
                return("choose_group")
            if (o$source == "box" && is.null(o$docId))
                return("choose_id")
            NULL
        },

        # The interviews of the box, read once per run; NULL when the texts are a column.
        # ES: Las entrevistas de la caja, leídas una vez por ejecución; NULL con una columna.
        .box = NULL,
        .readBox = function(lang) {
            if (self$options$source != "box")
                return(NULL)
            if (is.null(private$.box))
                private$.box <- .nl_read_box(self$options, lang)
            private$.box
        },

        # The groups or moments, known before any calculation.
        # ES: Los grupos o momentos, que se conocen antes de calcular.
        .levels = function(lang) {
            o <- self$options
            if (!private$.within())
                return(levels(as.factor(self$data[[o$group]])))
            box <- private$.readBox(lang)
            moment <- if (is.null(box)) levels(as.factor(self$data[[o$moment]])) else box$interviews$moment
            .nl_moment_order(moment[nzchar(moment)])
        },

        # ---------------------------------------------------------------------
        # The rows and the names of the columns. With two levels the columns carry their names;
        # with more, each one is compared with the rest.
        # ES: Las filas y los nombres de las columnas. Con dos niveles las columnas llevan sus
        # nombres; con más, cada uno se compara con el resto.
        # ---------------------------------------------------------------------
        .layOut = function(lang, levels) {
            txt <- function(key) .nl_text(lang, "compare", key)
            res <- self$results
            two <- length(levels) == 2
            sides <- if (two) private$.sides(levels) else c(txt("in_it"), txt("in_rest"))
            if (private$.lastFirst(levels))
                sides <- rev(sides)
            for (name in c("rate", "people")) {
                res$words$getColumn(paste0(name, "_a"))$setTitle(sides[1])
                res$words$getColumn(paste0(name, "_b"))$setTitle(sides[2])
            }
            res$words$getColumn("contrast")$setVisible(!two)
            res$words$getColumn("lower")$setSuperTitle(sprintf(txt("interval"), format(self$options$ciWidth)))
            res$words$getColumn("upper")$setSuperTitle(sprintf(txt("interval"), format(self$options$ciWidth)))
            if (length(levels) < 3)
                for (name in c("similarityPlot", "similarityPlotReading"))
                    res[[name]]$setVisible(FALSE)
            private$.sizePlots(levels)
            for (table in list(res$groups, res$words, res$similarity, res$passages))
                table$deleteRows()
            .nl_lay_rows(res$groups, length(levels))
            .nl_lay_rows(res$words, self$options$topWords * if (two) 1 else length(levels))
            .nl_lay_rows(res$similarity, length(levels) * (length(levels) - 1) / 2)
            .nl_lay_rows(res$passages, 5 * length(levels))
        },

        # The two sides of a comparison, the one that a positive difference favours first: the
        # first group or, between moments, the last one, so that positive is an increase.
        # ES: Los dos lados, primero el que favorece una diferencia positiva: el primer grupo o,
        # entre momentos, el último, para que positivo sea un aumento.
        .sides = function(levels) if (private$.within()) rev(levels) else levels,

        # In the table the moments go in their order, although the difference is counted from the last one.
        # ES: En la tabla los momentos van en su orden, aunque la diferencia se cuente desde el último.
        .lastFirst = function(levels) private$.within() && length(levels) == 2,

        # Room for the names of every panel, two panels in a row.
        # ES: Sitio para los nombres de todos los paneles, dos paneles por fila.
        .sizePlots = function(levels) {
            two <- length(levels) == 2
            rows <- if (two) 1 else ceiling(length(levels) / 2)
            names <- max(6, min(if (two) 25 else 10, self$options$topWords))
            self$results$ratioPlot$setSize(640, 100 + rows * (40 + 23 * names))
            self$results$effectPlot$setSize(640, if (two) 460 else 100 + rows * 260)
        },

        # ---------------------------------------------------------------------
        # The documents that can be compared: with a group, in a group of two people or more
        # and, between moments, of people with more than one.
        # ES: Los documentos que se pueden comparar: con grupo, en un grupo de dos personas o más y,
        # entre momentos, de personas con más de uno.
        # ---------------------------------------------------------------------
        .chooseDocuments = function(lang, corpus) {
            txt <- function(key) .nl_text(lang, "compare", key)
            o <- self$options
            levels <- private$.levels(lang)
            notices <- corpus$notices
            if (private$.within()) {
                level <- factor(corpus$docs$moment, levels)
                if (anyNA(level))
                    notices <- c(notices, sprintf(txt("no_moment"), sum(is.na(level))))
                several <- tapply(!is.na(level), corpus$people, sum) > 1
                alone <- !is.na(level) & !several[corpus$people]
                if (any(alone))
                    notices <- c(notices, sprintf(txt("one_moment"), sum(alone)))
                level[alone] <- NA
            } else {
                found <- .nl_doc_groups(self$data[[o$group]], corpus$input$rows, length(corpus$words))
                level <- factor(as.character(found$group), levels)
                if (found$mixed > 0)
                    notices <- c(notices, sprintf(txt("mixed"), found$mixed))
                if (anyNA(level))
                    notices <- c(notices, sprintf(txt("no_group"), sum(is.na(level))))
            }
            level[corpus$words == 0] <- NA
            size <- table(level)
            small <- names(size)[size == 1]
            if (length(small) > 0)
                notices <- c(notices, sprintf(txt("small_group"), .nl_enumerate(small, lang)))
            level[as.character(level) %in% small] <- NA
            level <- droplevels(level)
            if (private$.within()) {
                several <- tapply(!is.na(level), corpus$people, sum) > 1
                level[!several[corpus$people]] <- NA
                level <- droplevels(level)
            }
            if (nlevels(level) < 2)
                jmvcore::reject(txt(if (private$.within()) "need_two_moments" else "need_two_groups"))
            keep <- which(!is.na(level))
            corpus$keep <- keep
            corpus$all <- corpus[c("docs", "people", "input", "stop_words")]
            corpus$level <- level[keep]
            corpus$words <- corpus$words[keep]
            corpus$people <- corpus$people[keep]
            corpus$notices <- notices
            corpus
        },

        .fillGroups = function(lang, corpus) {
            if (corpus$docs$empty > 0)
                self$results$groups$setNote("empty", sprintf(.nl_text(lang, "compare", "empty"), corpus$docs$empty))
            of <- function(f) as.numeric(tapply(corpus$words, corpus$level, f))
            .nl_fill_rows(self$results$groups, data.frame(
                group = levels(corpus$level), people = as.integer(table(corpus$level)), words = as.integer(of(sum)),
                median = of(stats::median), stringsAsFactors = FALSE))
        },

        # ---------------------------------------------------------------------
        # The words that differ, their two plots and the sentences of the key findings.
        # ES: Las palabras que difieren, sus dos gráficos y las frases de los hallazgos clave.
        # ---------------------------------------------------------------------
        .fillWords = function(lang, corpus, found) {
            txt <- function(key) .nl_text(lang, "compare", key)
            o <- self$options
            res <- self$results
            words <- found$words
            levels <- levels(corpus$level)
            size <- sprintf(txt("key_size"), length(unique(corpus$people)), length(levels), paste(levels, collapse = ", "))
            if (nrow(words) == 0) {
                for (name in c("ratioPlot", "ratioPlotReading", "effectPlot", "effectPlotReading", "wordsReading", "passages"))
                    res[[name]]$setVisible(FALSE)
                .nl_fill_rows(res$words, words)
                res$words$setNote("none", sprintf(txt("no_words"), o$minCount, o$minPeople))
                return(c(size, sprintf(txt("no_words"), o$minCount, o$minPeople)))
            }
            two <- length(levels) == 2
            # With several groups, what a group says less is what the others say more: it goes after its own words.
            # ES: Con varios grupos, lo que uno dice menos es lo que otros dicen más: va después de sus palabras propias.
            place <- if (two) numeric(nrow(words)) else ifelse(words$adjusted > 0.05, 2, words$ratio < 0)
            words <- words[order(match(words$contrast, levels), place, words$adjusted, words$p, -abs(words$ratio), words$term), ]
            shown <- words[stats::ave(seq_len(nrow(words)), words$contrast, FUN = seq_along) <= o$topWords, ]
            table <- shown
            if (private$.lastFirst(levels(corpus$level)))
                table[c("rate_a", "rate_b", "people_a", "people_b")] <- shown[c("rate_b", "rate_a", "people_b", "people_a")]
            .nl_fill_rows(res$words, table)
            sides <- private$.sides(levels)
            if (!two)
                res$words$setNote("order", sprintf(txt("order"), o$topWords))
            res$words$setNote("sign", if (two) sprintf(txt("sign_two"), sides[1], sides[2]) else txt("sign_rest"))
            res$words$setNote("test", sprintf(txt(paste0(if (private$.within()) "test_moments" else "test_groups",
                                                         if (found$exact) "_exact" else "")), found$arrangements - !found$exact))
            res$words$setNote("tested", sprintf(txt("tested"), length(unique(words$term))))
            if (anyNA(shown$lower))
                res$words$setNote("zero", txt("no_interval"))
            res$words$setNote("p", txt("note_p"))
            res$words$setNote("pooled", .nl_text(lang, "corpus", "pooled_note"))
            if (isTRUE(o$showKeyness))
                res$words$setNote("keyness", txt("note_keyness"))
            private$.drawWords(lang, words, shown, sides, two)
            private$.fillPassages(lang, corpus)
            if (isTRUE(o$showInterpretation))
                .nl_set_text(res$wordsReading, .nl_read_words(
                    .nl_say(lang), lang, words, if (two) sides, private$.sizes(corpus), o$adjust, corpus$portraits, .nl_alike(words),
                    vapply(split(corpus$words, corpus$level), stats::median, 0), if (two && private$.within()) private$.change(corpus)))
            c(size, private$.wordFindings(txt, words, sides, two))
        },

        .wordFindings = function(txt, words, sides, two) {
            differ <- words[words$adjusted <= 0.05, ]
            total <- length(unique(words$term))
            many <- length(unique(differ$term))
            of <- function(rows) paste(utils::head(rows$term, 5), collapse = ", ")
            more <- function(rows, name) if (nrow(rows) > 0) sprintf(txt("key_more"), name, of(rows))
            c(if (many == 0) sprintf(txt("key_none"), total) else sprintf(txt("key_differ"), many, total),
              if (two) c(more(differ[differ$ratio > 0, ], sides[1]), more(differ[differ$ratio < 0, ], sides[2]))
              else unlist(lapply(unique(differ$contrast), function(g) more(differ[differ$contrast == g & differ$ratio > 0, ], g))))
        },

        # The people of the two sides of each contrast.
        # ES: Las personas de los dos lados de cada contraste.
        .sizes = function(corpus) {
            levels <- levels(corpus$level)
            with <- function(level) unique(corpus$people[corpus$level %in% level])
            all <- length(unique(corpus$people))
            a <- vapply(levels, function(l) length(with(l)), 0L)
            both <- vapply(levels, function(l) length(intersect(with(l), with(setdiff(levels, l)))), 0L)
            within <- private$.within()
            data.frame(contrast = levels, a = if (within) both else a, b = if (within) both else all - a)
        },

        # In how many people a word goes up, down and stays between two moments: its rate in each one.
        # ES: En cuántas personas una palabra sube, baja y sigue igual entre dos momentos: su tasa en cada uno.
        .change = function(corpus) function(term) {
            rate <- as.numeric(corpus$counts[, term]) / corpus$words
            person <- unique(corpus$people)
            at <- function(l) rate[corpus$level == l][match(person, corpus$people[corpus$level == l])]
            change <- at(levels(corpus$level)[2]) - at(levels(corpus$level)[1])
            c(sum(change > 0), sum(change < 0), sum(change == 0))
        },

        # The words that differ after the correction, from the clearest; none when no word is compared.
        # ES: Las palabras que difieren tras la corrección, de la más clara a la menos.
        .differing = function(words) {
            if (nrow(words) == 0)
                return(character())
            words <- words[words$adjusted <= 0.05, ]
            unique(words$term[order(words$adjusted, words$p, -abs(words$ratio))])
        },

        .drawWords = function(lang, words, shown, sides, two) {
            txt <- function(key) .nl_text(lang, "compare", key)
            panel <- function(d) factor(if (two) rep("", nrow(d)) else d$contrast, if (two) "" else unique(words$contrast))
            verdict <- c(txt("differs"), txt("not_differs"))
            state <- function(d) data.frame(
                term = d$term, ratio = d$ratio, lower = d$lower, upper = d$upper, rate = d$rate_a + d$rate_b, panel = panel(d),
                verdict = factor(verdict[2 - (d$adjusted <= 0.05)], verdict), stringsAsFactors = FALSE)
            axis <- if (two) sprintf(txt("axis_two"), sides[1], sides[2]) else txt("axis_rest")
            first <- shown[stats::ave(seq_len(nrow(shown)), shown$contrast, FUN = seq_along) <= if (two) 25 else 10, ]
            first <- first[order(match(first$contrast, unique(words$contrast)), -first$ratio), ]
            if (isTRUE(self$options$plotRatio))
                self$results$ratioPlot$setState(list(words = state(first), labels = list(ratio = axis)))
            if (isTRUE(self$options$showInterpretation)) {
                if (isTRUE(self$options$plotRatio))
                    .nl_set_text(self$results$ratioPlotReading, .nl_read_ratio_plot(.nl_say(lang), lang, first, if (two) sides))
                if (isTRUE(self$options$plotEffect))
                    .nl_set_text(self$results$effectPlotReading, .nl_read_effect_plot(.nl_say(lang), lang, words))
            }
            if (isTRUE(self$options$plotEffect)) {
                # The total rate of the two sides: the frequency, without the size of each one.
                # ES: La tasa total de los dos lados: la frecuencia, sin el tamaño de cada uno.
                every <- state(words)
                # The rows go from the clearest difference: with several panels, a few names in each.
                # ES: Las filas van desde la diferencia más clara: con varios paneles, pocos nombres en cada uno.
                place <- stats::ave(seq_len(nrow(words)), words$contrast, FUN = seq_along)
                every$name <- ifelse(words$adjusted <= 0.05 & place <= if (two) 40 else 6, every$term, "")
                self$results$effectPlot$setState(list(words = every, labels = list(ratio = axis, rate = txt("axis_rate"))))
            }
        },

        # Up to five passages of each group: its clearest words, each one said by a different person when possible.
        # ES: Hasta cinco pasajes de cada grupo: sus palabras más claras, cada una dicha por otra persona si se puede.
        .fillPassages = function(lang, corpus) {
            if (!isTRUE(self$options$showPassages))
                return()
            texts <- corpus$docs$text[corpus$keep]
            names <- corpus$names[corpus$keep]
            table <- self$results$passages
            found <- do.call(rbind, lapply(corpus$portraits, function(x) {
                here <- which(corpus$level == x$name)
                used <- integer()
                do.call(rbind, lapply(utils::head(x$more$term, 5), function(term) {
                    each <- .nl_passages(texts[here], term, 12, Inf)
                    if (nrow(each) == 0)
                        return(NULL)
                    new <- !corpus$people[here[each$doc]] %in% used
                    one <- each[if (any(new)) which(new)[1] else 1, ]
                    used <<- c(used, corpus$people[here[one$doc]])
                    data.frame(group = x$name, doc = names[here[one$doc]], one[c("before", "term", "after")], stringsAsFactors = FALSE)
                }))
            }))
            if (is.null(found))
                return(table$setVisible(FALSE))
            .nl_fill_rows(table, found)
            table$setNote("which", .nl_text(lang, "compare", "note_passages"))
        },

        # ---------------------------------------------------------------------
        # The groups as a whole.
        # ES: Los grupos enteros.
        # ---------------------------------------------------------------------
        .fillSimilarity = function(lang, corpus, words) {
            txt <- function(key) .nl_text(lang, "compare", key)
            o <- self$options
            if (!isTRUE(o$showSimilarity) && !isTRUE(o$plotSimilarity)) {
                self$results$similarityReading$setVisible(FALSE)
                return(NULL)
            }
            say <- .nl_say(lang)
            found <- self$results$similarity$state
            if (is.null(found)) {
                found <- .nl_similarity(corpus$counts, corpus$people, corpus$level, private$.within(), min(o$shuffles, 999), o$seed)
                self$results$similarity$setState(found)
            }
            if (anyNA(found$cosine)) {
                self$results$similarity$setVisible(FALSE)
                self$results$similarityPlot$setVisible(FALSE)
                self$results$similarityPlotReading$setVisible(FALSE)
                self$results$similarityReading$setVisible(FALSE)
                return(NULL)
            }
            private$.alikeness <- found
            if (isTRUE(o$showInterpretation)) {
                low <- found[which.min(found$cosine), ]
                pair <- corpus$level %in% c(low$one, low$two)
                own <- if (private$.within() && nrow(found) == 1) .nl_own_similarity(corpus$counts, corpus$people, corpus$level)
                if (!is.null(own))
                    own$person <- .nl_person_names(corpus, corpus$names)[corpus$keep][match(own$person, corpus$people)]
                .nl_set_text(self$results$similarityReading, .nl_read_similarity(
                    say, lang, found, private$.differing(words),
                    .nl_distance_words(corpus$counts[pair, ], droplevels(corpus$level[pair])), own))
                if (isTRUE(o$plotSimilarity) && nlevels(corpus$level) > 2)
                    .nl_set_text(self$results$similarityPlotReading, .nl_read_similarity_plot(say, found))
            }
            .nl_fill_rows(self$results$similarity, found)
            self$results$similarity$setNote("shuffled", txt("similarity_note"))
            if (nlevels(corpus$level) > 2)
                self$results$similarityPlot$setState(list(
                    cells = data.frame(one = match(found$one, levels(corpus$level)), two = match(found$two, levels(corpus$level)),
                                       cosine = found$cosine),
                    names = levels(corpus$level), labels = list(cosine = txt("similarity"))))
            if (nrow(found) == 1)
                sprintf(txt("key_similar"), found$cosine, found$shuffled)
        },

        # The similarity, for the conclusion; NULL when it was not asked for.
        # ES: La similitud, para la conclusión; NULL si no se pidió.
        .alikeness = NULL,

        # What these people do not allow.
        # ES: Lo que estas personas no permiten.
        .warnings = function(lang, found) {
            if (!is.na(found$smallest) && found$smallest > 0.05)
                sprintf(.nl_text(lang, "compare", "few_people"), found$smallest)
        },

        .fillReport = function(lang, corpus, found, findings) {
            o <- self$options
            say <- .nl_say(lang)
            words <- found$words
            two <- nlevels(corpus$level) == 2
            within <- private$.within()
            some <- nrow(words) > 0
            .nl_write(self$results$keySummary, .nl_guide_md(items = findings))
            .nl_close(self$results, say,
                if (some) .nl_conclude_compare(say, lang, words, corpus$portraits, two, private$.alikeness, within, o$adjust),
                if (some) .nl_report_compare(say, words, two, o$ciWidth, private$.alikeness),
                if (some) .nl_method(say, lang, private$.corpusOptions(), corpus$all, .nl_method_compare(
                    say, o, words, table(corpus$level), within, length(unique(corpus$people)), found$exact, !is.null(private$.alikeness)),
                    out = length(corpus$all$docs$text) - length(corpus$keep)))
            .nl_show_choices(self$results, lang, .nl_compare_choices(o, private$.corpusOptions(), corpus, found$exact, lang))
            .nl_write(self$results$reproducibility, .nl_versions(o, lang))
            self$results$reproducibilityCode$setContent(private$.code())
        },

        .code = function() {
            o <- self$options
            q <- .nl_quote
            corpus <- private$.corpusOptions()
            level <- if (private$.within())
                sprintf("level <- factor(\n  docs$moment, %s)", paste(deparse(private$.levels(.nl_lang(o)), width.cutoff = 60L), collapse = "\n  "))
            else if (o$source == "column") sprintf(
                "level <- NarrativeLab:::.nl_doc_groups(\n  data[[%s]], list(docs$row_doc), length(docs$text))$group", q(o$group))
            else c(sprintf("link <- NarrativeLab:::.nl_link(\n  box$interviews, docs, data[[%s]])", q(o$docId)),
                   sprintf("level <- NarrativeLab:::.nl_doc_groups(\n  data[[%s]], link$rows, length(docs$text))$group", q(o$group)))
            paste(c(
                if (o$source == "box" && !private$.within()) "# data: the data set, with the columns of this analysis",
                .nl_corpus_code(corpus), .nl_padded_code(corpus), level,
                "# without a group, or alone in it, nothing is compared",
                if (private$.within()) "level[!(people %in% people[!is.na(level)][duplicated(people[!is.na(level)])])] <- NA",
                "level[level %in% names(which(table(level) < 2))] <- NA",
                "keep <- which(!is.na(level))",
                sprintf("counts <- quanteda::dfm(\n  NarrativeLab:::.nl_ngrams(padded, size = %s, stop_words),\n  tolower = FALSE)[keep, ]", o$ngram),
                sprintf("NarrativeLab:::.nl_compare(\n  counts, unname(n_words)[keep], people[keep], level[keep],\n  within = %s, min_count = %d, min_people = %d,\n  adjust = %s, ci = %s, shuffles = %d, seed = %d)$words",
                        private$.within(), o$minCount, o$minPeople, q(o$adjust), format(o$ciWidth / 100), o$shuffles, o$seed),
                if (isTRUE(o$showSimilarity))
                    sprintf("NarrativeLab:::.nl_similarity(\n  counts, people[keep], level[keep], within = %s,\n  shuffles = %d, seed = %d)",
                            private$.within(), min(o$shuffles, 999L), o$seed)), collapse = "\n")
        },

        .plotRatio = function(image, ggtheme, theme, ...) {
            if (is.null(image$state)) return(FALSE)
            .nl_safe_plot(self, .nl_plot_ratio(image$state, ggtheme, theme))
        },
        .plotEffect = function(image, ggtheme, theme, ...) {
            if (is.null(image$state)) return(FALSE)
            .nl_safe_plot(self, .nl_plot_effect(image$state, ggtheme, theme))
        },
        .plotSimilarity = function(image, ggtheme, theme, ...) {
            if (is.null(image$state)) return(FALSE)
            .nl_safe_plot(self, .nl_plot_similarity(image$state, ggtheme, theme))
        }
    )
)
