# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# One group of tests for each thing jamovi's reviewers asked of the other modules of
# the suite (the table of the plan). They read every analysis of the module, so a new
# analysis is covered from its first day. A failure means that a change brought back
# something jamovi already rejected.
#
# ES: Un grupo de pruebas por cada cosa que los revisores de jamovi pidieron a los demás
# módulos de la suite (la tabla del plan). Leen todos los análisis del módulo, así que un
# análisis nuevo queda cubierto desde el primer día. Un fallo significa que un cambio trajo
# de vuelta algo que jamovi ya rechazó.
#
# A new analysis only has to be added to example_options().
# ES: Un análisis nuevo solo tiene que añadirse a example_options().
# -----------------------------------------------------------------------------

`%||%` <- function(a, b) if (is.null(a)) b else a
repo_file <- function(...) testthat::test_path("..", "..", ...)
read_text <- function(...) readLines(repo_file(...), encoding = "UTF-8", warn = FALSE)
read_yaml <- function(...) yaml::yaml.load(paste(read_text(...), collapse = "\n"))
analyses <- function() sub("\\.a\\.yaml$", "", list.files(repo_file("jamovi"), pattern = "\\.a\\.yaml$"))
# The code written by hand, without comments. The compiler writes *.h.R and 00jmv.R.
# ES: El código escrito a mano, sin comentarios. *.h.R y 00jmv.R los escribe el compilador.
r_code <- function(pattern = "\\.R$") {
    files <- list.files(repo_file("R"), pattern = pattern)
    files <- files[!grepl("\\.h\\.R$|^00jmv\\.R$", files)]
    stats::setNames(lapply(files, function(f) grep("^\\s*#", read_text("R", f), value = TRUE, invert = TRUE)), files)
}
# Every node of a yaml tree that has the given field.
# ES: Todos los nodos de un árbol yaml que tienen el campo indicado.
nodes_with <- function(x, field) {
    if (!is.list(x))
        return(list())
    c(if (!is.null(names(x)) && !is.null(x[[field]])) list(x),
      unlist(lapply(unname(x), nodes_with, field), recursive = FALSE))
}
results_of <- function(name) nodes_with(read_yaml("jamovi", paste0(name, ".r.yaml"))$items, "type")
results_of_type <- function(name, type) Filter(function(it) identical(it$type, type), results_of(name))

secret <- "xilofonista"      # a word that only a participant says / solo la dice un participante
example_data <- data.frame(
    id = c("A", "B", "A", "C", "D"),
    place = factor(c("city", "town", "city", "town", "town")),
    story = c("Mi madre trabajaba en el mercado.", paste("Yo era", secret, "en la ciudad."),
              "Despu\u00e9s nos mudamos.", "", "No quise volver a la escuela, ten\u00eda miedo."),
    stringsAsFactors = FALSE)
# Reinert's method needs long texts: eight people who speak of three subjects, one more than the others.
# ES: El método de Reinert necesita textos largos: ocho personas que hablan de tres asuntos, de uno más que del resto.
worlds <- list(home = c("cama", "agua", "cocina", "ropa", "sopa", "mesa", "patio", "jab\u00f3n"),
               clinic = c("m\u00e9dico", "receta", "dosis", "consulta", "hospital", "examen", "seguro", "turno"),
               money = c("sueldo", "deuda", "banco", "cuota", "pago", "recibo", "ahorro", "gasto"))
speech <- function(person, turn) paste(vapply(1:9, function(i) {
    world <- worlds[[c(1, 2, 3, 1 + person %% 3)[1 + i %% 4]]]
    paste0("Yo hablo de ", paste(world[1 + (person * i + turn + c(0, 1, 2, 4)) %% 8], collapse = " y "), ".")
}, ""), collapse = " ")
worlds_data <- data.frame(id = LETTERS[1:8], place = factor(rep(c("city", "town"), 4)),
                          story = vapply(1:8, function(i) paste(speech(i, 1), if (i == 2) paste("Yo era", secret, "en la ciudad.")), ""),
                          stringsAsFactors = FALSE)
# Sessions of three people with a baseline and a phase, for Single Case.
# ES: Sesiones de tres personas con línea base y fase, para Caso único.
case_data <- expand.grid(session = 1:12, who = 1:3)
case_data <- data.frame(person = factor(LETTERS[case_data$who]), session = case_data$session,
                        phase = factor(ifelse(case_data$session > 4 + case_data$who, "B", "A")),
                        story = mapply(function(who, session) paste(speech(who, session), if (who == 2 && session == 1) paste("Yo era", secret, ".")),
                                       case_data$who, case_data$session), stringsAsFactors = FALSE)
case_box <- paste(sprintf("### %s | %d | %s\nP: %s", case_data$person, case_data$session, case_data$phase, case_data$story), collapse = "\n")
example_data_of <- function(name) if (name == "singlecase") case_data else if (name %in% c("lexicalworlds", "topics", "constructs", "emotions")) worlds_data else example_data
worlds_box <- paste(vapply(1:8, function(i) paste0(
    "### ", LETTERS[i], " | antes\nE: \u00bfTrabajaba?\nP: ", speech(i, 1), "\n### ", LETTERS[i], " | despu\u00e9s\nP: ", speech(i, 2)), ""),
    collapse = "\n")
worlds_dictionary <- paste0(names(worlds), c(" (+)", " (-)", ""), ": ", vapply(worlds, function(x) paste(x[1:5], collapse = ", "), ""), collapse = "\n")
worlds_seeds <- lapply(names(worlds), function(name) list(name = name, words = paste(worlds[[name]][1:5], collapse = ", ")))
# Options with which each analysis shows everything it can show.
# ES: Opciones con las que cada análisis muestra todo lo que puede mostrar.
example_options <- function(name) switch(name,
    textdesc = list(source = "column", text = "story", docId = "id", group = "place", minCount = 1, topTerms = 5,
                    showReading = TRUE, perDoc = TRUE, plotDocs = TRUE, measure = "words", plotZipf = TRUE, window = 10),
    wordcontext = list(source = "column", text = "story", docId = "id", search = "mi, el*", minNear = 1, topNear = 5,
                       minLink = 1, topColloc = 5, showCentral = TRUE),
    comparegroups = list(source = "column", text = "story", group = "place", minCount = 1, minPeople = 1, topWords = 5,
                         showKeyness = TRUE, plotEffect = TRUE),
    lexicalworlds = list(source = "column", text = "story", docId = "id", group = "place", classes = 3, segmentSize = 10,
                         minWords = 3, minMembers = 5, minSegments = 2, topWords = 5, shuffles = 199),
    topics = list(source = "column", text = "story", docId = "id", group = "place", topics = 3, cut = TRUE, segmentSize = 10,
                  minSegments = 2, topWords = 5, shuffles = 199, showChoice = TRUE, fromTopics = 2, toTopics = 3, plotLinks = TRUE,
                  showPeople = TRUE),
    constructs = list(source = "column", text = "story", docId = "id", group = "place", constructs = worlds_seeds, segmentSize = 10, minSegments = 2,
                      topWords = 5, shuffles = 199, repeats = 2, showPeople = TRUE, showWithin = TRUE),
    emotions = list(source = "column", text = "story", docId = "id", group = "place", dictionary = worlds_dictionary, topWords = 5, shuffles = 199,
                    showPeople = TRUE, showPassages = TRUE),
    singlecase = list(source = "column", text = "story", docId = "person", phase = "phase", moment = "session", categoryName = "x",
                      categoryWords = "cama, agua, sueldo, deuda, banco", showSessions = TRUE, randomStart = TRUE, minPhase = 2, showWords = TRUE),
    methodguide = list(source = "column", text = "story", docId = "id", question = "topics"),
    libcheck = list(),
    stop("Add the analysis ", name, " to example_options() in test-audit.R"))
# The same, for each way in which an analysis can be used: the box is another way in.
# ES: Lo mismo, para cada forma de usar un análisis: la caja es otra entrada.
example_cases <- function(name) c(list(example_options(name)), if (name != "libcheck") list(utils::modifyList(list(
    source = "box", docId = "id", unit = "interview",
    transcripts = paste("### A | antes | base", "E: \u00bfTrabajaba?", "P: S\u00ed, en el mercado.", "### B | antes",
                        paste("P: Yo era", secret), "### A | despu\u00e9s", "P: Ya no trabajo en el mercado.", sep = "\n")),
    switch(name,
        comparegroups = list(compare = "moments", unit = NULL, minCount = 1, minPeople = 1, topWords = 5, plotEffect = TRUE,
                             showKeyness = TRUE, transcripts = paste(
            "### A | antes", "P: Antes el mercado era grande.", "### B | antes", paste("P: El mercado y", secret),
            "### C | antes", "P: Casa grande y mercado.", "### A | despu\u00e9s", "P: Ya no hay mercado, casa sola.",
            "### B | despu\u00e9s", "P: Casa sola.", "### C | despu\u00e9s", "P: Escuela y casa.",
            "### A | hoy", "P: Escuela grande.", "### B | hoy", "P: Mercado y escuela.", "### C | hoy", "P: Casa y escuela.", sep = "\n"),
            plotSimilarity = TRUE),
        textdesc = list(group = "place", perDoc = TRUE, showReading = TRUE, plotChange = TRUE, measure = "words", topTerms = 5),
        lexicalworlds = list(classes = 3, segmentSize = 10, minWords = 3, minMembers = 5, minSegments = 2, topWords = 5, shuffles = 199,
                             transcripts = worlds_box),
        topics = list(topics = 3, cut = TRUE, segmentSize = 10, minSegments = 2, topWords = 5, shuffles = 199, transcripts = worlds_box),
        constructs = list(constructs = worlds_seeds, segmentSize = 10, minSegments = 2, topWords = 5, shuffles = 199, repeats = 2, showWithin = TRUE,
                          transcripts = worlds_box),
        emotions = list(dictionary = worlds_dictionary, topWords = 5, shuffles = 199, showPassages = TRUE, transcripts = worlds_box),
        singlecase = list(docId = NULL, unit = NULL, transcripts = case_box, categoryWords = "cama, agua, sueldo, deuda, banco", randomStart = TRUE,
                          minPhase = 2, showSessions = TRUE),
        methodguide = list(docId = NULL, unit = NULL, question = "followup", follow = "person"),
        wordcontext = list(search = "el", topNear = 5, minNear = 1, topColloc = 5)))))
build <- function(name, options = example_options(name), data = example_data_of(name)) {
    ns <- asNamespace("NarrativeLab")
    # Without variables jamovi sends an empty data set (readDataset() of the analysis).
    # ES: Sin variables, jamovi envía unos datos vacíos (readDataset() del análisis).
    if (!any(unlist(options) %in% names(data)))
        data <- data.frame()
    ns[[paste0(name, "Class")]]$new(options = do.call(ns[[paste0(name, "Options")]]$new, options), data = data)
}
run_all <- function(name, ...) {
    a <- build(name, ...)
    a$init()
    a$run()
    a
}
# Every result of an analysis, the nested ones included.
# ES: Todos los resultados de un análisis, también los anidados.
elements <- function(group) unlist(lapply(unname(group$items), function(it)
    if (inherits(it, c("Group", "Array"))) c(list(it), elements(it)) else list(it)), recursive = FALSE)

# -----------------------------------------------------------------------------
# Files and downloads (ItemSemanticLab 1.0.5 and 1.3.0)
# ES: Archivos y descargas
# -----------------------------------------------------------------------------

test_that("nothing is downloaded and no file is chosen by the user", {
    for (name in analyses()) {
        types <- vapply(read_yaml("jamovi", paste0(name, ".a.yaml"))$options, `[[`, "", "type")
        expect_false("File" %in% types, info = name)
    }
    code <- unlist(r_code(), use.names = FALSE)
    expect_length(grep("download\\.file|install\\.packages|\\burl\\(|\\bcurl|httr|socketConnection", code), 0)
})

test_that("no function that needs the data of its package is called: jamovi leaves those data out", {
    code <- unlist(r_code(), use.names = FALSE)
    expect_equal(grep("stopwords::|nsyllable|textstat_readability|::data_|\\bdata\\(", code, value = TRUE), character())
})

test_that("no single file of the module is heavy", {
    files <- list.files(c(repo_file("inst"), repo_file("data"), repo_file("jamovi")), recursive = TRUE, full.names = TRUE)
    expect_equal(files[file.size(files) > 5e6], character())
})

# -----------------------------------------------------------------------------
# Language (EGAnetLab 1.0.0 and 1.0.1, MokkenLab 1.0.1)
# ES: Idioma
# -----------------------------------------------------------------------------

catalogue <- function() {
    po <- read_text("jamovi", "i18n", "es.po")
    unquote <- function(x) gsub("\\\\\"", "\"", gsub("\\\\n", "\n", sub("^[^\"]*\"(.*)\"$", "\\1", x)))
    field <- function(name) {
        starts <- grep(paste0("^", name, " "), po)
        vapply(starts, function(i) {
            last <- i
            while (last < length(po) && startsWith(po[last + 1], "\"")) last <- last + 1
            paste(unquote(po[i:last]), collapse = "")
        }, "")
    }
    data.frame(id = field("msgid"), text = field("msgstr"))[-1, ]
}

test_that("the installed catalogue is the one of es.po, complete and without repetitions", {
    po <- catalogue()
    expect_false(any(duplicated(po$id)))
    expect_equal(po$id[!nzchar(po$text)], character())
    installed <- jsonlite::fromJSON(repo_file("inst", "i18n", "es.json"), simplifyVector = FALSE)$locale_data$messages
    installed <- installed[nzchar(names(installed))]
    expect_setequal(names(installed), po$id)
    expect_equal(unname(vapply(installed[po$id], `[[`, "", 1)), po$text)
})

test_that("the texts are whole sentences, without HTML and never assembled before they are translated", {
    po <- catalogue()
    expect_equal(grep("^[;,:.)] ?", po$id, value = TRUE), character())
    expect_equal(grep("</?[a-zA-Z][^>]*>", c(po$id, po$text), value = TRUE), character())
    expect_length(grep("\\.\\((paste|sprintf|c)\\w*\\(", unlist(r_code())), 0)
})

test_that("the report follows the language of jamovi, with no option of its own", {
    for (name in analyses()) {
        titles <- vapply(read_yaml("jamovi", paste0(name, ".a.yaml"))$options, function(o) o$title %||% "", "")
        expect_equal(grep("report language|language of the report", titles, value = TRUE, ignore.case = TRUE),
                     character(), info = name)
    }
})

# -----------------------------------------------------------------------------
# Variable boxes (test of 0.1.0 in jamovi 28.21)
# ES: Casillas de variables (prueba de la 0.1.0 en jamovi 28.21)
# -----------------------------------------------------------------------------

test_that("the list of variables lets through every type that its boxes accept", {
    # jamovi does not read the types of the .a.yaml for the list: without `permitted` it only
    # lets factor and numeric through, and long texts, which jamovi reads as ID, stay out.
    # ES: jamovi no lee los tipos del .a.yaml para la lista: sin `permitted` solo deja pasar
    # factor y numeric, y los textos largos, que jamovi lee como ID, se quedan fuera.
    for (name in analyses()) {
        options <- read_yaml("jamovi", paste0(name, ".a.yaml"))$options
        names(options) <- vapply(options, `[[`, "", "name")
        variables <- names(Filter(function(o) o$type %in% c("Variable", "Variables"), options))
        suppliers <- Filter(function(n) identical(n$type, "VariableSupplier"),
                            nodes_with(read_yaml("jamovi", paste0(name, ".u.yaml")), "type"))
        seen <- character()
        for (supplier in suppliers) {
            boxes <- intersect(vapply(nodes_with(supplier$children, "name"), `[[`, "", "name"), variables)
            accepted <- unique(unlist(lapply(options[boxes], `[[`, "permitted")))
            expect_equal(setdiff(accepted, supplier$permitted), character(), info = name)
            seen <- c(seen, boxes)
        }
        expect_setequal(seen, variables)
        if ("text" %in% variables)
            expect_true(all(c("factor", "id") %in% options$text$permitted), info = name)
    }
})

# -----------------------------------------------------------------------------
# Plots (MokkenLab 1.0.0, FiabilityLab 1.5.0)
# ES: Gráficos
# -----------------------------------------------------------------------------

test_that("every plot uses the theme of jamovi and draws only from its state", {
    for (name in analyses()) {
        class <- asNamespace("NarrativeLab")[[paste0(name, "Class")]]
        for (image in results_of_type(name, "Image")) {
            info <- paste(name, image$name)
            render <- class$private_methods[[image$renderFun]]
            expect_true(is.function(render), info = info)
            expect_true(all(c("image", "ggtheme", "theme") %in% names(formals(render))), info = info)
            code <- paste(deparse(body(render)), collapse = "\n")
            expect_match(code, "ggtheme", info = info)
            expect_match(code, ".nl_safe_plot(self", fixed = TRUE, info = info)
            expect_match(code, "image$state", fixed = TRUE, info = info)
            expect_false(grepl("self$data", code, fixed = TRUE), info = info)
        }
        options <- vapply(read_yaml("jamovi", paste0(name, ".a.yaml"))$options, `[[`, "", "name")
        expect_equal(grep("palette|plotStyle|plotTheme", options, value = TRUE, ignore.case = TRUE), character(), info = name)
    }
})

# Every text that a drawing shows: titles, legends, axes and labels.
# ES: Todos los textos que muestra un dibujo: títulos, leyendas, ejes y etiquetas.
drawn_text <- function(grob) c(
    if (inherits(grob, "text")) as.character(grob$label),
    unlist(lapply(c(unname(as.list(grob$children)), grob$grobs), drawn_text)))

test_that("every plot is drawn again from its saved state when it is exported", {
    withr::local_envvar(NARRATIVELAB_CHECK = "1")
    theme <- list(palette = "jmv", color = c("#333333", "#333333"), fill = c("#FFFFFF", "#9F9F9F"))
    devices <- list(png = function(f) grDevices::png(f, 560, 400), pdf = function(f) grDevices::cairo_pdf(f),
                    svg = function(f) grDevices::svg(f))
    # An empty page, to know that a drawing is there: its size changes with the system and the device.
    # ES: Una página vacía, para saber que hay un dibujo: su tamaño cambia con el sistema y el formato.
    empty_page <- vapply(devices, function(device) {
        file <- withr::local_tempfile()
        device(file)
        grid::grid.newpage()
        grDevices::dev.off()
        file.size(file)
    }, 0)
    drawn_once <- character()
    for (name in analyses()) for (options in example_cases(name)) {
        done <- run_all(name, options)
        for (image in results_of_type(name, "Image")) {
            if (!done$results[[image$name]]$visible)
                next
            drawn_once <- c(drawn_once, paste(name, image$name))
            # A new analysis that never ran, with the state read back from the file.
            # ES: Un análisis nuevo que nunca se ejecutó, con el estado leído del archivo.
            state <- unserialize(serialize(done$results[[image$name]]$state, NULL))
            expect_false(is.null(state), info = image$name)
            fresh <- build(name, options)$.__enclos_env__$private
            # The theme that jamovi itself sends: it also carries a fill scale, which replaces
            # the one of the plot (and its guide = "none").
            # ES: El tema que envía jamovi: trae también una escala de relleno, que sustituye a
            # la del gráfico (y a su guide = "none").
            plot <- fresh[[image$renderFun]](list(state = state), jmvcore::theme_default(16, "discrete", "jmv"), theme)
            if (inherits(plot, "ggplot")) {
                drawn <- unname(drawn_text(ggplot2::ggplotGrob(plot)))
                expect_equal(grep("factor\\(|\\.data|\\$", drawn, value = TRUE), character(), info = image$name)
                columns <- unlist(lapply(state, function(x) if (is.data.frame(x)) names(x)))
                expect_equal(intersect(drawn, as.character(columns)), character(), info = image$name)
            }
            for (device in names(devices)) {
                file <- withr::local_tempfile(fileext = paste0(".", device))
                devices[[device]](file)
                if (inherits(plot, "ggplot")) print(plot)
                grDevices::dev.off()
                expect_gt(file.size(file), empty_page[[device]] + 1000, label = paste(name, image$name, device))
            }
        }
    }
    every <- unlist(lapply(analyses(), function(name) if (length(results_of_type(name, "Image")) > 0)
        paste(name, vapply(results_of_type(name, "Image"), `[[`, "", "name"))))
    expect_setequal(drawn_once, every)
})

# -----------------------------------------------------------------------------
# Tables (EGAnetLab 1.0.1 and 1.0.2, MokkenLab 1.0.1 and 1.0.2)
# ES: Tablas
# -----------------------------------------------------------------------------

test_that("numbers go in numeric columns", {
    for (name in analyses()) for (options in example_cases(name)) {
        done <- run_all(name, options)
        for (table in results_of_type(name, "Table")) {
            if (!done$results[[table$name]]$visible)
                next
            values <- done$results[[table$name]]$asDF
            for (column in table$columns) {
                info <- paste(name, table$name, column$name)
                expect_true(column$type %in% c("integer", "number", "text"), info = info)
                cells <- values[[column$name]]
                # A column that this comparison does not need is hidden.
                # ES: Una columna que esta comparación no necesita está oculta.
                if (is.null(cells))
                    next
                # What has no value is blank: jamovi writes NaN for a missing number (test of 0.3.0).
                # ES: Lo que no tiene valor va en blanco: jamovi escribe NaN si falta un número.
                expect_false(any(is.nan(unlist(lapply(seq_along(cells), function(i)
                    done$results[[table$name]]$getCell(rowNo = i, col = column$name)$value)))), info = info)
                if (all(is.na(cells) | cells == ""))
                    next
                if (column$type == "text")
                    expect_false(all(grepl("^-?[0-9]+([.,][0-9]+)?$", cells)), info = info)
                else
                    expect_true(is.numeric(cells), info = info)
            }
        }
    }
})

test_that("the rows are laid out before the calculation, with the header of the data only", {
    # Lists of words of a length that the user asks for: a small corpus may have fewer.
    # ES: Listas de palabras de la longitud que pide el usuario: un corpus pequeño puede tener menos.
    lists <- c("words", "terms", "passages", "neighbours", "collocations", "central", "people", "fragments", "missing")
    for (name in analyses()) for (options in example_cases(name)) {
        before <- build(name, options, data = example_data_of(name)[0, ])
        before$init()
        after <- run_all(name, options)
        for (table in results_of_type(name, "Table"))
            # How many sessions there are is in the data, which .init does not read.
            # ES: Cuántas sesiones hay está en los datos, que .init no lee.
            if (table$name == "sessions")
                next
            else if (table$name %in% lists)
                expect_lte(after$results[[table$name]]$rowCount, before$results[[table$name]]$rowCount,
                           label = paste(name, table$name))
            else
                expect_equal(before$results[[table$name]]$rowCount, after$results[[table$name]]$rowCount,
                             info = paste(name, table$name))
    }
})

# -----------------------------------------------------------------------------
# What does not apply (PLSsemLab 1.2.0, AssumptionsLab 1.8.1 and 1.8.2)
# ES: Lo que no aplica
# -----------------------------------------------------------------------------

test_that("every plot has its interpretation, and every analysis closes with a conclusion and its method", {
    for (name in setdiff(analyses(), "libcheck")) {
        names <- vapply(results_of(name), `[[`, "", "name")
        plots <- vapply(results_of_type(name, "Image"), `[[`, "", "name")
        expect_true(all(sprintf("%sReading", plots) %in% names), info = name)
        expect_true(all(c("conclusion", "method") %in% names), info = name)
        if (length(plots) > 0)
            expect_gt(match("conclusion", names), max(match(plots, names)))
    }
})

test_that("visibility is declared in .r.yaml, and R only hides", {
    expect_length(grep("setVisible\\((TRUE|\\))", unlist(r_code())), 0)
    for (name in analyses())
        for (it in results_of(name))
            expect_false(identical(it$visible, FALSE), info = paste(name, it$name))
})

# -----------------------------------------------------------------------------
# Errors (FiabilityLab 1.5.0, MokkenLab 1.0.0 and 1.0.4, AssumptionsLab 1.8.1)
# ES: Errores
# -----------------------------------------------------------------------------

test_that("without variables every analysis waits, without an error", {
    for (name in analyses())
        expect_no_error(run_all(name, options = list(), data = data.frame()))
})

test_that("an analysis stops with reject(), and no message names a function of R", {
    for (name in names(r_code("\\.b\\.R$")))
        expect_equal(grep("(^|[^.\\w])stop\\(", r_code("\\.b\\.R$")[[name]], value = TRUE, perl = TRUE), character(), info = name)
    expect_equal(grep("[a-zA-Z_.]{2,}\\(\\)|::", catalogue()$id, value = TRUE), character())
})

test_that("the packages of Imports are used directly, without asking whether they are installed", {
    code <- unlist(r_code(), use.names = FALSE)
    calls <- unlist(regmatches(code, gregexpr("(?<=requireNamespace\\([\"'])[A-Za-z0-9.]+", code, perl = TRUE)))
    # jmvcore is the idiom of the class definition.
    # ES: jmvcore es la fórmula de la definición de la clase.
    expect_true(all(calls == "jmvcore"))
})

# -----------------------------------------------------------------------------
# Long calculations (MokkenLab 1.0.1, EGAnetLab 1.0.7)
# ES: Cálculos largos
# -----------------------------------------------------------------------------

test_that("the signal with which jamovi restarts an analysis is never caught", {
    restart <- structure(class = c("error", "condition"), list(message = "restart", call = NULL, code = "restart"))
    expect_error(NarrativeLab:::.nl_keep_restart(restart), "restart")
    expect_no_error(NarrativeLab:::.nl_keep_restart(simpleError("ordinary failure")))
    # In the code of the analyses every handler of errors lets the signal through, except
    # the one-line ones that only read a version.
    # ES: En el código de los análisis todo manejador de errores deja pasar la señal, salvo
    # los de una línea que solo leen una versión.
    for (name in names(r_code("\\.b\\.R$"))) {
        code <- r_code("\\.b\\.R$")[[name]]
        for (i in grep("error = function", code)) {
            near <- paste(code[i:min(i + 1, length(code))], collapse = " ")
            expect_true(grepl(".nl_keep_restart", near, fixed = TRUE) || grepl("packageVersion", near, fixed = TRUE),
                        info = paste(name, code[i]))
        }
    }
})

test_that("a restart stops the analysis in the middle", {
    a <- build("libcheck")
    a$init()
    calls <- 0
    checks <- lapply(NarrativeLab:::.nl_library_checks(), function(f) function() {
        calls <<- calls + 1
        stop(structure(class = c("error", "condition"), list(message = "restart", call = NULL, code = "restart")))
    })
    testthat::local_mocked_bindings(.nl_library_checks = function() checks, .package = "NarrativeLab")
    expect_error(a$run(), "restart")
    expect_equal(calls, 1)
})

test_that("no analysis changes the random numbers of the session, and seeds have one way in", {
    for (name in analyses()) {
        set.seed(20)
        before <- .Random.seed
        run_all(name)
        expect_identical(.Random.seed, before, info = name)
    }
    code <- unlist(r_code(), use.names = FALSE)
    expect_length(grep("set\\.seed\\(", code), 1)      # the one of .nl_with_seed()
})

# -----------------------------------------------------------------------------
# Case numbers (AssumptionsLab 1.8.1 and 1.8.2)
# ES: Números de caso
# -----------------------------------------------------------------------------

test_that("every saved column is aligned with the rows of the data set", {
    for (name in analyses()) {
        code <- r_code("\\.b\\.R$")[[paste0(name, ".b.R")]]
        outputs <- results_of_type(name, "Output")
        if (length(outputs) == 0)
            next
        # Directly, or through .nl_save_scores(), which does it for the scores.
        # ES: Directamente, o con .nl_save_scores(), que lo hace para las puntuaciones.
        expect_true(any(grepl("setRowNums(rownames(self$data))", code, fixed = TRUE) | grepl(".nl_save_scores(self,", code, fixed = TRUE)), info = name)
        expect_length(grep("seq_len\\(nrow\\(self\\$data", code), 0)
    }
})

# -----------------------------------------------------------------------------
# Help and guides (ItemSemanticLab 1.0.5, AssumptionsLab 1.8.0)
# ES: Ayuda y guías
# -----------------------------------------------------------------------------

test_that("the report is native: no HTML, and the long help is in the help panel, in both languages", {
    help_es <- paste(read_text("docs", "ayuda", "ayuda-es.md"), collapse = "\n")
    for (name in analyses()) {
        expect_length(results_of_type(name, "Html"), 0)
        expect_true(file.exists(repo_file("jamovi", "docs", paste0(name, ".md"))), info = name)
        title <- read_yaml("jamovi", paste0(name, ".a.yaml"))$title
        po <- catalogue()
        expect_match(help_es, paste("##", po$text[po$id == title]), fixed = TRUE, info = name)
    }
})

test_that("one option hides all the fixed text, and what speaks of the data stays", {
    # The texts of the helps go to the help panel of jamovi when it exists: they live in one file.
    # ES: Los textos de las ayudas irán al panel de ayuda de jamovi cuando exista: viven en un archivo.
    fixed <- NarrativeLab:::.nl_help_table(identity)
    fixed <- gsub("%[0-9]*\\$?[ds]", "", unlist(fixed))
    fixed <- NarrativeLab:::.nl_md_escape(fixed[nchar(fixed) > 40])
    said <- function(a) paste(unlist(lapply(a$results$items, function(it)
        if (it$visible && inherits(it, c("Preformatted", "Text"))) it$content)), collapse = "\n")
    seen <- character()
    for (name in setdiff(analyses(), "libcheck")) {
        guides <- grep("^(intro|.*[gG]uide.*)$", vapply(results_of(name), `[[`, "", "name"), value = TRUE)
        for (options in example_cases(name)) {
            with <- run_all(name, c(options, showGuides = TRUE))
            without <- run_all(name, c(options, showGuides = FALSE))
            expect_true(all(vapply(guides, function(g) with$results[[g]]$visible, TRUE)), info = name)
            expect_false(any(vapply(guides, function(g) without$results[[g]]$visible, TRUE)), info = name)
            expect_equal(names(which(vapply(fixed, grepl, TRUE, x = said(without), fixed = TRUE))), character(), info = name)
            seen <- union(seen, names(which(vapply(fixed, grepl, TRUE, x = said(with), fixed = TRUE))))
        }
        # Without texts yet, what to do first is said also with the helps hidden.
        # ES: Sin textos aún, se dice qué hacer primero también con las ayudas ocultas.
        first <- run_all(name, list(showGuides = FALSE), data.frame())
        expect_true(first$results$start$visible && nzchar(first$results$start$content), info = name)
    }
    expect_gt(length(seen), 0.6 * length(fixed))
    # No other file reads them.
    # ES: Ningún otro archivo los lee.
    for (file in setdiff(names(r_code()), "help-texts.R"))
        expect_length(grep("nl_help\\(|nl_help_table", r_code()[[file]]), 0)
})

test_that("every text carries its own title, because jamovi leaves the title of a Text out of a PDF", {
    for (name in setdiff(analyses(), "libcheck")) for (options in example_cases(name))
        for (it in run_all(name, options)$results$items)
            if (it$visible && inherits(it, "Text")) {
                expect_match(it$content, "^\\*\\*[^\n]+\\*\\*\n\n", info = paste(name, it$name))
                expect_equal(it$title, "", info = paste(name, it$name))
            }
})

test_that("no text of the report is missing or half filled", {
    for (name in analyses()) for (options in example_cases(name)) {
        done <- run_all(name, options)
        for (it in done$results$items)
            if (it$visible && inherits(it, "Text"))
                expect_no_match(it$content, "missing (text|help)|\\bNA\\b|NaN|Inf|%[0-9]", label = paste(name, it$name))
    }
})

# -----------------------------------------------------------------------------
# Options panel (MokkenLab 1.0.1, EGAnetLab 1.0.1)
# ES: Panel de opciones
# -----------------------------------------------------------------------------

test_that("titles are short, and an option waits for the one it depends on", {
    for (name in analyses()) {
        titles <- vapply(read_yaml("jamovi", paste0(name, ".a.yaml"))$options, function(o) o$title %||% "", "")
        expect_equal(titles[nchar(titles) > 45], character(), info = name)
        ui <- read_yaml("jamovi", paste0(name, ".u.yaml"))
        expect_equal(ui$compilerMode, "tame", info = name)
        for (box in Filter(function(n) identical(n$type, "CheckBox") && !is.null(n$children), nodes_with(ui, "type")))
            for (child in box$children)
                expect_match(child$enable %||% "", box$name, fixed = TRUE, info = paste(name, child$name))
    }
})

test_that("no text of the panel is cut at its edge", {
    # A `Label` of jamovi never wraps, and a text box of a fixed width hides what does not fit.
    # At 587 pixels, the usual width of the panel, about 70 letters fit (test of 0.1.2).
    # ES: Un `Label` de jamovi nunca salta de línea, y una casilla de ancho fijo esconde lo que no
    # cabe. Con 587 píxeles, el ancho habitual del panel, caben unas 70 letras.
    po <- catalogue()
    shown <- function(x) c(x, po$text[po$id %in% x])
    for (name in analyses()) {
        nodes <- nodes_with(read_yaml("jamovi", paste0(name, ".u.yaml")), "type")
        labels <- shown(unlist(lapply(nodes, `[[`, "label")))
        expect_equal(labels[nchar(labels) > 70], character(), info = name)
        options <- read_yaml("jamovi", paste0(name, ".a.yaml"))$options
        names(options) <- vapply(options, `[[`, "", "name")
        for (box in Filter(function(n) identical(n$type, "TextBox") && identical(n$format, "string"), nodes)) {
            expect_equal(box$stretchFactor, 1L, info = paste(name, box$name))
            expect_lte(nchar(options[[box$name]]$default %||% ""), 52, label = paste(name, box$name))
        }
    }
})

test_that("the lines of the equivalent code fit in the page of an exported report", {
    for (name in analyses()) for (options in example_cases(name)) {
        done <- run_all(name, options)
        for (it in results_of_type(name, "Preformatted")) {
            lines <- strsplit(done$results[[it$name]]$content, "\n", fixed = TRUE)[[1]]
            expect_equal(lines[nchar(lines) > 100], character(), info = name)
        }
    }
})

test_that("the boxes of options can be folded, and the last one starts folded", {
    for (name in analyses()) {
        children <- read_yaml("jamovi", paste0(name, ".u.yaml"))$children
        boxes <- Filter(function(n) identical(n$type, "CollapseBox"), children)
        expect_equal(boxes[[length(boxes)]]$label, "Report Content", info = name)
        expect_true(boxes[[length(boxes)]]$collapsed, info = name)
    }
})

# -----------------------------------------------------------------------------
# Package (EGAnetLab 1.0.0 and 1.0.8, MokkenLab 1.0.5)
# ES: Paquete
# -----------------------------------------------------------------------------

test_that("the version is the same in every file, and the citation reads it", {
    version <- read.dcf(repo_file("DESCRIPTION"), fields = "Version")[[1]]
    expect_equal(as.character(read_yaml("jamovi", "0000.yaml")$version), version)
    for (name in analyses())
        expect_equal(as.character(read_yaml("jamovi", paste0(name, ".a.yaml"))$version), version, info = name)
    expect_equal(as.character(read_yaml("CITATION.cff")$version), version)
    expect_equal(jsonlite::fromJSON(repo_file(".zenodo.json"))$version, version)
    expect_match(read_text("NEWS.md")[1], paste("# NarrativeLab", version), fixed = TRUE)
    expect_true(any(grepl("meta$Version", read_text("inst", "CITATION"), fixed = TRUE)))
})

test_that("the module has one icon, drawn for the ribbon, and a short description", {
    meta <- read_yaml("jamovi", "0000.yaml")
    expect_null(meta$icon)
    expect_length(meta$menuIcons, 1)
    svg <- paste(read_text("jamovi", meta$menuIcons[[1]]), collapse = "\n")
    expect_match(svg, "viewBox=\"0 0 74 44\"", fixed = TRUE)
    expect_false(grepl("metadata|c2pa|inkscape|sodipodi", svg))
    expect_lte(nchar(trimws(meta$description)), 500)
})

test_that("the check of the installation leaves the menu before the version 1.0.0", {
    version <- read.dcf(repo_file("DESCRIPTION"), fields = "Version")[[1]]
    skip_if(package_version(version) < "1.0.0", "development version")
    expect_false("libcheck" %in% analyses())
})

test_that("every reference that a table cites is in the bibliography", {
    refs <- read_yaml("jamovi", "00refs.yaml")$refs
    bibliography <- paste(read_text("docs", "Bibliography.md"), collapse = " ")
    for (name in names(refs))
        expect_match(bibliography, refs[[name]]$url, fixed = TRUE, info = name)
    for (name in analyses())
        for (table in results_of_type(name, "Table"))
            expect_true(all(unlist(table$refs) %in% names(refs)), info = paste(name, table$name))
})

# -----------------------------------------------------------------------------
# Rules of the plan of NarrativeLab: licences and privacy
# ES: Reglas del plan de NarrativeLab: licencias y privacidad
# -----------------------------------------------------------------------------

test_that("every library has its licence answered, and the NRC lexicon is not in the module", {
    imports <- read.dcf(repo_file("DESCRIPTION"), fields = "Imports")[[1]]
    imports <- trimws(sub("\\(.*", "", strsplit(imports, ",")[[1]]))
    answered <- sub("^\\| ([A-Za-z0-9.]+) \\|.*", "\\1", grep("^\\| ", read_text("docs", "LICENSES.md"), value = TRUE))
    expect_equal(setdiff(imports, c(answered, "methods", "stats", "utils")), character())
    expect_false(any(c("syuzhet", "textdata") %in% imports))
    expect_equal(list.files(c(repo_file("inst"), repo_file("data")), pattern = "nrc", recursive = TRUE, ignore.case = TRUE),
                 character())
})

test_that("no text of a participant reaches the report, the code or what is saved", {
    for (name in analyses()) for (options in example_cases(name))
        for (it in elements(run_all(name, options)$results)) {
            kept <- list(tryCatch(it$state, error = function(e) NULL), tryCatch(it$content, error = function(e) NULL),
                         tryCatch(it$asDF, error = function(e) NULL))
            # An interpretation or a conclusion names words of the tables, one by one, and never what was said with them.
            # ES: Una interpretación o una conclusión nombra palabras de las tablas, una a una, y nunca lo que se dijo con ellas.
            found <- if (grepl("Reading$|^conclusion$", it$name)) paste("era", secret) else secret
            expect_false(any(grepl(found, unlist(lapply(kept, function(x) utils::capture.output(utils::str(x, nchar.max = 1e6)))))),
                         info = paste(name, it$name))
        }
})

# -----------------------------------------------------------------------------
# Every analysis asks for the texts in the same way
# ES: Todos los análisis piden los textos de la misma manera
# -----------------------------------------------------------------------------

test_that("the options that prepare the texts are the same in every analysis", {
    shared <- c("source", "transcripts", "insertExample", "copyInterviews", "interviewerLabels", "participantLabels",
                "dropInterviewer", "dropNotes", "text", "docId", "moment", "unit", "language", "removeStop", "removeNumbers",
                "extraStop", "keepWords")
    options_of <- function(name) {
        found <- yaml::read_yaml(repo_file("jamovi", paste0(name, ".a.yaml")))$options
        names(found) <- vapply(found, function(option) option$name, "")
        found[shared]
    }
    expect_equal(options_of("wordcontext"), options_of("textdesc"))
    expect_equal(options_of("lexicalworlds"), options_of("textdesc"))
    expect_equal(options_of("topics"), options_of("textdesc"))
    expect_equal(options_of("constructs"), options_of("textdesc"))
    # What is compared decides what a document is, so this analysis does not ask.
    # ES: Lo que se compara decide qué es un documento, así que este análisis no lo pregunta.
    expect_equal(options_of("comparegroups")[shared != "unit"], options_of("textdesc")[shared != "unit"])
})
