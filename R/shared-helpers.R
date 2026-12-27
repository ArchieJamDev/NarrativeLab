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
# Shared, purely structural helpers used across the .b.R files of the module.
# ES: Helpers compartidos y puramente estructurales de los archivos .b.R.
#
# Same contract as ItemSemanticLab's shared-helpers.R, from which they come:
# translation, Markdown, notices and guides. Report text
# lives in texts.R; the preparation of the texts in corpus.R; statistical decisions in
# each analysis. Every helper uses the `.nl_` prefix so that the module can be loaded
# next to the other Lab modules without name clashes. The helpers for saved results and
# permutation tests are ported with the first analysis that needs them (docs/DESIGN.md).
#
# ES: Mismo contrato que el shared-helpers.R de ItemSemanticLab, de donde vienen:
# traducción, Markdown, avisos y guías. El
# texto del informe vive en texts.R; la preparación de los textos, en corpus.R; las
# decisiones estadísticas, en cada análisis. Los helpers de resultados guardados y pruebas
# de permutación se traen con el primer análisis que los necesite.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# .nl_lang()
#
# Input: options - self$options of the running analysis.
# Output: an environment with `tr`, the translator of this run (jamovi's
#   Options$translate(), which uses the language jamovi sends with every run).
#
# ES: Entrada: options de la ejecución. Salida: un entorno con `tr`, el
# traductor de esta ejecución (Options$translate() de jamovi).
# -----------------------------------------------------------------------------
.nl_lang <- function(options) {
    lang <- new.env(parent = emptyenv())
    lang$tr <- function(text) {
        if (is.null(text) || length(text) != 1 || is.na(text) || !nzchar(text))
            return(text)
        tryCatch(options$translate(text), error = function(e) text)
    }
    lang
}

# -----------------------------------------------------------------------------
# .nl_md_escape() / .nl_md_strong()
#
# Text for jamovi's Text results (markdown, jamovi 28.12): the characters that
# markdown would read as formatting are escaped, and a paragraph that starts like
# a list, heading or quote stays plain text. Text that goes into a native Table
# cell is never escaped: Table cells are plain text.
# ES: Texto para los resultados Text de jamovi (markdown, jamovi 28.12): se escapan
# los caracteres que markdown leería como formato, y un párrafo que empieza como
# lista, encabezado o cita sigue siendo texto. El texto de una celda de Table
# nunca se escapa.
# -----------------------------------------------------------------------------
.nl_md_escape <- function(x) {
    x <- gsub("\\", "\\\\", .nl_plural(as.character(x)), fixed = TRUE)
    x <- gsub("([*_~`\\[\\]|])", "\\\\\\1", x, perl = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    x <- gsub("\r?\n", " ", x, perl = TRUE)
    x <- sub("^(\\s*)([0-9]+)([.)])(?=\\s|$)", "\\1\\2\\\\\\3", x, perl = TRUE)
    sub("^(\\s*)([-+#>])", "\\1\\\\\\2", x, perl = TRUE)
}

# A value that rounds to nothing at two decimals is written 0.00, never -0.00.
# ES: Un valor que al redondear a dos decimales es nada se escribe 0.00, nunca -0.00.
.nl_no_minus_zero <- function(x) ifelse(abs(x) < 0.005, 0, x)

# A plot no taller than this stays on a page of an exported report together with its title.
# ES: Un gráfico no más alto que esto cabe en una página del informe exportado junto con su título.
.nl_page_height <- function(height) min(height, 840)

# A long text of the user written in the equivalent code, cut into lines so that it fits in the page of an exported report.
# ES: Un texto largo del usuario en el código equivalente, cortado en líneas para que quepa en la página del informe exportado.
# The notice of the parts of which one person says half or more.
# ES: El aviso de las partes de las que una persona dice la mitad o más.
.nl_dominated <- function(lang, which) sprintf(.nl_text(lang, "corpus", "dominated"), paste(which, collapse = ", "))

.nl_code_text <- function(x, width = 60) {
    if (nchar(encodeString(x)) <= width)
        return(encodeString(x, quote = "\""))
    words <- regmatches(x, gregexpr("[^ \n]*[ \n]*", x))[[1]]
    words <- words[nzchar(words)]
    line <- cumsum(c(0, diff(cumsum(nchar(words)) %/% width) > 0)) + 1
    pieces <- vapply(split(words, line), paste, "", collapse = "")
    paste0("paste0(\n    ", paste(encodeString(pieces, quote = "\""), collapse = ",\n    "), ")")
}

.nl_md_strong <- function(x) paste0("**", .nl_md_escape(x), "**")

# -----------------------------------------------------------------------------
# .nl_insert_notices()
#
# Input: results - the results group; options - self$options; messages - the
#   messages of this run, already translated.
# Output: one jmvcore Notice of type WARNING for each message, at the top of the
#   results, where jamovi shows warnings in every analysis.
#
# ES: Salida: un Notice de jmvcore de tipo WARNING por mensaje, arriba de los
# resultados, donde jamovi muestra las advertencias en todos los análisis.
# -----------------------------------------------------------------------------
.nl_insert_notices <- function(results, options, messages, tag = "nlNote",
                                 type = jmvcore::NoticeType$WARNING) {
    messages <- unique(trimws(gsub("[\r\n]+", " ", as.character(messages))))
    messages <- utils::head(messages[nzchar(messages)], 10)
    for (k in rev(seq_along(messages)))
        results$insert(1, jmvcore::Notice$new(options, name = paste0(".", tag, k),
                                              type = type, content = messages[k]))
    invisible(NULL)
}

# -----------------------------------------------------------------------------
# .nl_set_guide() / .nl_guide_md()
#
# Input: item - a Text result of the guides; title - the heading of the block;
#   items - the points of the guide (plain text); paragraphs - plain text shown as
#   paragraphs before the points; pairs - list of c(heading, body) shown as
#   paragraphs with a bold heading; closing - the same, after the points; label - the translated template of the
#   heading ("Guide: %s").
# Output: the guide as a native jamovi Text result (Markdown), without HTML or
#   inline styles, as jamovi asked AssumptionsLab (second review) and PLSsemLab
#   (1.2.0). Its title, "Guide: <title>", is the result's title, which sets the
#   guide apart from the tables and plots (jamovi, 2026-12-16: guidance may stay
#   in the results if it is clearly separated). Whether the guides go into a
#   report is the user's choice (two options of "Report Content"). Every text is
#   escaped for Markdown.
#
# ES: Salida: la guía como resultado Text nativo de jamovi (Markdown), sin HTML ni
# estilos en línea, como jamovi pidió a AssumptionsLab y PLSsemLab. Su título,
# «Guía: <título>», es el título del resultado, y es lo que separa la guía de las
# tablas y gráficos. Si las guías van al informe lo decide el usuario. Todo texto
# se escapa para Markdown.
# -----------------------------------------------------------------------------
.nl_guide_md <- function(items = character(), paragraphs = character(), pairs = list(), closing = list()) {
    with_heading <- function(pairs)
        vapply(pairs, function(p) if (nzchar(p[1])) paste(.nl_md_strong(p[1]), .nl_md_escape(p[2])) else .nl_md_escape(p[2]), character(1))
    body <- c(
        .nl_md_escape(paragraphs),
        with_heading(pairs),
        if (length(items) > 0)
            paste0("- ", .nl_md_escape(items), collapse = "\n"),
        with_heading(closing))
    paste(body, collapse = "\n\n")
}

# -----------------------------------------------------------------------------
# .nl_write()
# Puts the content in a Text result, with its title as a bold first line. When jamovi exports to
# PDF or Word it leaves out the title of a Text (seen in 28.21), and the blocks would run into each
# other without a name.
# ES: Pone el contenido en un resultado Text, con su título como primera línea en negrita. Al exportar
# a PDF o Word, jamovi deja fuera el título de un Text (visto en la 28.21), y los bloques quedarían
# seguidos y sin nombre.
# -----------------------------------------------------------------------------
.nl_write <- function(item, content, title = item$title) {
    force(title)    # read before it is emptied / se lee antes de vaciarlo
    item$setTitle("")
    item$setContent(paste(c(if (nzchar(title)) .nl_md_strong(title), content), collapse = "\n\n"))
    invisible(item)
}

.nl_set_guide <- function(item, title, items = character(), paragraphs = character(), pairs = list(),
                          label = "Guide: %s") {
    .nl_write(item, .nl_guide_md(items, paragraphs, pairs), sprintf(label, title))
}

# Writes a block of the report, or hides it when these data give it nothing to say.
# A paragraph with a name opens with it, in bold.
# ES: Escribe un bloque del informe, o lo oculta si estos datos no le dan nada que decir. Un párrafo con
# nombre se abre con él, en negrita.
.nl_set_text <- function(item, paragraphs) {
    if (length(paragraphs) > 0 && !is.null(names(paragraphs)))
        # A paragraph without a name, among named ones, has no heading.
        # ES: Un párrafo sin nombre, entre otros con nombre, no lleva encabezado.
        .nl_write(item, .nl_guide_md(pairs = Map(c, ifelse(nzchar(names(paragraphs)), paste0(names(paragraphs), "."), ""), paragraphs)))
    else if (length(paragraphs) > 0) .nl_write(item, .nl_guide_md(paragraphs = paragraphs))
    else item$setVisible(FALSE)
}

# The person of each document in a sentence: their code, or the row when nobody is named.
# ES: La persona de cada documento en una frase: su código, o la fila si no se nombra a nadie.
.nl_person_names <- function(corpus, names) ifelse(is.na(corpus$docs$person), names, corpus$docs$person)

# -----------------------------------------------------------------------------
# .nl_with_seed()
#
# Evaluates `expr` with a fixed seed and gives the session its random numbers back.
# stm changes the generator of the session, and jamovi keeps one R session for several
# analyses: without this, one analysis would change the numbers of another. The kind of
# generator is fixed too, so that a seed means the same in every session.
#
# ES: Evalúa `expr` con una semilla fija y devuelve a la sesión sus números aleatorios.
# stm cambia el generador de la sesión, y jamovi usa una misma sesión de R para varios
# análisis: sin esto, un análisis cambiaría los números de otro. También se fija el tipo de
# generador, para que una semilla signifique lo mismo en toda sesión.
# -----------------------------------------------------------------------------
.nl_with_seed <- function(seed, expr) {
    env <- globalenv()
    old_seed <- get0(".Random.seed", envir = env, inherits = FALSE)
    old_kind <- RNGkind()
    on.exit({
        suppressWarnings(do.call(RNGkind, as.list(old_kind)))
        if (is.null(old_seed)) rm(".Random.seed", envir = env)
        else assign(".Random.seed", old_seed, envir = env)
    })
    set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
    force(expr)
}

# -----------------------------------------------------------------------------
# .nl_keep_restart()
#
# jamovi's checkpoint stops a run that is out of date with an error whose code is
# "restart". Every handler that catches errors calls this first, so that the signal is
# never taken for a failure of the method (jamovi's review of MokkenLab 1.0.1).
#
# ES: El checkpoint de jamovi detiene una ejecución desactualizada con un error de código
# "restart". Todo manejador que captura errores llama primero a esta función, para que la
# señal nunca se tome por un fallo del método (revisión de MokkenLab 1.0.1).
# -----------------------------------------------------------------------------
.nl_keep_restart <- function(e) {
    if (identical(e$code, "restart"))
        stop(e)
    invisible(e)
}

# -----------------------------------------------------------------------------
# .nl_global_palette() / .nl_no_axes()
#
# Colours from the palette the user chose in jamovi's settings, carried by the `theme`
# that every render function receives; and a drawing without axes, for networks. From
# ItemSemanticLab.
# ES: Colores de la paleta que el usuario eligió en jamovi, que viene en el `theme` que
# recibe toda función de render; y un dibujo sin ejes, para las redes. De ItemSemanticLab.
# -----------------------------------------------------------------------------
.nl_global_palette <- function(n, theme, type = "fill") {
    palette <- if (is.list(theme)) theme$palette
    if (is.null(palette) || length(palette) != 1 || is.na(palette) || !nzchar(palette))
        palette <- "jmv"
    jmvcore::colorPalette(n, palette, type)
}

.nl_no_axes <- function() {
    blank <- ggplot2::element_blank()
    # ggtheme sets the elements of each side, which win over their parents.
    # ES: ggtheme define los elementos de cada lado, que ganan a sus padres.
    ggplot2::theme(
        axis.text = blank, axis.text.x = blank, axis.text.y = blank,
        axis.ticks = blank, axis.ticks.x = blank, axis.ticks.y = blank,
        axis.line = blank, axis.line.x = blank, axis.line.y = blank,
        axis.title = blank, axis.title.x = blank, axis.title.y = blank,
        panel.grid = blank, panel.grid.major = blank, panel.grid.minor = blank,
        panel.border = blank)
}
