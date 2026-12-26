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
# One small calculation with a known answer for each library of the module.
# ES: Un cálculo pequeño, con respuesta conocida, para cada librería del módulo.
#
# That a package loads does not prove that it works: a compiled package can load and
# fail on its first call. Each check runs the function that the module will use and
# compares the result with an answer known in advance. The texts are invented here, in
# Spanish and in English, and never come from the data of the user. This file does not
# depend on jmvcore.
#
# ES: Que un paquete cargue no demuestra que funcione: uno compilado puede cargar y
# fallar en la primera llamada. Cada comprobación ejecuta la función que usará el módulo y
# compara el resultado con una respuesta conocida. Los textos son inventados, en español
# y en inglés, y nunca vienen de los datos del usuario. Este archivo no depende de jmvcore.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# .nl_check_corpus()
#
# Output: list(dfm, theme): 24 short texts, half about school and half about health, in
#   two languages. The two themes share no word, so any method that separates topics must
#   recover them; the order of the words is fixed, so no random numbers are used.
# ES: 24 textos cortos, la mitad sobre la escuela y la mitad sobre la salud. Los dos temas
# no comparten palabras, así que todo método que separe temas debe recuperarlos.
# -----------------------------------------------------------------------------
.nl_check_corpus <- function(language = "es") {
    words <- switch(language,
        es = list(c("escuela", "maestra", "ni\u00f1os", "lecci\u00f3n", "examen", "libros", "pizarra", "recreo"),
                  c("hospital", "m\u00e9dico", "enfermera", "dolor", "medicina", "coraz\u00f3n", "fiebre", "cirug\u00eda")),
        en = list(c("school", "teacher", "children", "lesson", "exam", "books", "blackboard", "playground"),
                  c("hospital", "doctor", "nurse", "pain", "medicine", "heart", "fever", "surgery")))
    theme <- rep(1:2, each = 12)
    texts <- vapply(seq_along(theme), function(i) {
        position <- (i + c(0:5, 0, 2, 4, 1)) %% 8 + 1
        paste(words[[theme[i]]][position], collapse = " ")
    }, "")
    names(texts) <- sprintf("d%d", seq_along(texts))
    list(dfm = quanteda::dfm(.nl_tokens(texts)), theme = theme, words = words)
}

# TRUE when two classifications are the same one, whatever the numbers of the classes.
# ES: TRUE si dos clasificaciones son la misma, sea cual sea el número de cada clase.
.nl_same_classes <- function(a, b) {
    counts <- table(a, b)
    !anyNA(a) && all(dim(counts) == 2) && all(rowSums(counts > 0) == 1) && all(colSums(counts > 0) == 1)
}

# -----------------------------------------------------------------------------
# .nl_library_checks()
#
# Output: one function per library, in the order of the table. Each one returns TRUE when
#   the result is the expected one, FALSE when it is not, and stops when the library fails.
#
# ES: Una función por librería, en el orden de la tabla. Cada una devuelve TRUE si el
# resultado es el esperado, FALSE si no, y se detiene si la librería falla.
# -----------------------------------------------------------------------------
.nl_library_checks <- function() list(

    # The accents of Spanish are kept as part of the word.
    # ES: Las tildes del español se conservan como parte de la palabra.
    quanteda = function() {
        toks <- .nl_tokens(c(d1 = "\u00bfQu\u00e9 pas\u00f3? El ni\u00f1o llor\u00f3 2 veces.", d2 = "The child's story."))
        identical(as.list(toks), list(d1 = c("qu\u00e9", "pas\u00f3", "el", "ni\u00f1o", "llor\u00f3", "veces"),
                                      d2 = c("the", "child's", "story")))
    },

    # "uno dos dos tres": 3 distinct words out of 4.
    # ES: «uno dos dos tres»: 3 palabras distintas de 4.
    quanteda.textstats = function() {
        ttr <- quanteda.textstats::textstat_lexdiv(.nl_tokens(c(d1 = "uno dos dos tres")), measure = "TTR")$TTR
        corpus <- .nl_check_corpus("en")
        key <- quanteda.textstats::textstat_keyness(corpus$dfm, target = corpus$theme == 1, measure = "lr")
        isTRUE(all.equal(ttr, 0.75)) && setequal(key$feature[key$G2 > 0], corpus$words[[1]])
    },

    rainette = function() {
        corpus <- .nl_check_corpus("es")
        tree <- rainette::rainette(corpus$dfm, k = 2, min_segment_size = 0, min_split_members = 3)
        .nl_same_classes(rainette::cutree_rainette(tree, k = 2), corpus$theme)
    },

    # The same seed gives the same topics, and the random numbers of the session do not
    # change. The spectral start is the one that recovers the themes with every seed; the
    # LDA start missed them with 3 of 4 seeds on these short texts.
    # ES: La misma semilla da los mismos temas y los números aleatorios de la sesión no
    # cambian. El inicio espectral recupera los temas con toda semilla; el inicio LDA falló
    # con 3 de 4 semillas en estos textos cortos.
    stm = function() {
        corpus <- .nl_check_corpus("es")
        fit <- function() .nl_with_seed(1, stm::stm(corpus$dfm, K = 2, init.type = "Spectral", max.em.its = 20,
                                                    seed = 1, verbose = FALSE))$theta
        before <- get0(".Random.seed", envir = globalenv(), inherits = FALSE)
        theta <- fit()
        .nl_same_classes(max.col(theta), corpus$theme) && identical(theta, fit()) &&
            identical(before, get0(".Random.seed", envir = globalenv(), inherits = FALSE))
    },

    # Four seed words per construct: with two, the constructs came out exchanged with 2 of 40
    # random seeds; with four, with none.
    # ES: Cuatro palabras semilla por constructo: con dos, los constructos salieron
    # intercambiados con 2 de 40 semillas aleatorias; con cuatro, con ninguna.
    seededlda = function() {
        corpus <- .nl_check_corpus("es")
        seeds <- quanteda::dictionary(list(school = corpus$words[[1]][1:4], health = corpus$words[[2]][1:4]))
        fit <- .nl_with_seed(1, seededlda::textmodel_seededlda(corpus$dfm, seeds, max_iter = 200))
        identical(as.character(seededlda::topics(fit)), c("school", "health")[corpus$theme])
    },

    # A change of level with no other change: every value of B is above every value of A (NAP = 1), and scan finds the 4 points.
    # ES: Un cambio de nivel y nada más: todo valor de B supera a todo valor de A (NAP = 1), y scan encuentra los 4 puntos.
    SingleCaseES = function() {
        nap <- SingleCaseES::NAP(c(2, 3, 2, 3, 2), c(6, 7, 6, 7, 6))
        isTRUE(all.equal(nap$Est, 1)) && isTRUE(all.equal(SingleCaseES::NAP(1:4, 1:4)$Est, 0.5))
    },
    scan = function() {
        case <- scan::scdf(c(2, 3, 2, 3, 2, 6, 7, 6, 7, 6), phase_design = c(A = 5, B = 5))
        fit <- scan::plm(case, trend = FALSE, slope = FALSE)
        isTRUE(all.equal(unname(stats::coef(fit$full.model)), c(2.4, 4)))
    },

    # Words that appear together form one group per theme.
    # ES: Las palabras que aparecen juntas forman un grupo por tema.
    igraph = function() {
        nodes <- .nl_check_network("es")$nodes
        nrow(nodes) == 16 && length(unique(nodes$group)) == 2
    },

    ggplot2 = function() {
        built <- ggplot2::ggplot_build(.nl_network_plot(.nl_check_network("es"), c("grey40", "grey60")))
        nrow(ggplot2::get_layer_data(built, 2)) == 16
    }
)

# -----------------------------------------------------------------------------
# .nl_check_network() / .nl_network_plot()
#
# The network of the words of the test texts: which ones appear in the same text. The
# first returns only what is drawn (words, positions, links), which is what the image
# keeps in its state; the second draws it with igraph's layout and ggplot2, without
# ggraph (the plan leaves it out because of its weight).
# ES: La red de palabras de los textos de prueba. La primera función devuelve solo lo que se
# dibuja, que es lo que la imagen guarda en su estado; la segunda lo dibuja con ggplot2,
# sin ggraph (el plan la deja fuera por su peso).
# -----------------------------------------------------------------------------
.nl_check_network <- function(language) {
    corpus <- .nl_check_corpus(language)
    present <- as.matrix(corpus$dfm) > 0
    together <- crossprod(present)
    diag(together) <- 0
    graph <- igraph::graph_from_adjacency_matrix(together, mode = "undirected", weighted = TRUE)
    position <- .nl_with_seed(1, igraph::layout_with_fr(graph))
    ends <- igraph::as_edgelist(graph, names = FALSE)
    list(
        nodes = data.frame(word = igraph::V(graph)$name, x = position[, 1], y = position[, 2],
                           group = as.integer(igraph::components(graph)$membership)),
        links = data.frame(x = position[ends[, 1], 1], y = position[ends[, 1], 2],
                           xend = position[ends[, 2], 1], yend = position[ends[, 2], 2]))
}

.nl_network_plot <- function(network, colours) {
    ggplot2::ggplot(network$nodes, ggplot2::aes(x = .data$x, y = .data$y)) +
        ggplot2::geom_segment(data = network$links, colour = "grey70", linewidth = 0.4,
                              mapping = ggplot2::aes(xend = .data$xend, yend = .data$yend)) +
        ggplot2::geom_point(ggplot2::aes(fill = factor(.data$group)), shape = 21, size = 5) +
        ggplot2::geom_text(ggplot2::aes(label = .data$word), vjust = -1.1, size = 4) +
        ggplot2::scale_x_continuous(expand = ggplot2::expansion(0.12)) +
        ggplot2::scale_y_continuous(expand = ggplot2::expansion(0.12)) +
        ggplot2::scale_fill_manual(values = colours) +
        # Not in the scale: jamovi's theme brings its own fill scale, which replaces this one.
        # ES: No va en la escala: el tema de jamovi trae la suya, que sustituye a esta.
        ggplot2::guides(fill = "none")
}
