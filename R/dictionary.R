# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# A dictionary of the user: categories (emotions, or anything else) and the words of each one.
# ES: Un diccionario del usuario: categorías (emociones u otra cosa) y las palabras de cada una.
#
# The module brings no dictionary: the lists that exist either ask not to be redistributed or were not made for the texts of the user.
# Here the dictionary is read as people keep them, its words are found in the texts as they were said, with their accents, the ones
# that are denied are told apart ("no tengo miedo"), and it is said how much of the text the dictionary recognises.
# ES: El módulo no trae ningún diccionario: los que existen piden no redistribuirse o no se hicieron para los textos del usuario. Aquí se
# lee el diccionario tal como la gente los guarda, se buscan sus palabras tal como se dijeron, con sus tildes, se separan las que se
# niegan («no tengo miedo») y se dice cuánto del texto reconoce el diccionario.
#
# None of these functions depends on jmvcore.
# ES: Ninguna de estas funciones depende de jmvcore.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# .nl_read_dictionary()
#
# The four ways in which a dictionary is written:
#   Sadness (-): sad*, cry*, broken heart       a category in a line, with its words separated by commas
#   # Sadness (-)                               or its name, and the words in the lines under it
#   sad<tab>Sadness<tab>1                       two columns copied from a spreadsheet; a third one with 0 leaves the word out
#   %  1<tab>Sadness  %  sad*<tab>1             the .dic files of LIWC
# "(+)" or "(-)" after the name says that the category is pleasant or unpleasant: the balance needs it.
# ES: Las cuatro formas de escribir un diccionario: una categoría por línea con sus palabras separadas por comas; su nombre y las
# palabras en las líneas de debajo; dos columnas copiadas de una hoja de cálculo (una tercera con 0 deja fuera la palabra); y los
# archivos .dic de LIWC. «(+)» o «(-)» tras el nombre dice que la categoría es agradable o desagradable: el balance lo necesita.
#
# Input: text - what the user wrote, one string or its lines.
# Output: list(categories: data.frame(name, sign: 1, -1 or 0); entries: data.frame(class, entry), without repetitions, in lower case;
#   empty: names of categories without words; lost: the lines that could not be placed; repeated: words in more than one category).
# ES: Salida: las categorías con su signo; las palabras sin repetir, en minúsculas; las categorías sin palabras; las líneas que no se
# pudieron situar; y las palabras que están en más de una categoría.
# -----------------------------------------------------------------------------
.nl_read_dictionary <- function(text) {
    lines <- gsub("\uE000", "\t", .nl_split_lines(text), fixed = TRUE)
    lines <- gsub("^[ \t]+|[ \t]+$", "", lines)
    lines <- lines[nzchar(lines)]
    names <- character()
    class <- integer()
    entry <- character()
    lost <- character()
    current <- 0L
    # The place of a category; one spelling for each, the first one.
    # ES: El lugar de una categoría; una sola forma de escribirla, la primera.
    place <- function(name) {
        name <- trimws(name)
        at <- match(tolower(name), tolower(names))
        if (is.na(at)) {
            names <<- c(names, name)
            at <- length(names)
        }
        at
    }
    add <- function(at, words) {
        words <- .nl_entries(words)
        class <<- c(class, rep(at, length(words)))
        entry <<- c(entry, words)
    }
    cells <- function(line) trimws(strsplit(line, "\t", fixed = TRUE)[[1]])
    marks <- which(lines == "%")
    if (length(marks) >= 2 && marks[1] == 1) {
        codes <- list()
        for (line in lines[seq_len(marks[2] - 2) + 1]) {
            parts <- strsplit(line, "[ \t]+")[[1]]
            codes[[parts[1]]] <- place(paste(parts[-1], collapse = " "))
        }
        for (line in lines[-seq_len(marks[2])]) {
            parts <- if (grepl("\t", line, fixed = TRUE)) cells(line) else strsplit(line, " +")[[1]]
            at <- unlist(codes[intersect(unlist(strsplit(parts[-1], "[ \t]+")), names(codes))])
            if (length(at) == 0) lost <- c(lost, line)
            for (one in at) add(one, parts[1])
        }
        lines <- character()
    }
    table_head <- "^(word|words|term|palabra|palabras|t\u00e9rmino|termino|entrada|entry)$"
    for (line in lines) {
        if (grepl("^#", line)) {
            name <- trimws(gsub("^#+|:$", "", line))
            if (nzchar(name)) current <- place(name) else lost <- c(lost, line)
        } else if (grepl("\t", line, fixed = TRUE) && !grepl("^[^\t]+:[ \t]", line)) {
            parts <- cells(line)
            value <- if (length(parts) > 2) suppressWarnings(as.numeric(sub(",", ".", parts[3], fixed = TRUE))) else 1
            if (grepl(table_head, parts[1], ignore.case = TRUE)) next
            if (length(parts) < 2 || !nzchar(parts[2]) || length(.nl_entries(parts[1])) == 0) lost <- c(lost, line)
            else if (is.na(value) || value != 0) add(place(parts[2]), parts[1])
        } else if (grepl("^[^:,;]{1,60}:", line)) {
            current <- place(sub(":.*$", "", line))
            add(current, sub("^[^:]*:", "", line))
        } else if (current > 0) add(current, line)
        else lost <- c(lost, line)
    }
    sign <- ifelse(grepl("\\(\\s*\\+\\s*\\)\\s*$", names), 1L, ifelse(grepl("\\(\\s*[-\u2212\u2013]\\s*\\)\\s*$", names), -1L, 0L))
    names <- trimws(sub("\\(\\s*[-+\u2212\u2013]\\s*\\)\\s*$", "", names))
    # The same name with and without its sign is one category.
    # ES: El mismo nombre con su signo y sin él es una sola categoría.
    same <- match(tolower(names), tolower(names))
    full <- sort(unique(same[class]))
    entries <- unique(data.frame(class = match(same[class], full), entry = entry, stringsAsFactors = FALSE))
    entries <- entries[order(entries$class), ]
    rownames(entries) <- NULL
    list(categories = data.frame(name = names[full], sign = vapply(full, function(i) { s <- sign[same == i]; c(s[s != 0], 0L)[1] }, 0L), stringsAsFactors = FALSE),
         entries = entries, empty = unique(names[!same %in% full]), lost = lost, repeated = unique(entries$entry[duplicated(entries$entry)]))
}

# The words and expressions of a list. An asterisk stands for any letters; an expression keeps its spaces.
# ES: Las palabras y expresiones de una lista. El asterisco vale por cualquier letra; una expresión conserva sus espacios.
.nl_entries <- function(x) {
    x <- gsub("\\*+", "*", gsub("\\s+", " ", .nl_search_terms(gsub("\t", " ", x, fixed = TRUE))))
    unique(.nl_straight(gsub("^[^\\p{L}\\p{N}*]+|[^\\p{L}\\p{N}*]+$", "", x, perl = TRUE)))
}
.nl_straight <- function(x) gsub("[\u2019\u2018\u00b4`]", "'", x)
.nl_no_accents <- function(x) chartr("\u00e1\u00e9\u00ed\u00f3\u00fa\u00fc", "aeiouu", x)

# -----------------------------------------------------------------------------
# .nl_match_types()
#
# Which words of the texts each pattern finds. Input: patterns; types - the different words of the texts.
# Output: data.frame(pattern, type), by position. Whole words are compared at once; only the ones with an asterisk are searched for.
# ES: Qué palabras de los textos encuentra cada patrón. Las palabras enteras se comparan de una vez; solo se buscan las que llevan
# asterisco.
# -----------------------------------------------------------------------------
.nl_match_types <- function(patterns, types, no_accents = FALSE) {
    types <- .nl_straight(types)
    if (no_accents) {
        types <- .nl_no_accents(types)
        patterns <- .nl_no_accents(patterns)
    }
    star <- grepl("*", patterns, fixed = TRUE)
    whole <- which(!star)
    by_name <- split(seq_along(types), types)
    found <- c(stats::setNames(by_name[patterns[whole]], NULL), lapply(which(star), function(i) {
        pattern <- patterns[i]
        if (grepl("^[^*]+\\*$", pattern)) which(startsWith(types, sub("*", "", pattern, fixed = TRUE)))
        else grep(utils::glob2rx(pattern, trim.head = FALSE), types, perl = TRUE)
    }))
    data.frame(pattern = rep(c(whole, which(star)), lengths(found)), type = as.integer(unlist(found)))
}

# -----------------------------------------------------------------------------
# .nl_negators
# The words that deny what follows, and the expressions where they do not ("sin embargo", "no solo").
# ES: Las palabras que niegan lo que sigue, y las expresiones en que no lo hacen («sin embargo», «no solo»).
# -----------------------------------------------------------------------------
.nl_negators <- list(
    es = c("no", "nunca", "jam\u00e1s", "tampoco", "sin", "ni", "nadie", "ning\u00fan", "ninguna", "ninguno", "nada"),
    en = c("not", "no", "never", "without", "neither", "nor", "nobody", "none", "nothing", "cannot", "hardly", "*n't"))
.nl_not_negated <- list(
    es = c("sin embargo", "sin duda", "sin dudas", "no solo", "no s\u00f3lo", "no solamente", "no obstante", "nada m\u00e1s"),
    en = c("not only", "no doubt", "without doubt", "nothing but", "not just"))

# -----------------------------------------------------------------------------
# .nl_find_entries()
#
# Input: padded - the words of the texts with a gap where there was punctuation (.nl_tokens(padding = TRUE)); entries - a data.frame(class,
#   entry); negators, exceptions - patterns; window - how many words before are looked at (0: none).
# Output: data.frame(doc, at, size, class, entry, negated): a row per use. `at` is the position among all the words and gaps, and `size`
#   how many words the expression has. A word counts once in each category; inside a longer expression of the category, only the
#   expression counts, as in quanteda::tokens_lookup(nested_scope = "key").
# A word is negated when a negator goes before it, up to `window` words away and with no punctuation in between: "No, estoy feliz" denies nothing.
# ES: Una fila por uso. Una palabra cuenta una vez en cada categoría; dentro de una expresión más larga de la categoría solo cuenta la
# expresión. Una palabra está negada si antes va una negación, a no más de `window` palabras y sin puntuación en medio: «No, estoy
# feliz» no niega nada.
# -----------------------------------------------------------------------------
.nl_find_entries <- function(padded, entries, negators = character(), exceptions = character(), window = 3, no_accents = FALSE) {
    types <- quanteda::types(padded)
    code <- unlist(unclass(padded), use.names = FALSE)
    doc <- rep(seq_along(padded), quanteda::ntoken(padded, remove_padding = FALSE))
    n <- length(code)
    # Where each expression is: the first place and the entry.
    # ES: Dónde está cada expresión: el primer lugar y la entrada.
    locate <- function(patterns, no_accents = FALSE) {
        parts <- strsplit(patterns, " ", fixed = TRUE)
        long <- lengths(parts)
        single <- which(long == 1)
        pairs <- .nl_match_types(patterns[single], types, no_accents)
        at_type <- split(seq_len(n), factor(code, seq_along(types)))
        places <- at_type[pairs$type]
        one <- data.frame(at = as.integer(unlist(places)), size = rep(1L, sum(lengths(places))), entry = single[rep(pairs$pattern, lengths(places))])
        several <- lapply(which(long > 1), function(i) {
            here <- NULL
            for (j in seq_len(long[i])) {
                type <- .nl_match_types(parts[[i]][j], types, no_accents)$type
                here <- if (j == 1) unlist(at_type[type], use.names = FALSE) else here[here + j - 1 <= n & code[pmin(here + j - 1, n)] %in% type]
                if (length(here) == 0) return(NULL)
            }
            here <- here[doc[here] == doc[here + long[i] - 1]]
            if (length(here) > 0) data.frame(at = here, size = long[i], entry = i)
        })
        do.call(rbind, c(list(one), several))
    }
    found <- locate(entries$entry, no_accents)
    found$class <- entries$class[found$entry]
    found <- found[order(found$class, found$at, -found$size, found$entry), ]
    found <- found[!duplicated(found[c("class", "at")]), ]
    # Inside an expression that began before it, in the same category.
    # ES: Dentro de una expresión que empezó antes, en la misma categoría.
    end <- found$at + found$size - 1
    before <- stats::ave(as.numeric(end), found$class, FUN = function(x) c(0, cummax(x)[-length(x)]))
    found <- found[end > before, ]
    denies <- rep(FALSE, n)
    if (window > 0 && length(negators) > 0) {
        denies[locate(negators)$at] <- TRUE
        denies[locate(exceptions)$at] <- FALSE
    }
    negated <- rep(FALSE, nrow(found))
    open <- rep(TRUE, nrow(found))
    for (step in seq_len(window)) {
        place <- found$at - step
        open <- open & place > 0
        open[open] <- doc[place[open]] == doc[found$at[open]] & code[place[open]] > 0
        negated[open] <- negated[open] | denies[place[open]]
    }
    # An entry that holds its own negation ("sin ganas") is what the user meant.
    # ES: Una entrada que lleva su propia negación («sin ganas») es lo que quiso decir el usuario.
    out <- data.frame(doc = doc[found$at], at = found$at, size = found$size, class = found$class, entry = found$entry, negated = negated)
    out <- out[order(out$at, out$class), ]
    rownames(out) <- NULL
    out
}

# -----------------------------------------------------------------------------
# .nl_dictionary_scores()
#
# Input: hits - .nl_find_entries(); words - how many each text has; sign - of the categories; negation - "apart": what is denied counts in no
#   category; "turn": besides, in the balance it counts on the other side; "count": it counts as any other.
# Output: list(percent: texts by categories, for each 100 words; balance: pleasant less unpleasant, or NULL without both signs; used: the hits
#   that count). NA for a text without words.
# ES: Por cada 100 palabras: el porcentaje de cada categoría y el balance, lo agradable menos lo desagradable (NULL si faltan signos). Lo negado no
# cuenta en ninguna categoría; con "turn", además, en el balance cuenta del otro lado; con "count" cuenta como lo demás.
# -----------------------------------------------------------------------------
.nl_dictionary_scores <- function(hits, words, sign, negation = "apart") {
    size <- ifelse(words > 0, words, NA)
    count <- function(hits) matrix(tabulate(hits$doc + length(words) * (hits$class - 1L), length(words) * length(sign)), length(words))
    used <- negation == "count" | !hits$negated
    good <- count(hits[used, ])
    net <- good - if (negation == "turn") count(hits[!used, ]) else 0
    list(percent = 100 * good / size, used = used,
         balance = if (any(sign > 0) && any(sign < 0)) c(100 * (net %*% sign) / size))
}

# -----------------------------------------------------------------------------
# .nl_dictionary_table()
# Output: a row per category: class, wrote and found (entries written and said), times, percent (of all the words), people, negated (uses that are
#   denied), top (the entry most used, as it is written), top_share (% of its uses). And, in `entries`, times of each entry.
# ES: Una fila por categoría: entradas escritas y dichas, usos, porcentaje de todas las palabras, personas, usos negados, la entrada más usada y su
# parte. Y en `entries`, los usos de cada entrada.
# -----------------------------------------------------------------------------
.nl_dictionary_table <- function(hits, used, entries, k, words, people) {
    times <- tabulate(hits$entry, nrow(entries))
    count <- function(rows) tabulate(hits$class[rows], k)
    counted <- tabulate(hits$entry[used], nrow(entries))
    top <- vapply(seq_len(k), function(i) { mine <- which(entries$class == i); mine[which.max(counted[mine])] }, 0L)
    total <- count(used)
    rows <- data.frame(class = seq_len(k), wrote = tabulate(entries$class, k), found = tabulate(entries$class[times > 0], k), times = total,
                       percent = 100 * total / sum(words), people = vapply(seq_len(k), function(i) length(unique(people[hits$doc[used & hits$class == i]])), 0L),
                       negated = count(hits$negated), top = ifelse(total > 0, entries$entry[top], ""),
                       top_share = ifelse(total > 0, 100 * counted[top] / total, NA), stringsAsFactors = FALSE)
    list(rows = rows, times = times)
}

# -----------------------------------------------------------------------------
# .nl_dictionary_coverage()
#
# How much of the texts the dictionary recognises, denied or not: of all the words, and of the ones that are not stop words.
# Input: stop_words; checkpoint not needed: it is a count.
# Output: list(rows: data.frame(said, known, percent) for all the words and for the content words; each: % of all the words of each text; missing:
#   the most used content words that no category has, with times and people).
# ES: Cuánto de los textos reconoce el diccionario, negado o no: de todas las palabras y de las que no son vacías. Y las palabras con
# contenido más usadas que no están en ninguna categoría.
# -----------------------------------------------------------------------------
.nl_dictionary_coverage <- function(padded, hits, people, stop_words = character()) {
    types <- quanteda::types(padded)
    code <- unlist(unclass(padded), use.names = FALSE)
    doc <- rep(seq_along(padded), quanteda::ntoken(padded, remove_padding = FALSE))
    known <- rep(FALSE, length(code))
    known[rep(hits$at, hits$size) + sequence(hits$size) - 1L] <- TRUE
    word <- code > 0
    content <- word
    content[word] <- !types[code[word]] %in% stop_words
    row <- function(which) data.frame(said = sum(which), known = sum(which & known), percent = 100 * sum(which & known) / max(1, sum(which)))
    left <- which(content & !known)
    times <- tabulate(code[left], length(types))
    pairs <- unique(cbind(code[left], people[doc[left]]))
    said_by <- tabulate(pairs[, 1], length(types))
    order <- order(-times, -said_by, types)
    order <- order[times[order] > 0]
    total <- tabulate(doc[word], length(padded))
    list(rows = rbind(row(word), row(content)), each = 100 * tabulate(doc[word & known], length(padded)) / ifelse(total > 0, total, NA),
         missing = data.frame(term = types[order], times = times[order], people = said_by[order], stringsAsFactors = FALSE))
}

# -----------------------------------------------------------------------------
# .nl_drop_unfound()
# A category with no word in the texts has no score: 0 for everyone would read as a finding. It is left out of the calculation.
# Input: dictionary - .nl_read_dictionary(); hits - .nl_find_entries() with its entries.
# Output: list(dictionary: without those categories; lost: data.frame(name, wrote) of the ones left out).
# ES: Una categoría sin ninguna palabra en los textos no tiene puntuación: un 0 para todos se leería como un hallazgo. Queda fuera del
# cálculo.
# -----------------------------------------------------------------------------
.nl_drop_unfound <- function(dictionary, hits) {
    k <- nrow(dictionary$categories)
    keep <- which(tabulate(hits$class, k) > 0)
    lost <- data.frame(name = dictionary$categories$name, wrote = tabulate(dictionary$entries$class, k), stringsAsFactors = FALSE)
    lost <- lost[setdiff(seq_len(k), keep), ]
    entries <- dictionary$entries[dictionary$entries$class %in% keep, ]
    entries$class <- match(entries$class, keep)
    rownames(entries) <- NULL
    dictionary$categories <- dictionary$categories[keep, , drop = FALSE]
    rownames(dictionary$categories) <- NULL
    dictionary$entries <- entries
    list(dictionary = dictionary, lost = lost)
}

# -----------------------------------------------------------------------------
# .nl_dictionary_words()
# The words behind each category, as they were said. Output: class, term, times, percent (of the uses of the category), people, in that order.
# ES: Las palabras que hay detrás de cada categoría, tal como se dijeron.
# -----------------------------------------------------------------------------
.nl_dictionary_words <- function(padded, hits, people, top = 8) {
    if (nrow(hits) == 0)
        return(data.frame(class = integer(), term = character(), times = integer(), percent = numeric(), people = integer()))
    types <- quanteda::types(padded)
    code <- unlist(unclass(padded), use.names = FALSE)
    term <- types[code[hits$at]]
    for (i in which(hits$size > 1))
        term[i] <- paste(types[code[hits$at[i] + seq_len(hits$size[i]) - 1L]], collapse = " ")
    key <- paste(hits$class, term)
    first <- !duplicated(key)
    out <- data.frame(class = hits$class[first], term = term[first], times = as.integer(table(factor(key, key[first]))),
                      people = vapply(split(people[hits$doc], factor(key, key[first])), function(x) length(unique(x)), 0L), stringsAsFactors = FALSE)
    out$percent <- 100 * out$times / tabulate(hits$class)[out$class]
    out <- out[order(out$class, -out$times, -out$people, out$term), ]
    out <- out[stats::ave(seq_len(nrow(out)), out$class, FUN = seq_along) <= top, ]
    rownames(out) <- NULL
    out
}

# -----------------------------------------------------------------------------
# .nl_dictionary_passages()
# Some uses of each category with the words around them, spread along the texts. Output: class, doc, negated, text; the word goes in square brackets.
# ES: Algunos usos de cada categoría con las palabras que los rodean, repartidos a lo largo de los textos. La palabra va entre corchetes.
# -----------------------------------------------------------------------------
.nl_dictionary_passages <- function(padded, hits, around = 8, most = 5) {
    types <- c("\u00b7", quanteda::types(padded))
    code <- unlist(unclass(padded), use.names = FALSE)
    doc <- rep(seq_along(padded), quanteda::ntoken(padded, remove_padding = FALSE))
    said <- function(at, d) {
        at <- at[at > 0 & at <= length(code)]
        at <- at[doc[at] == d]
        text <- paste(types[code[at] + 1L], collapse = " ")
        trimws(gsub("( ?\u00b7)+", ",", text))
    }
    chosen <- unlist(lapply(split(seq_len(nrow(hits)), hits$class), function(x) {
        if (length(x) <= most) return(x)
        # The denied ones first: they are the ones to check.
        # ES: Primero las negadas: son las que hay que revisar.
        no <- x[hits$negated[x]]
        no <- utils::head(no, ceiling(most / 2))
        yes <- setdiff(x[!hits$negated[x]], no)
        c(no, yes[unique(round(seq(1, length(yes), length.out = min(length(yes), most - length(no)))))])
    }), use.names = FALSE)
    h <- hits[chosen, ]
    text <- vapply(seq_len(nrow(h)), function(i) {
        at <- h$at[i]
        last <- at + h$size[i] - 1L
        paste(said(at - around:1, h$doc[i]), sprintf("[%s]", said(at:last, h$doc[i])), said(last + 1:around, h$doc[i]))
    }, "")
    data.frame(class = h$class, doc = h$doc, negated = h$negated, text = trimws(gsub(" ,", ",", gsub("^[ ,]+|[ ,]+$", "", text))), stringsAsFactors = FALSE)
}

# -----------------------------------------------------------------------------
# .nl_trajectory()
#
# How each category goes from the start to the end of the texts, each cut into parts of the same number of words.
# Input: hits - the ones that count; sign, negation - as in .nl_dictionary_scores(); parts; least - words that each part needs.
# Output: list(scores: texts by categories (and balance) stacked by part, `unit` and `third` as .nl_thirds(); used: how many texts are long enough),
#   ready for .nl_within() when there are three parts.
# ES: Cómo va cada categoría del principio al final de los textos, cortados en partes con el mismo número de palabras. Solo entran los textos con
# bastantes palabras en cada parte.
# -----------------------------------------------------------------------------
.nl_trajectory <- function(padded, hits, sign, parts = 3, negation = "apart", least = 10) {
    code <- unlist(unclass(padded), use.names = FALSE)
    doc <- rep(seq_along(padded), quanteda::ntoken(padded, remove_padding = FALSE))
    n <- length(padded)
    total <- tabulate(doc[code > 0], n)
    place <- stats::ave(as.numeric(code > 0), doc, FUN = cumsum)
    part <- pmin(parts, floor(parts * (place - 0.5) / pmax(total[doc], 1)) + 1)
    long <- total >= parts * least
    size <- tabulate((doc + n * (part - 1))[code > 0], n * parts)
    size[rep(!long, parts)] <- 0
    inside <- hits
    inside$doc <- as.integer(hits$doc + n * (part[hits$at] - 1))
    made <- .nl_dictionary_scores(inside, size, sign, negation)
    list(scores = unname(cbind(made$percent, made$balance)), unit = rep(seq_len(n), parts), third = factor(rep(seq_len(parts), each = n)), used = sum(long))
}

# The mean of the people in each part, for the plot. Output: data.frame(class, part, level, value).
# ES: La media de las personas en cada parte, para el gráfico.
.nl_trajectory_means <- function(made, people, level = NULL) {
    known <- !is.na(made$scores[, 1])
    if (is.null(level)) level <- factor(rep("", length(people)))
    level <- level[made$unit]
    known <- known & !is.na(level)
    each <- stats::aggregate(made$scores[known, , drop = FALSE], list(person = people[made$unit][known], part = as.integer(made$third)[known], level = level[known]), mean)
    mean_of <- stats::aggregate(each[-(1:3)], each[c("part", "level")], mean)
    k <- ncol(made$scores)
    data.frame(class = rep(seq_len(k), each = nrow(mean_of)), part = rep(mean_of$part, k), level = rep(mean_of$level, k), value = unlist(mean_of[-(1:2)], use.names = FALSE))
}

# -----------------------------------------------------------------------------
# .nl_within_groups()
#
# Whether the change from the first third to the last one is the same in the groups. When some stories improve and others get worse, the
# change of the whole is zero, and only this comparison sees it.
# Input: thirds - .nl_trajectory(parts = 3); people; level - factor, one per text.
# Output: a row per category and level after the first one: score, level, base, estimate, lower, upper, p, adjusted (Holm); NULL when there are
#   not two groups with enough people.
# ES: Si el cambio del primer tercio al último es igual en los grupos. Cuando unas historias mejoran y otras empeoran, el cambio del conjunto es
# cero, y solo esta comparación lo ve. NULL si no hay dos grupos con bastantes personas.
# -----------------------------------------------------------------------------
.nl_within_groups <- function(thirds, people, level, shuffles = 4999, seed = 1234, width = 95) {
    n <- length(people)
    change <- thirds$scores[2 * n + seq_len(n), , drop = FALSE] - thirds$scores[seq_len(n), , drop = FALSE]
    use <- !is.na(change[, 1]) & !is.na(level)
    if (sum(use) == 0)
        return(NULL)
    who <- match(people[use], unique(people[use]))
    y <- unname(rowsum(change[use, , drop = FALSE], who)) / tabulate(who)
    columns <- .nl_effect_columns(data.frame(group = level[use][match(seq_len(max(who)), who)]))
    found <- if (!is.null(columns)) .nl_effect_test(y, columns$x, shuffles, seed, width)
    if (is.null(found))
        return(NULL)
    out <- cbind(columns$info[found$column, c("level", "base")], found[-1])
    out$adjusted <- stats::p.adjust(out$p, "holm")
    rownames(out) <- NULL
    out
}
