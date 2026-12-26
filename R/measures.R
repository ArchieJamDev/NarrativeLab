# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# Measures of a text: vocabulary and readability.
# ES: Medidas de un texto: vocabulario y legibilidad.
#
# One value per document. The vocabulary comes from the words of .nl_tokens(); the
# readability needs the sentences too, so it reads the text itself. This file does not
# depend on jmvcore.
#
# ES: Un valor por documento. El vocabulario sale de las palabras de .nl_tokens(); la
# legibilidad necesita también las frases, así que lee el texto. Este archivo no depende de
# jmvcore.
#
# Workflow
# 1. .nl_mattr(), .nl_mtld(), .nl_entropy()          words -> vocabulary
# 2. .nl_syllables()                                 word -> syllables
# 3. .nl_count_sentences(), .nl_readability()        text -> readability
# 4. .nl_measures()                                  documents -> one row each
#
# ES: Flujo: vocabulario a partir de las palabras; sílabas de cada palabra; legibilidad a
# partir del texto; y una fila por documento.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# .nl_mattr()
#
# Input: ids - the words of one document, as numbers; window.
# Output: the mean type-token ratio of every window of that many words (Covington &
#   McFall, 2010), or NA when the text is shorter. quanteda.textstats shortens the window
#   of every document to the shortest text instead, so that one brief answer changes the
#   values of all the others.
# ES: La media de la proporción de palabras distintas en todas las ventanas de ese tamaño, o
# NA si el texto es más corto. quanteda.textstats acorta la ventana de todos los documentos a
# la del texto más breve, y así una respuesta corta cambia los valores de las demás.
# -----------------------------------------------------------------------------
.nl_mattr <- function(ids, window) {
    n <- length(ids)
    if (n < window)
        return(NA_real_)
    # A word is new in a window when its previous use lies before the window: each word adds
    # one to the windows that hold it and not its previous use.
    # ES: Una palabra es nueva en una ventana si su uso anterior queda antes: cada palabra
    # suma uno a las ventanas que la contienen y no contienen su uso anterior.
    before <- .nl_previous(ids)
    first <- pmax(seq_len(n) - window + 1L, before + 1L, 1L)
    last <- pmin(seq_len(n), n - window + 1L)
    sum(pmax(last - first + 1, 0)) / ((n - window + 1) * window)
}

# The position of the previous use of each word (0 for the first one).
# ES: La posición del uso anterior de cada palabra (0 si es el primero).
.nl_previous <- function(ids) {
    order_ids <- order(ids)
    sorted <- ids[order_ids]
    before <- integer(length(ids))
    same <- which(sorted[-1] == sorted[-length(sorted)])
    before[order_ids[same + 1]] <- order_ids[same]
    before
}

# -----------------------------------------------------------------------------
# .nl_mtld()
#
# Input: ids - the words of one document, as numbers; threshold.
# Output: MTLD (McCarthy & Jarvis, 2010): how many words, on average, keep the type-token
#   ratio above the threshold, reading the text forwards and backwards. The remainder of the
#   text counts as a fraction of a stretch. NA with fewer than 100 words, the length from
#   which its authors tested it.
# ES: Cuántas palabras seguidas, de media, mantienen la proporción de palabras distintas por
# encima del umbral, leyendo hacia delante y hacia atrás. El resto final cuenta como una
# fracción de tramo. NA con menos de 100 palabras, la longitud desde la que lo probaron
# sus autores.
# -----------------------------------------------------------------------------
.nl_mtld <- function(ids, threshold = 0.72) {
    n <- length(ids)
    if (n < 100)
        return(NA_real_)
    one_way <- function(ids) {
        before <- .nl_previous(ids)
        factors <- 0
        start <- 1L
        types <- 0L
        for (i in seq_len(n)) {
            types <- types + (before[i] < start)
            if (types / (i - start + 1L) < threshold) {
                factors <- factors + 1
                start <- i + 1L
                types <- 0L
            }
        }
        if (start <= n)
            factors <- factors + (1 - types / (n - start + 1L)) / (1 - threshold)
        # No word is repeated: there is no stretch to count.
        # ES: Ninguna palabra se repite: no hay ningún tramo que contar.
        if (factors == 0) NA_real_ else n / factors
    }
    mean(c(one_way(ids), one_way(rev(ids))))
}

# Shannon's entropy of the words, in bits.
# ES: La entropía de Shannon de las palabras, en bits.
.nl_entropy <- function(ids) {
    p <- tabulate(ids) / length(ids)
    p <- p[p > 0]
    -sum(p * log2(p))
}

# -----------------------------------------------------------------------------
# .nl_syllables()
#
# Input: words - lower case; language - "es" or "en".
# Output: the number of syllables of each one, at least 1. The dictionary with which
#   quanteda counts them is English and jamovi leaves it out (DEVELOPER_GUIDE.md section 19).
#
# Spanish follows the rules of the Academy (Ortografía, 2010): a, e, o and an accented i or u
# are the centre of a syllable of their own; an i or u without accent joins its neighbour;
# h does not separate vowels; the u of que, qui, gue and gui is silent. tests/ compares them
# with a list divided by hand.
#
# English has no such rules: groups of vowels are counted, with the usual endings (silent e,
# -ed, -es, -le) and vowels that are apart (-ia-, -io- outside -tion).
#
# ES: El español sigue las reglas de la Academia: a, e, o y una i o u con tilde son centro de
# su propia sílaba; una i o u sin tilde se une a su vecina; la h no separa vocales; la u de
# que, qui, gue y gui es muda. El inglés no tiene reglas así: se cuentan grupos de vocales,
# con las terminaciones habituales.
# -----------------------------------------------------------------------------
.nl_syllables <- function(words, language) {
    count <- function(x, pattern) {
        hits <- gregexpr(pattern, x, perl = TRUE)
        vapply(hits, function(h) sum(h > 0), 1)
    }
    if (language == "es") {
        x <- gsub("([qg])u(?=[eéií])", "\\1", words, perl = TRUE)
        x <- gsub("y(?![aeiouáéíóúü])", "i", x, perl = TRUE)
        x <- gsub("(?<=[aeiouáéíóúü])h(?=[aeiouáéíóúü])", "", x, perl = TRUE)
        # A group of weak vowels alone (muy, viuda) is one centre.
        # ES: Un grupo de vocales débiles solas (muy, viuda) es un solo centro.
        n <- count(x, "[aeoáéóíú]|(?<![aeiouáéíóúü])[iuü]+(?![aeiouáéíóúü])")
        # An accented weak vowel next to another weak one is already counted once (construí).
        return(pmax(n, 1))
    }
    # don't has one syllable, didn't two.
    # ES: don't tiene una sílaba, didn't dos.
    apart <- grepl("[dst]n['\u2019]t$", words, perl = TRUE)
    x <- gsub("['\u2019]", "", words)
    # A silent e stays silent before an ending: safe-ty, some-times, move-ment.
    # ES: Una e muda sigue muda ante una terminación.
    x <- gsub("(?<=[aeiouy][^aeiouy])e(?=(ment|ly|less|ful|ty|times?|thing|one|day|where|body|ness)s?$)", "", x, perl = TRUE)
    x <- sub("^every(?=[bdtw])", "evry", x, perl = TRUE)
    n <- count(x, "[aeiouy]+")
    n <- n - count(x, "(?<=[^aeiouyl])e$|(?<=[aeiouy]l)e$|(?<=[^aeiouytd])ed$|(?<=[^aeiouyscxzgh])es$")
    # Vowels written together that are said apart, and consonants that carry a syllable.
    # ES: Vocales escritas juntas que se dicen aparte, y consonantes que forman sílaba.
    n <- n + count(x, "i[ao](?!u|n|l)|(?<![tscgln])ion|(?<=[^aeiouytc])ial|[aeouy]ing|eo(?![up])|(?<=cr)ea(?=t)|ea(?=lit)|ua(?=[lt])|ide(?=as?$)|iet|sm$|(?<=[ou])[iy]al$|ier$|[bdgpt]le[ds]$|^h?ours?$|ires?$|uel$")
    pmax(n + apart, 1)
}

# -----------------------------------------------------------------------------
# .nl_count_sentences()
#
# Input: text - the texts of .nl_documents(); language.
# Output: the number of sentences of each one: what ends in . ! ? or an ellipsis, and what
#   ends with a turn or a row (the mark .nl_turn). Common abbreviations do not end one. In a
#   transcript the full stops are of the person who transcribed: the report says so.
# ES: El número de frases: lo que acaba en . ! ? o puntos suspensivos, y lo que acaba con un
# turno o una fila. Las abreviaturas habituales no cierran frase. En una transcripción los
# puntos los puso quien transcribió: el informe lo dice.
# -----------------------------------------------------------------------------
.nl_abbreviations <- list(
    es = c("sr", "sra", "srta", "sres", "dr", "dra", "lic", "ing", "prof", "ud", "uds", "vd", "p", "ej",
           "av", "avda", "no", "núm", "pág", "art", "aprox", "tel", "ee", "uu"),
    en = c("mr", "mrs", "ms", "dr", "prof", "st", "vs", "e.g", "i.e", "approx", "jr", "sr"))

.nl_count_sentences <- function(text, language) {
    # "no" is also a whole answer: it is an abbreviation only before a number.
    # ES: «no» es también una respuesta completa: solo es abreviatura ante un número.
    short <- setdiff(.nl_abbreviations[[language]], "no")
    text <- gsub(paste0("(?i)(?<![\\p{L}])(", paste(gsub(".", "\\.", short, fixed = TRUE), collapse = "|"), ")\\."),
                 "\\1", text, perl = TRUE)
    parts <- strsplit(text, paste0("[.!?\u2026]+[\"'\u00bb\u201d\u2019)\\]]*(?=\\s|$)|", .nl_turn), perl = TRUE)
    vapply(parts, function(x) max(1L, sum(grepl("\\p{L}", x, perl = TRUE))), 1L, USE.NAMES = FALSE)
}

# -----------------------------------------------------------------------------
# .nl_readability()
#
# Input: words, sentences, syllables - the totals of each document; language.
# Output: for Spanish, Szigriszt-Pazos' perspicuity index (1993), read with the INFLESZ scale
#   (Barrio-Cantalejo et al., 2008); for English, Flesch's reading ease (1948). Both go up
#   when the text is easier, but they are different formulas: they are not compared.
# ES: En español, el índice de perspicuidad de Szigriszt-Pazos, que se lee con la escala
# INFLESZ; en inglés, la facilidad de lectura de Flesch. Los dos suben cuando el texto es más
# fácil, pero son fórmulas distintas: no se comparan.
# -----------------------------------------------------------------------------
.nl_readability <- function(words, sentences, syllables, language) {
    if (language == "es") 206.835 - 62.3 * syllables / words - words / sentences
    else 206.835 - 84.6 * syllables / words - 1.015 * words / sentences
}

# -----------------------------------------------------------------------------
# .nl_measures()
#
# Input: text - the texts of .nl_documents(); toks - their words, .nl_tokens(); language;
#   window - the words of each window of MATTR.
# Output: one row per document: words, types, ttr, mattr, mtld, entropy, sentences,
#   sentence_length, readability. A value that cannot be calculated is NA. Readability never counts the
#   numbers, whose syllables are not written.
# ES: Una fila por documento. Lo que no se puede calcular es NA. La legibilidad nunca cuenta los
# números, porque sus sílabas no están escritas.
# -----------------------------------------------------------------------------
.nl_measures <- function(text, toks, language, window = 50) {
    types <- quanteda::types(toks)
    ids <- lapply(unclass(toks), as.integer)
    is_word <- grepl("\\p{L}", types, perl = TRUE)
    syllables <- .nl_syllables(types, language)
    sentences <- .nl_count_sentences(text, language)
    rows <- lapply(seq_along(ids), function(i) {
        id <- ids[[i]]
        id <- id[id > 0]
        spoken <- id[is_word[id]]
        n <- length(id)
        distinct <- length(unique(id))
        data.frame(
            words = n, types = distinct,
            ttr = if (n > 0) distinct / n else NA_real_,
            mattr = .nl_mattr(id, window), mtld = .nl_mtld(id),
            entropy = if (n > 0) .nl_entropy(id) else NA_real_,
            sentences = sentences[i],
            sentence_length = if (length(spoken) > 0) length(spoken) / sentences[i] else NA_real_,
            readability = if (length(spoken) > 0)
                .nl_readability(length(spoken), sentences[i], sum(syllables[spoken]), language) else NA_real_)
    })
    do.call(rbind, rows)
}

# The step of the INFLESZ scale, or of Flesch's, of a readability value: 1 (very hard) to 5
# or 7 (very easy).
# ES: El escalón de la escala INFLESZ, o de la de Flesch: de 1 (muy difícil) a 5 o 7 (muy fácil).
.nl_reading_level <- function(value, language) {
    cuts <- if (language == "es") c(40, 55, 65, 80) else c(30, 50, 60, 70, 80, 90)
    findInterval(value, cuts) + 1L
}
