# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# Vocabulary and readability (R/measures.R), against quanteda and by hand.
# ES: Vocabulario y legibilidad, contra quanteda y a mano.
# -----------------------------------------------------------------------------
interviews <- utils::read.csv(test_path("..", "..", "data", "narrativelab_entrevistas_es.csv"),
                              fileEncoding = "UTF-8-BOM", encoding = "UTF-8")
docs <- NarrativeLab:::.nl_documents(interviews$respuesta, interviews$participante)
toks <- NarrativeLab:::.nl_tokens(docs$text)
found <- NarrativeLab:::.nl_measures(docs$text, toks, "es", window = 50)

test_that("the measures of the vocabulary are the ones of quanteda.textstats", {
    theirs <- quanteda.textstats::textstat_lexdiv(toks, c("TTR", "MATTR"), MATTR_window = 50)
    expect_equal(found$ttr, theirs$TTR)
    expect_equal(found$mattr, theirs$MATTR)
    expect_equal(found$entropy, quanteda.textstats::textstat_entropy(quanteda::dfm(toks))$entropy)
    expect_equal(found$words, unname(quanteda::ntoken(toks)))
    expect_equal(found$types, unname(quanteda::ntype(toks)))
})

test_that("a short text has no MATTR and does not change the one of the others", {
    text <- c(docs$text, short = "Una respuesta breve.")
    with_short <- NarrativeLab:::.nl_measures(text, NarrativeLab:::.nl_tokens(text), "es", 50)
    expect_equal(with_short$mattr, c(found$mattr, NA))
    expect_true(is.na(with_short$mtld[9]))
})

test_that("MTLD counts the stretches, and the last one as a part", {
    # a b a: the ratio falls to 0.67 at the third word, again and again: 40 stretches of 3.
    # ES: a b a: la proporción baja a 0,67 en la tercera palabra, una y otra vez.
    expect_equal(NarrativeLab:::.nl_mtld(rep(c(1, 2, 1), 40)), 3)
    # 100 different words and 20 repetitions: it never falls to 0.72, only a part is counted.
    # ES: nunca baja de 0,72: solo se cuenta una parte.
    ids <- c(1:100, 1:20)
    expect_equal(NarrativeLab:::.nl_mtld(ids), 120 / ((1 - 100 / 120) / 0.28))
    expect_true(is.na(NarrativeLab:::.nl_mtld(1:120)))
    expect_true(is.na(NarrativeLab:::.nl_mtld(rep(1, 99))))
})

# Divided by hand with the rules of the Academy (Ortografía, 2010).
# ES: Divididas a mano con las reglas de la Academia.
divided <- paste(
    "yo muy rey ma-yo le-yes rei-na bai-le cau-sa deu-da ciu-dad viu-da jui-cio cui-da-do pa-ís ma-rí-a rí-o ai-re",
    "o-í-do ba-úl le-ón po-e-ta te-a-tro ca-er le-er a-é-re-o a-e-ro-puer-to que quie-ro a-quí gue-rra gui-ta-rra",
    "ver-güen-za pin-güi-no a-gua cuo-ta gua-po len-gua an-ti-guo prohi-bir bú-ho ahu-mar a-hí al-co-hol co-he-te",
    "ve-hí-cu-lo al-mo-ha-da a-za-har rehu-sar cons-truir cons-truí hui-da je-sui-ta tam-bién des-pués can-ción ac-ción",
    "ha-cí-a dí-a dí-as ha-bí-a vi-ví-a-mos es-tu-dia es-tu-diáis lim-piéis buey u-ru-guay pa-ra-guay vio fue fui dio",
    "guion hé-ro-e lí-ne-a i-dio-ta mie-do fa-mi-lia tris-te-za ma-dre her-ma-na tra-ba-jo es-cue-la pue-blo puer-ta",
    "tie-ne tie-rra siem-pre nue-vo bue-no gra-cias o-fi-cio mer-ca-do en-fer-me-dad cui-da-do-ra de-sa-yu-no",
    "ha-bi-ta-ción pre-o-cu-pa-ción re-a-li-dad i-de-a pro-ve-er cre-ó te-ní-a-mos o-í-a-mos sa-lí-ais ley hoy voy ay",
    "a-yer pla-ya y o a e hier-ba hue-so huér-fa-no des-hue-sar ca-ca-hue-te trans-por-te ins-truc-ción obs-tá-cu-lo",
    "flú-or tran-se-ún-te ma-íz ra-íz re-ír son-re-ír ac-tú-a con-ti-nú-a con-ti-nua san-guí-ne-o quí-mi-ca á-gui-la",
    "si-guien-te al-guien ar-güir pa-ra-guas cin-cuen-ta trein-ta vein-tiún diez die-ci-séis")

test_that("the syllables in Spanish are the ones of a list divided by hand", {
    words <- strsplit(divided, " ")[[1]]
    counted <- NarrativeLab:::.nl_syllables(gsub("-", "", words), "es")
    expect_equal(words[counted != lengths(strsplit(words, "-"))], character())
    expect_gt(length(words), 140)
})

test_that("the syllables in English agree with the CMU dictionary, weighted by use", {
    # Speeches that were not used to write the rules (1789 to 1900).
    # ES: Discursos que no se usaron para escribir las reglas.
    skip_if_not_installed("nsyllable")
    dictionary <- nsyllable::data_syllables_en
    old <- unname(as.character(quanteda::data_corpus_inaugural)[1:28])
    used <- quanteda::colSums(quanteda::dfm(quanteda::tokens(old, remove_punct = TRUE, remove_numbers = TRUE)))
    used <- used[names(used) %in% names(dictionary)]
    ours <- NarrativeLab:::.nl_syllables(names(used), "en")
    theirs <- unname(dictionary[names(used)])
    expect_gt(sum(used[ours == theirs]) / sum(used), 0.95)
    # One hundredth of a syllable is less than one point of Flesch's scale.
    # ES: Una centésima de sílaba es menos de un punto en la escala de Flesch.
    expect_lt(abs(sum(used * ours) - sum(used * theirs)) / sum(used), 0.02)
})

test_that("sentences end at full stops and at the end of a turn, not at abbreviations", {
    turn <- paste0(" ", NarrativeLab:::.nl_turn, " ")
    text <- c("Vino el Dr. P\u00e9rez. \u00bfY luego? \u00a1Nada!", paste("No s\u00e9", "Creo que no", sep = turn),
              "Pens\u00e9... y me fui", "No. Nunca.")
    expect_equal(NarrativeLab:::.nl_count_sentences(text, "es"), c(3, 2, 2, 2))
    expect_equal(NarrativeLab:::.nl_count_sentences("Mr. Smith left. He said 3.5 days.", "en"), 2)
})

test_that("readability follows the published formulas and the INFLESZ scale", {
    read <- function(text, language) NarrativeLab:::.nl_measures(text, NarrativeLab:::.nl_tokens(text), language)$readability
    # Mi ma-dre vi-ve en ca-sa: 8 syllables in 5 words and 1 sentence.
    # ES: 8 sílabas en 5 palabras y 1 frase.
    expect_equal(read("Mi madre vive en casa.", "es"), 206.835 - 62.3 * 8 / 5 - 5)
    expect_equal(read("The cat sat down here.", "en"), 206.835 - 84.6 * 5 / 5 - 1.015 * 5)
    expect_equal(NarrativeLab:::.nl_reading_level(c(39, 40, 54, 60, 79, 81), "es"), c(1, 2, 2, 3, 4, 5))
    expect_equal(NarrativeLab:::.nl_reading_level(c(10, 65, 95), "en"), c(1, 4, 7))
})

test_that("labels that would hide each other are moved apart, in their order and only when needed", {
    apart <- NarrativeLab:::.nl_apart
    expect_equal(apart(c(1, 5, 9), 1), c(1, 5, 9))
    moved <- apart(c(3, 1, 3.01, 2.99), 0.5)
    expect_true(all(diff(sort(moved)) > 0.49))
    expect_equal(order(moved), order(c(3, 1, 3.01, 2.99)))
    expect_equal(apart(c(2, 2), 0), c(2, 2))
})
