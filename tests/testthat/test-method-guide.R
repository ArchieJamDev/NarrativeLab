facts <- function(...) {
    out <- list(documents = 100L, people = 30L, moments = 1L, words = 5000L, content = 5000L, middle = 60L, segments = 200L)
    utils::modifyList(out, list(...))
}

test_that("the facts of the texts are counted by person and as whole numbers", {
    docs <- list(text = c("a b c", "d e", "f"), person = c("P1", "P1", "P2"), moment = NULL)
    out <- NarrativeLab:::.nl_guide_facts(docs, c(3, 2, 1), c(2, 2, 1))
    expect_identical(out$documents, 3L)
    expect_identical(out$words, 6L)
    expect_identical(out$content, 5L)
    expect_identical(out$middle, 2L)
    expect_identical(out$segments, 3L)
})

test_that("the verdicts follow the limits of the simulations", {
    verdicts <- NarrativeLab:::.nl_guide_verdicts
    expect_true(all(verdicts(facts(moments = 12L))[c("topics", "constructs", "worlds", "compare", "followup")] == "fits"))
    short <- verdicts(facts(people = 5L, content = 700L, segments = 99L, middle = 20L, words = 400L))
    expect_identical(unname(short[c("compare", "topics", "constructs", "worlds", "categories", "context", "followup")]),
                     c("few_people", "topics_no", "constructs_no", "few_segments", "short_texts", "few_words", "no_sessions"))
    some <- verdicts(facts(people = 19L, content = 1400L, moments = 9L))
    expect_identical(unname(some[c("compare", "constructs", "followup")]), c("small_groups", "constructs_some", "few_sessions"))
    expect_identical(unname(verdicts(facts(), "person")[c("compare", "worlds", "topics")]), rep("fits_person", 3))
})
