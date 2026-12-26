# -----------------------------------------------------------------------------
# NarrativeLab
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
# This file is part of NarrativeLab; see the GNU General Public License v3.0 or
# later in the LICENSE file.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# A single case: one person, or a few, measured session after session, before and during something that changes.
# ES: Un caso único: una persona, o unas pocas, medida sesión tras sesión, antes y durante algo que cambia.
#
# The effect sizes are the ones of SingleCaseES (Pustejovsky, Chen, Swan) and the regression by phases and the randomisation test, the ones of
# scan (Wilbert, Lüke): this file puts the sessions in order, says which phase is compared with which, and guards what those packages
# take for granted.
# ES: Los tamaños del efecto son los de SingleCaseES, y la regresión por fases y la prueba al azar, las de scan: este archivo ordena las
# sesiones, dice qué fase se compara con cuál y cuida lo que esos paquetes dan por hecho.
#
# None of these functions depends on jmvcore.
# ES: Ninguna de estas funciones depende de jmvcore.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# .nl_session_time()
# The moments of one person as numbers that can be put in order: 8, "8,5", "session 8", "2026-03-01"; NULL when they are not numbers, and
# then the order of the data is the one of the sessions.
# ES: Los momentos de una persona como números que se pueden ordenar; NULL cuando no lo son, y entonces vale el orden de los datos.
# -----------------------------------------------------------------------------
.nl_session_time <- function(moment) {
    moment <- trimws(as.character(moment))
    number <- suppressWarnings(as.numeric(sub(",", ".", moment, fixed = TRUE)))
    if (!anyNA(number))
        return(number)
    day <- "^[0-9]{4}-[0-9]{2}-[0-9]{2}$"
    if (all(grepl(day, moment))) {
        days <- as.numeric(as.Date(moment, optional = TRUE))
        return(if (!anyNA(days)) days)
    }
    around <- tolower(gsub("[0-9]+", "#", moment))
    if (all(grepl("^[^#]*#[^#]*$", around)) && length(unique(around)) == 1)
        as.numeric(gsub("[^0-9]", "", moment))
}

# -----------------------------------------------------------------------------
# .nl_sessions()
#
# Input: one value per row of the data, or per interview of the box: person; moment - NULL or "" when it is not said; phase.
# Output: list(row: data.frame(person, session, use) for each row, where `session` is its place in `sessions`; sessions: one row per
#   session, the ones of a person together and in order: person, label, phase, time, run (which stretch of equal phases it is in);
#   within: the people whose sessions are numbered again in each phase; no_phase: rows without a phase).
# The rows of a person with the same moment and phase are one session. When the moments begin again in each phase (A 1, 2, 3; B 1, 2, 3) the
# phases go one after the other, in the order of the data.
# ES: Las filas de una persona con el mismo momento y la misma fase son una sesión. Si los momentos vuelven a empezar en cada fase, las
# fases van una tras otra, en el orden de los datos.
# -----------------------------------------------------------------------------
.nl_sessions <- function(person, moment, phase) {
    clean <- function(x) { x <- trimws(as.character(x)); x[is.na(x)] <- ""; x }
    person <- clean(person)
    phase <- clean(phase)
    phase <- phase[match(tolower(phase), tolower(phase))]
    n <- length(person)
    moment <- if (is.null(moment)) rep("", n) else clean(moment)
    use <- nzchar(person) & nzchar(phase)
    row <- rep(NA_integer_, n)
    sessions <- NULL
    again <- character()
    for (who in unique(person[use])) {
        mine <- which(use & person == who)
        m <- moment[mine]
        p <- phase[mine]
        # Without a moment, each row is a session.
        # ES: Sin momento, cada fila es una sesión.
        if (!all(nzchar(m)))
            m <- as.character(seq_along(mine))
        key <- paste(tolower(m), p, sep = "\r")
        first <- !duplicated(key)
        label <- m[first]
        run <- p[first]
        time <- .nl_session_time(label)
        within <- anyDuplicated(tolower(label)) > 0
        if (within) {
            again <- c(again, who)
            block <- match(run, unique(run))
            order <- if (is.null(time)) order(block) else order(block, time)
            label <- paste(run, label)
            time <- NULL
        } else
            order <- if (is.null(time)) seq_along(label) else order(time)
        time <- if (is.null(time)) seq_along(order) else time[order]
        row[mine] <- length(sessions$person) + match(key, key[first][order])
        run <- run[order]
        sessions <- rbind(sessions, data.frame(person = who, label = label[order], phase = run, time = time,
                                               run = cumsum(c(TRUE, run[-1] != run[-length(run)])), stringsAsFactors = FALSE))
    }
    list(row = row, sessions = sessions, within = again, no_phase = sum(nzchar(person) & !nzchar(phase)))
}

# -----------------------------------------------------------------------------
# .nl_case_phases()
#
# Input: sessions - from .nl_sessions(), with `value` (NA when it could not be measured).
# Output: a row per person and stretch of equal phases: person, run, phase, name (the phase, with its number when it comes back: "A 2"), base
#   (whether it is a baseline: the phase of the first session of the person), n, mean, sd, median, low, high, trend (change by session, least
#   squares) and with (the row of the baseline it is compared with: the one before it that is nearest; NA for a baseline).
# ES: Una fila por persona y tramo de fases iguales. La línea base es la fase de la primera sesión de la persona, y cada otra fase se
# compara con la línea base anterior más cercana.
# -----------------------------------------------------------------------------
.nl_case_phases <- function(sessions) {
    key <- paste(sessions$person, sessions$run, sep = "\r")
    out <- do.call(rbind, lapply(unique(key), function(k) {
        x <- sessions[key == k, ]
        known <- !is.na(x$value)
        y <- x$value[known]
        time <- x$time[known]
        n <- length(y)
        data.frame(person = x$person[1], run = x$run[1], phase = x$phase[1], sessions = nrow(x), n = n, mean = if (n > 0) mean(y) else NA,
                   sd = if (n > 1) stats::sd(y) else NA, median = if (n > 0) stats::median(y) else NA, low = if (n > 0) min(y) else NA,
                   high = if (n > 0) max(y) else NA, trend = if (n > 2) stats::cov(time, y) / stats::var(time) else NA,
                   from = min(x$time), to = max(x$time), stringsAsFactors = FALSE)
    }))
    out$base <- out$phase == out$phase[match(out$person, out$person)]
    time <- stats::ave(seq_len(nrow(out)), out$person, out$phase, FUN = seq_along)
    comes_back <- stats::ave(time, out$person, out$phase, FUN = max) > 1
    out$name <- ifelse(comes_back, paste(out$phase, time), out$phase)
    out$with <- vapply(seq_len(nrow(out)), function(i) {
        before <- which(out$person == out$person[i] & out$run < out$run[i] & out$base)
        if (out$base[i] || length(before) == 0) NA_integer_ else max(before)
    }, 0L)
    out
}

# The values of a row of .nl_case_phases().
# ES: Los valores de una fila de .nl_case_phases().
.nl_phase_values <- function(sessions, phases, i) {
    mine <- sessions$person == phases$person[i] & sessions$run == phases$run[i] & !is.na(sessions$value)
    sessions[mine, c("time", "value")]
}

# -----------------------------------------------------------------------------
# .nl_case_effects()
#
# The change from each baseline to the phase that follows it. Input: direction - what was expected: "up", "down" or "none"; width - of the
#   intervals, in %; least - sessions with a value that each phase needs.
# Output: a row per comparison: person, base, phase (names), i, j (rows of `phases`), na, nb, difference (of means), percent and its interval
#   (100 (exp(LRR) - 1); NA when a mean is not above 0), smd and its interval (NA when the baseline does not vary), nap and tau (Tau-BC, which takes
#   the trend of the baseline away) and theirs, in the direction expected (up, when none was said); steady (tau of the baseline with time and its p).
#   With fewer sessions than `least`, only the means.
# NAP: of all the pairs of a session of each phase, in how many the second is better. At its limits its standard error is not one, and its
# interval is left out.
# ES: El cambio de cada línea base a la fase que la sigue. NAP: de todas las parejas con una sesión de cada fase, en cuántas la segunda es
# mejor. En sus extremos su error típico deja de serlo, y no se da su intervalo. Con menos sesiones que `least`, solo las medias.
# -----------------------------------------------------------------------------
.nl_case_effects <- function(sessions, phases, direction = "none", width = 95, least = 3) {
    better <- if (direction == "down") "decrease" else "increase"
    level <- width / 100
    pairs <- which(!is.na(phases$with))
    if (length(pairs) == 0)
        return(NULL)
    empty <- c(est = NA_real_, lower = NA_real_, upper = NA_real_)
    index <- function(call) {
        x <- tryCatch(suppressWarnings(call), error = function(e) NULL)
        x <- if (is.null(x)) empty else c(est = x$Est[1], lower = x$CI_lower[1], upper = x$CI_upper[1])
        if (!is.finite(x[["est"]])) empty else x
    }
    do.call(rbind, lapply(pairs, function(j) {
        i <- phases$with[j]
        before <- .nl_phase_values(sessions, phases, i)
        a <- before$value
        b <- .nl_phase_values(sessions, phases, j)$value
        enough <- length(a) >= least && length(b) >= least
        lrr <- if (enough && min(a, b) >= 0 && mean(a) > 0 && mean(b) > 0)
            index(SingleCaseES::LRRi(a, b, scale = "other", confidence = level)) else empty
        smd <- if (enough && stats::sd(a) > 0) index(SingleCaseES::SMD(a, b, confidence = level)) else empty
        nap <- if (enough) index(SingleCaseES::NAP(a, b, improvement = better, confidence = level)) else empty
        tau <- if (enough) index(SingleCaseES::Tau_BC(a, b, improvement = better, confidence = level, warn = FALSE)) else empty
        if (nap[["est"]] %in% c(0, 1)) nap[-1] <- NA
        if (abs(tau[["est"]]) %in% 1) tau[-1] <- NA
        steady <- if (length(a) >= 4 && stats::sd(a) > 0) suppressWarnings(stats::cor.test(before$time, a, method = "kendall"))
        percent <- 100 * (exp(lrr) - 1)
        data.frame(person = phases$person[j], base = phases$name[i], phase = phases$name[j], i = i, j = j, na = length(a), nb = length(b),
                   difference = if (length(a) > 0 && length(b) > 0) mean(b) - mean(a) else NA,
                   percent = percent[["est"]], percent_lower = percent[["lower"]], percent_upper = percent[["upper"]],
                   smd = smd[["est"]], smd_lower = smd[["lower"]], smd_upper = smd[["upper"]],
                   nap = nap[["est"]], nap_lower = nap[["lower"]], nap_upper = nap[["upper"]],
                   tau = tau[["est"]], tau_lower = tau[["lower"]], tau_upper = tau[["upper"]],
                   steady = if (is.null(steady)) NA else unname(steady$estimate), steady_p = if (is.null(steady)) NA else steady$p.value,
                   stringsAsFactors = FALSE)
    }))
}

# -----------------------------------------------------------------------------
# .nl_case_alike()
# How much each session resembles the one before it, once the mean of its phase is taken away: the autocorrelation of lag 1 of each person.
# NA with fewer than six sessions or no variation. The tests take the sessions as independent, and they are not when this is far from 0.
# ES: Cuánto se parece cada sesión a la anterior, quitada la media de su fase: la autocorrelación de orden 1 de cada persona.
# -----------------------------------------------------------------------------
.nl_case_alike <- function(sessions) vapply(split(sessions, factor(sessions$person, unique(sessions$person))), function(x) {
    x <- x[!is.na(x$value), ]
    rest <- x$value - stats::ave(x$value, x$run)
    n <- length(rest)
    if (n < 6 || sum(rest^2) < 1e-12) return(NA_real_)
    next_to <- x$run[-1] == x$run[-n]
    sum((rest[-1] * rest[-n])[next_to]) / sum(rest^2)
}, 0)

# -----------------------------------------------------------------------------
# .nl_case_regression()
#
# The piecewise regression of scan::plm() for each comparison with at least `least` sessions in each phase: value = start + trend of the baseline +
#   change of level at the first session of the phase + change of the trend. Input: ar - 1 to let neighbouring sessions resemble each other.
# Output: a row per comparison and term: person, base, phase, term ("trend", "level", "slope"), estimate, se, lower, upper, p; NULL without any.
# ES: La regresión por tramos de scan::plm(): tendencia de la línea base, cambio de nivel en la primera sesión de la fase y cambio de la
# tendencia. Con ar = 1, las sesiones vecinas pueden parecerse.
# -----------------------------------------------------------------------------
.nl_case_regression <- function(sessions, phases, ar = 0, width = 95, least = 5) {
    pairs <- which(!is.na(phases$with))
    do.call(rbind, lapply(pairs, function(j) {
        i <- phases$with[j]
        a <- .nl_phase_values(sessions, phases, i)
        b <- .nl_phase_values(sessions, phases, j)
        if (nrow(a) < least || nrow(b) < least || stats::sd(c(a$value, b$value)) == 0)
            return(NULL)
        case <- scan::scdf(c(a$value, b$value), mt = c(a$time, b$time), phase_design = c(A = nrow(a), B = nrow(b)))
        # scan writes a progress of its own when a model cannot be fitted: it is not for the report.
        # ES: Lo que scan escribe cuando un modelo no se puede ajustar no es para el informe.
        fit <- tryCatch(suppressWarnings(suppressMessages(scan::plm(case, AR = ar)$full.model)), error = function(e) NULL)
        if (is.null(fit))
            return(NULL)
        x <- if (inherits(fit, "gls")) summary(fit)$tTable else stats::coef(summary(fit))
        x <- x[c("mt", "phaseB", "interB"), , drop = FALSE]
        reach <- stats::qt(0.5 + width / 200, nrow(a) + nrow(b) - 4) * x[, 2]
        data.frame(person = phases$person[j], base = phases$name[i], phase = phases$name[j], term = c("trend", "level", "slope"),
                   estimate = x[, 1], se = x[, 2], lower = x[, 1] - reach, upper = x[, 1] + reach, p = x[, 4], row.names = NULL,
                   stringsAsFactors = FALSE)
    }))
}

# -----------------------------------------------------------------------------
# .nl_case_random()
#
# The randomisation test of scan::rand_test(): how often a draw of the first session of the second phase gives a difference like the one seen. It only means
#   something when that session was really drawn, among the ones that left at least `limit` sessions in each phase.
# Output: list(p; observed: mean difference, averaged over the people; draws; arrangements: how many starts were possible in all; exact; smallest: the lowest p that this
#   design can give; values, times: the distribution); or a string that says why it cannot be done: "phases" (each person needs two phases), "limit" (a phase
#   is shorter than the limit).
# With several people each one has its own draw. Above `shuffles` arrangements that many are drawn, and the one that happened counts among them.
# ES: La prueba de aleatorización de scan: cada cuánto un sorteo de la primera sesión de la segunda fase da una diferencia como la vista. Solo
# significa algo si esa sesión se sorteó de verdad, entre las que dejaban al menos `limit` sesiones en cada fase.
# -----------------------------------------------------------------------------
.nl_case_random <- function(sessions, phases, direction = "none", limit = 3, shuffles = 4999, seed = 1234) {
    runs <- table(factor(phases$person, unique(phases$person)))
    if (any(runs != 2))
        return("phases")
    if (any(phases$n < limit))
        return("limit")
    known <- sessions[!is.na(sessions$value), ]
    cases <- lapply(split(known, factor(known$person, unique(known$person))), function(x)
        scan::scdf(x$value, phase_design = c(A = sum(x$run == 1), B = sum(x$run == 2))))
    arrangements <- prod(vapply(split(known$run, known$person), length, 0L) - 2 * limit + 1)
    exact <- arrangements <= shuffles
    statistic <- c(up = "Mean B-A", down = "Mean A-B", none = "Mean |A-B|")[[direction]]
    all <- do.call(c, unname(cases))
    made <- .nl_with_seed(seed, scan::rand_test(all, statistic = statistic, limit = limit, complete = exact, number = shuffles))
    dist <- round(made$distribution, 10)
    p <- if (exact) made$p.value else (sum(dist >= round(made$observed.statistic, 10)) + 1) / (length(dist) + 1)
    times <- table(dist)
    list(p = p, observed = made$observed.statistic, draws = length(dist), arrangements = arrangements, exact = exact, smallest = 1 / min(arrangements, shuffles + 1),
         values = as.numeric(names(times)), times = as.integer(times), limit = limit)
}

# -----------------------------------------------------------------------------
# .nl_case_words()
#
# The words that change most from the baselines to the phases compared with them: a description of what is behind the change.
# Input: toks - the words of each session, in the order of `sessions`; words - how many each one has; least - sessions in which a word must appear.
# Output: term, before, after (uses in each 1000 words), change, sessions_before, sessions_after, same (in how many of the people that say it the
#   word moves to the same side), people; the ones with the largest G², in the order of the change.
# ES: Las palabras que más cambian de las líneas base a las fases que se comparan con ellas: describe lo que hay detrás del cambio.
# -----------------------------------------------------------------------------
.nl_case_words <- function(toks, words, sessions, phases, top = 10, least = 3) {
    pairs <- which(!is.na(phases$with))
    at <- match(paste(sessions$person, sessions$run), paste(phases$person, phases$run))
    side <- ifelse(at %in% pairs, 2L, ifelse(at %in% phases$with[pairs], 1L, NA))
    counts <- quanteda::dfm(toks, tolower = FALSE)
    use <- !is.na(side)
    if (!all(1:2 %in% side) || ncol(counts) == 0)
        return(NULL)
    here <- function(k) use & side %in% k
    sums <- function(which) unname(quanteda::colSums(counts[which, ]))
    in_sessions <- function(which) unname(quanteda::colSums(counts[which, ] > 0))
    n <- c(sum(words[here(1)]), sum(words[here(2)]))
    out <- data.frame(term = quanteda::featnames(counts), before = 1000 * sums(here(1)) / n[1], after = 1000 * sums(here(2)) / n[2],
                      sessions_before = in_sessions(here(1)), sessions_after = in_sessions(here(2)), stringsAsFactors = FALSE)
    out$change <- out$after - out$before
    who <- unique(sessions$person[use])
    side_of <- vapply(who, function(p) {
        mine <- function(k) here(k) & sessions$person == p
        rate <- function(k) sums(mine(k)) / max(1, sum(words[mine(k)]))
        said <- sums(mine(1)) + sums(mine(2)) > 0
        ifelse(said, sign(rate(2) - rate(1)), NA)
    }, numeric(nrow(out)))
    side_of <- matrix(side_of, nrow(out))
    out$same <- rowSums(side_of == sign(out$change), na.rm = TRUE)
    out$people <- rowSums(!is.na(side_of))
    strength <- abs(.nl_keyness(sums(here(1)), sums(here(2)), n[1], n[2])$g2)
    keep <- which(out$sessions_before + out$sessions_after >= least & out$change != 0)
    keep <- keep[order(-strength[keep], out$term[keep])]
    out <- out[utils::head(keep, top), ]
    out <- out[order(-out$change, out$term), ]
    rownames(out) <- NULL
    out
}

# -----------------------------------------------------------------------------
# .nl_case_design()
#
# What the design allows. Output: list(kind, starts). kind: "reversal" - some person goes twice from the baseline to the phase; "staggered" - three people or
# more begin the phase at three different moments or more; "several" - several people, but not so; "one" - one person who changes once.
# The first two show the change at least three times, which is what lets it be attributed to the phase (What Works Clearinghouse, 2022).
# ES: Qué permite el diseño. Con «reversal» (alguien pasa dos veces de la línea base a la fase) o «staggered» (tres personas o más empiezan en tres momentos
# distintos o más) el cambio se ve al menos tres veces, que es lo que permite atribuirlo a la fase.
# -----------------------------------------------------------------------------
.nl_case_design <- function(phases) {
    compared <- phases[!is.na(phases$with), ]
    people <- length(unique(compared$person))
    first <- compared[!duplicated(compared$person), ]
    twice <- vapply(split(phases, phases$person), function(x) any(table(x$phase[!is.na(x$with)]) >= 2), TRUE)
    kind <- if (any(twice)) "reversal" else if (people >= 3 && length(unique(first$from)) >= 3) "staggered" else if (people > 1) "several" else "one"
    list(kind = kind, starts = sort(unique(first$from)), people = people, twice = sum(twice))
}

# How a value of this measure is written: with its decimals.
# ES: Cómo se escribe un valor de esta medida: con sus decimales.
.nl_case_number <- function(case) function(x, sign = FALSE) formatC(x, digits = case$digits, format = "f", flag = if (sign) "+" else "")

# The options of the corpus: here a document is always a session.
# ES: Las opciones del corpus: aquí un documento es siempre una sesión.
.nl_case_corpus <- function(o) c(
    stats::setNames(lapply(c("source", "text", "language", "removeStop", "removeNumbers", "extraStop", "keepWords", "dropInterviewer", "dropNotes"),
                           function(name) o[[name]]),
                    c("source", "text", "language", "removeStop", "removeNumbers", "extraStop", "keepWords", "dropInterviewer", "dropNotes")),
    list(unit = "interview"))

# What the plots of the evolution and of the phases show: numbers and the names of people, sessions and phases.
# ES: Lo que muestran los gráficos de la evolución y de las fases: números y los nombres de personas, sesiones y fases.
.nl_case_state <- function(sessions, phases, labels, trend = FALSE) {
    people <- unique(sessions$person)
    at <- function(x) match(x$person, people)
    known <- sessions[!is.na(sessions$value), ]
    # The line of the trend, from the first session of the phase to the last one.
    # ES: La recta de la tendencia, de la primera sesión de la fase a la última.
    line <- function(i, where) {
        x <- .nl_phase_values(sessions, phases, i)
        phases$mean[i] + phases$trend[i] * (phases[[where]][i] - mean(x$time))
    }
    rows <- seq_len(nrow(phases))
    list(points = data.frame(who = at(known), time = known$time, value = known$value, run = known$run, base = phases$base[match(paste(known$person, known$run), paste(phases$person, phases$run))]),
         phases = data.frame(who = at(phases), run = phases$run, name = phases$name, base = phases$base, from = phases$from, to = phases$to, mean = phases$mean, n = phases$n,
                             start = vapply(rows, line, 0, "from"), end = vapply(rows, line, 0, "to")),
         people = people, labels = labels, trend = trend)
}

# -----------------------------------------------------------------------------
# .nl_case_code()
# The R code that gives the same effects. It names the columns and never holds a text.
# ES: El código R que da los mismos efectos. Nombra las columnas y nunca contiene un texto.
# -----------------------------------------------------------------------------
.nl_case_code <- function(o, case) {
    q <- .nl_quote
    column <- function(x) sprintf("data[[%s]]", q(x))
    boxed <- case$box
    paste(c(
        if (boxed) c(
            "# sessions.txt: the content of the box, saved as UTF-8",
            sprintf("box <- NarrativeLab:::.nl_transcripts(\n  readLines(\"sessions.txt\", encoding = \"UTF-8\"),\n  interviewer = %s,\n  participant = %s,\n  drop_notes = %s, by_phase = TRUE)$interviews",
                    q(o$interviewerLabels), q(o$participantLabels), isTRUE(o$dropNotes)),
            "person <- box$code", "read <- NarrativeLab:::.nl_sessions(person, box$moment, box$phase)")
        else c(
            "# data: the data set, with the columns of this analysis",
            sprintf("person <- %s", if (is.null(o$docId)) "rep(\"case\", nrow(data))" else sprintf("as.character(%s)", column(o$docId))),
            sprintf("read <- NarrativeLab:::.nl_sessions(\n  person, %s, %s)", if (is.null(o$moment)) "NULL" else column(o$moment), column(o$phase))),
        "sessions <- read$sessions",
        if (o$measure == "score") sprintf("sessions$value <- as.numeric(tapply(\n  %s, factor(read$row, seq_len(nrow(sessions))),\n  function(x) mean(x, na.rm = TRUE)))\nsessions$value[is.nan(sessions$value)] <- NA", column(o$score))
        else c(
            "use <- !is.na(read$row)",
            if (boxed) sprintf("box$moment <- read$row\ndocs <- NarrativeLab:::.nl_interview_documents(\n  box[use, ], \"interview\", drop_interviewer = %s)", isTRUE(o$dropInterviewer))
            else sprintf("docs <- NarrativeLab:::.nl_documents(\n  %s[use], person[use], read$row[use], \"interview\")", column(o$text)),
            sprintf("words <- NarrativeLab:::.nl_tokens(docs$text, remove_numbers = %s)", isTRUE(o$removeNumbers)),
            "sessions$value <- NA_real_",
            switch(o$measure,
                words = "value <- quanteda::ntoken(words)",
                mattr = sprintf("value <- sapply(unclass(words), NarrativeLab:::.nl_mattr, window = %d)", o$window),
                c(sprintf("padded <- NarrativeLab:::.nl_tokens(\n  docs$text, remove_numbers = %s, padding = TRUE)", isTRUE(o$removeNumbers)),
                  sprintf("entries <- data.frame(\n  class = 1L, entry = NarrativeLab:::.nl_entries(%s))", .nl_code_text(o$categoryWords)),
                  sprintf("hits <- NarrativeLab:::.nl_find_entries(\n  padded, entries, NarrativeLab:::.nl_negators$%s,\n  NarrativeLab:::.nl_not_negated$%s, window = %d)", o$language, o$language, if (isTRUE(o$skipDenied)) 3L else 0L),
                  "value <- NarrativeLab:::.nl_dictionary_scores(\n  hits, quanteda::ntoken(words), 0)$percent[, 1]")),
            "sessions$value[as.integer(docs$moment)] <- unname(value)"),
        "phases <- NarrativeLab:::.nl_case_phases(sessions)",
        if (isTRUE(o$showRegression)) sprintf("NarrativeLab:::.nl_case_regression(\n  sessions, phases, ar = %d, width = %s)", as.integer(isTRUE(o$autocorrelation)), format(o$ciWidth)),
        if (!is.null(case$random)) sprintf("NarrativeLab:::.nl_case_random(\n  sessions, phases, %s, limit = %d, shuffles = %d, seed = %d)$p", q(o$direction), o$minPhase, o$shuffles, o$seed),
        sprintf("NarrativeLab:::.nl_case_effects(\n  sessions, phases, %s, width = %s)", q(o$direction), format(o$ciWidth))), collapse = "\n")
}
