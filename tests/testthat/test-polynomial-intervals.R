poly_note <- paste(
    "For this table, emmeans reports a polynomial method that treats the levels as equally spaced.",
    "When interpreting a trend and its confidence interval, check that equal spacing makes sense for your levels."
)
opoly_note <- paste(
    "For this table, emmeans reports a normalized polynomial method.",
    "When interpreting a trend and its confidence interval, refer to the scores used for the levels."
)

test_that("polynomial method metadata changes only the printed note", {
    fixture <- make_mixed_fixture()
    emm <- fixture$emmeans$within
    poly <- emmeans::contrast(emm, "poly", max.degree = 1)
    custom <- emmeans::contrast(emm, list(linear = c(-1, 0, 1)))
    expect_silent(result <- psyci(fixture$model, poly, "bf", legacy_summary = TRUE))
    other <- psyci(fixture$model, custom, "bf")
    columns <- c("estimate", "SE", "F_crit", "p_adj", "lower", "upper")
    for (column in columns) {
        expect_equal(result[[1]][[column]], other[[1]][[column]])
    }
    expect_true(is.finite(result[[1]]$lower))
    for (verbose in c(FALSE, TRUE)) {
        output <- capture.output(print(result, verbose = verbose))
        expect_equal(sum(output == poly_note), 1L)
        expect_lt(match(poly_note, output), grep("^Scaled contrast", output))
        for (table in list(result[[1]], attr(result, "scaled_tables")[[1]])) {
            expect_true(poly_note %in% capture.output(print(table, verbose = verbose)))
        }
        expect_false(poly_note %in% capture.output(print(other, verbose = verbose)))
    }

    direct <- get_cis(update(poly, infer = c(TRUE, TRUE)), 2)
    expect_equal(direct$upper, direct$estimate + 2 * direct$SE)
    expect_equal(direct$lower, direct$estimate - 2 * direct$SE)
    expect_true(poly_note %in% capture.output(print(direct)))
    expect_false(any(c("lower.CL", "upper.CL", "is_polynomial") %in% names(direct)))
    expect_error(get_cis(summary(poly), 2), "original emmGrid")
})

test_that("all three pairwise comparisons of nominal conditions receive intervals", {
    data("priming", package = "PsyR", envir = environment())
    model <- afex::aov_ez("Subject", "ReactionTime", priming, within = "Prime")
    emm <- emmeans::emmeans(model, "Prime", model = "multivariate")
    result <- psyci(model, pairs(emm), "bf")
    expect_equal(nrow(result[[1]]), 3L)
    expect_true(all(is.finite(result[[1]]$lower) & is.finite(result[[1]]$upper)))
    expect_false(any(grepl("^For this table, emmeans", capture.output(print(result)))))
})

test_that("conditional, interaction and combined tables use their retained descriptions", {
    fixture <- make_mixed_fixture()
    conditional <- emmeans::emmeans(fixture$model, ~ spacing | group)
    opoly <- emmeans::contrast(conditional, "opoly", scores = c(0, 1, 3))
    result <- psyci(fixture$model, opoly, "bf")
    expect_equal(sum(capture.output(print(result)) == opoly_note), 1L)
    expect_equal(nrow(result[[1]]), 8L)
    expect_true(all(is.finite(result[[1]]$upper)))

    grid <- fixture$emmeans$interaction
    poly <- emmeans::contrast(fixture$emmeans$within, "poly")
    custom <- emmeans::contrast(fixture$emmeans$within, list(Quad = c(1, -2, 1)))
    tables <- list(
        emmeans::contrast(grid, interaction = c("poly", "pairwise")),
        emmeans::contrast(grid, interaction = c("pairwise", "poly")),
        rbind(poly, custom), rbind(custom, poly)
    )
    for (table in tables) {
        direct <- get_cis(table, 2)
        expect_true(all(is.finite(direct$lower)))
        expect_identical(poly_note %in% capture.output(print(direct)),
                         identical(table@misc$methDesc, "polynomial contrasts"))
    }
})

test_that("mixed within-subject contrasts retain the full Bonferroni family", {
    fixture <- make_mixed_fixture()
    mixed <- emmeans::contrast(fixture$emmeans$within, list(
        linear = c(-1, 0, 1), quadratic = c(1, -2, 1), pair = c(0, 1, -1)
    ))
    bird <- psyci(fixture$model, mixed, "bf")
    ak <- psyci(fixture$model, mixed, "bf", standardized_ci = "algina_keselman")
    raw <- ak[[1]]
    expect_identical(raw, bird[[1]])
    expect_true(all(is.finite(raw$lower) & is.finite(raw$upper)))
    expect_equal(raw$p_adj, pmin(1, 3 * raw$p_value))
    expect_equal(sqrt(raw$F_crit), stats::qt(1 - .05 / 6, raw$df2))
    scaled <- attr(bird, "scaled_tables")[[1]]
    expect_equal(scaled$lower, raw$lower / attr(scaled, "psyr_scale_divisor"))
    expect_equal(scaled$upper, raw$upper / attr(scaled, "psyr_scale_divisor"))

    scaled <- attr(ak, "scaled_tables")[[1]]
    pairs <- c(1L, 3L)
    expected <- algina_keselman_ci(raw$estimate[pairs], raw$SE[pairs], raw$df2[pairs],
                                   scaled$scale[pairs], adjust = 3)
    expect_equal(scaled$lower[pairs], expected$lower)
    expect_equal(scaled$upper[pairs], expected$upper)
    expect_true(all(is.na(scaled[2, c("estimate", "SE", "lower", "upper", "ncp_lower", "ncp_upper")])))
    note <- paste("Algina\u2013Keselman standardization requires a comparison of two repeated-measure cells.",
                  "Standardized estimates, SEs, and confidence limits are unavailable for the following contrasts: quadratic.")
    for (verbose in c(FALSE, TRUE)) {
        standalone <- capture.output(print(scaled, verbose = verbose))
        full <- capture.output(print(ak, verbose = verbose))
        # An ASCII R session may escape the en dash on its output connection.
        standalone <- gsub("<U+2013>", "\u2013", standalone, fixed = TRUE)
        full <- gsub("<U+2013>", "\u2013", full, fixed = TRUE)
        expect_true(note %in% standalone)
        full_note <- paste(note, "Raw estimates and confidence limits are reported above.")
        expect_equal(sum(full == full_note), 1L)
        expect_gt(match(full_note, full), grep("^Scaled contrast", full))
    }
})

test_that("pairwise eligibility notes identify conditioning levels and interaction components", {
    design <- expand.grid(id = 1:16, dose = factor(1:3), phase = factor(c("pre", "post")))
    set.seed(33)
    design$y <- stats::rnorm(nrow(design))
    model <- afex::aov_ez("id", "y", design, within = c("dose", "phase"))
    means <- emmeans::emmeans(model, ~ dose * phase, model = "multivariate")
    conditional <- emmeans::contrast(means, "poly", by = "phase")
    interaction <- emmeans::contrast(means, interaction = c("poly", "pairwise"))
    for (table in list(conditional, interaction)) {
        result <- psyci(model, table, "bf", standardized_ci = "algina_keselman")
        scaled <- attr(result, "scaled_tables")[[1]]
        missing <- is.na(scaled$lower)
        labels <- if ("phase" %in% names(scaled)) {
            paste0(scaled$contrast, " [phase=", scaled$phase, "]")
        } else {
            paste(scaled$dose_poly, "x", scaled$phase_pairwise)
        }
        expect_equal(sum(missing), 2L)
        note <- grep("standardization requires", capture.output(print(scaled)), value = TRUE)
        expect_true(endsWith(note, paste0(paste(labels[missing], collapse = ", "), ".")))
    }
})
