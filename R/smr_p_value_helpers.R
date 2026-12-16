# Internal helpers for the SMR reference distribution.

# Save the caller's RNG state so that a function which calls set.seed() can
# put it back on exit and leave the user's random number stream untouched.
.save_global_seed <- function() {
    if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
        get(".Random.seed", envir = globalenv(), inherits = FALSE)
    } else {
        NULL
    }
}

.restore_global_seed <- function(previous_seed) {
    if (is.null(previous_seed)) {
        if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
            rm(".Random.seed", envir = globalenv())
        }
    } else {
        assign(".Random.seed", previous_seed, envir = globalenv())
    }
    invisible(NULL)
}

.fit_smr_reference_distribution <- function(p, q, n, n_sim, seed) {
    # wishartlr_sample() saves and restores the caller's RNG state itself
    # whenever a seed is supplied.
    moments <- wishartlr_sample(
        p = p,
        q = q,
        n_sim = n_sim,
        seed = seed
    )

    k <- (moments$mu2 + moments$mu1^2) * (n - 2) /
        ((n - 4) * moments$mu1^2)
    u <- (moments$mu3 + 3 * moments$mu2 * moments$mu1 + moments$mu1^3) *
        (n - 2)^2 /
        (moments$mu1^3 * (n - 4) * (n - 6))

    f_pi <- 2 * (k + 3 * u - 4 * k^2) / (k + u - 2 * k^2)
    f_gamma <- 2 * (f_pi - 2) / ((f_pi - 2) * (k - 1) - 2 * k)
    f_omega <- moments$mu1 * n * (f_pi - 2) / ((n - 2) * f_pi)

    parameters <- c(
        f_gamma = f_gamma,
        f_pi = f_pi,
        f_omega = f_omega
    )
    if (any(!is.finite(parameters)) || any(parameters <= 0)) {
        stop(
            paste(
                "The simulated SMR reference distribution produced invalid",
                "scaled-F parameters. Try increasing `n_sim` or using a",
                "different `seed`."
            ),
            call. = FALSE
        )
    }

    as.list(parameters)
}

.smr_reference_quantile <- function(alpha, distribution) {
    stats::qf(
        1 - alpha,
        df1 = distribution$f_gamma,
        df2 = distribution$f_pi
    ) * distribution$f_omega
}

.smr_reference_p_value <- function(statistic, distribution) {
    stats::pf(
        statistic / distribution$f_omega,
        df1 = distribution$f_gamma,
        df2 = distribution$f_pi,
        lower.tail = FALSE
    )
}
