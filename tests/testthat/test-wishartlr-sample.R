test_that("wishartlr_sample restores the caller's RNG state when seeded", {
    set.seed(2024)
    seed_before <- .Random.seed

    first <- wishartlr_sample(p = 2, q = 5, n_sim = 50, seed = 11)

    expect_identical(.Random.seed, seed_before)
    expect_identical(
        wishartlr_sample(p = 2, q = 5, n_sim = 50, seed = 11),
        first
    )
})

test_that("smr_crit leaves the caller's RNG state unchanged when seeded", {
    set.seed(99)
    seed_before <- .Random.seed

    smr_crit(alpha = 0.05, p = 2, q = 5, n = 30, n_sim = 200, seed = 1)

    expect_identical(.Random.seed, seed_before)
})
