context('rmgh zero g')

test_that('rmgh applies h when g is 0', {
    # before the fix h was ignored whenever g was exactly 0
    set.seed(1)
    x <- rmgh(1000, g = 0, h = .2)
    set.seed(1)
    expect_equal(x, rmgh(1000, g = 1e-7, h = .2), tolerance = 1e-5)
    set.seed(1)
    z <- rnorm(1000)
    expect_equal(x[, 1], z * exp(.2 * z^2 / 2))
})
