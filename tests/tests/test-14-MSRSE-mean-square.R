context('MSRSE mean square')

test_that('MSRSE averages the squared standard errors', {
    # before the fix the standard errors were averaged first and then squared,
    # which understates the ratio whenever they vary across replications
    SE <- cbind(a = c(1, 3), b = c(2, 2))
    ests <- cbind(a = c(0, 2), b = c(0, 4))
    # E(SE^2) = 5 and 4; var(ests) = 2 and 8
    expect_equal(MSRSE(SE, ests), c(a = 2.5, b = .5))
    expect_equal(MSRSE(as.data.frame(SE), as.data.frame(ests)), c(a = 2.5, b = .5))
    expect_equal(MSRSE(SE, c(1, 2), percent = TRUE, unname = TRUE), c(500, 100))

    # scalars and vectors of average standard errors are unchanged
    expect_equal(MSRSE(2, 1), 4)
    expect_equal(MSRSE(c(1, 2), c(2, 2)), c(.25, 1))
})
