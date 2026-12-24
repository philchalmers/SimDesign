context('rejectionSampling last draw')

test_that('rejectionSampling fills every requested draw', {
    # before the fix the last value was always the initial 0, and accepting
    # every proposal at once gave "invalid arguments"
    set.seed(1)
    last <- replicate(20, rejectionSampling(10, df = function(x) dbeta(x, 2, 2),
                                            dg = dunif, rg = runif, M = 1.5)[10])
    expect_true(all(last > 0))
    x <- rejectionSampling(10, df = dunif, dg = dunif, rg = runif, M = 1)
    expect_length(x, 10)
    expect_true(all(x > 0))
})
