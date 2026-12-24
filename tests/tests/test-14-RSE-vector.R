context('RSE vector')

test_that('RSE accepts a vector of mean standard errors', {
    # before the fix the vector was averaged into one value, which was then
    # compared with every parameter
    ests <- cbind(a = c(0, 2, 4), b = c(0, 20, 40))
    SE <- cbind(a = c(1, 2, 3), b = c(10, 20, 30))
    expect_equal(RSE(SE, ests), c(a = 1, b = 1))
    expect_equal(RSE(colMeans(SE), ests), RSE(SE, ests))
    expect_equal(RSE(c(1, 2, 3), c(0, 2, 4)), 1)
    expect_error(RSE(1:3, ests))
})
