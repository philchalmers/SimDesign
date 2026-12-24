context('generator-moments')

# Large samples are compared with the population values each generator targets.
# The seeds are fixed, so these tests are deterministic.

skewness <- function(x) mean((x - mean(x))^3) / mean((x - mean(x))^2)^1.5
kurtosis <- function(x) mean((x - mean(x))^4) / mean((x - mean(x))^2)^2 - 3
near <- function(x, target, tol) expect_lt(max(abs(unname(x) - target)), tol)

n <- 2e5
mu <- c(5, 10)
sigma <- matrix(c(3, 2, 2, 6), 2)

test_that('rmvnorm, rmvt, and rinvWishart match their theoretical moments', {
    set.seed(1)
    x <- rmvnorm(n, mean = mu, sigma = sigma)
    near(colMeans(x), mu, .03)
    near(cov(x), sigma, .08)
    near(apply(x, 2, kurtosis), 0, .05)

    # sigma is the scale matrix, so cov = sigma * df / (df - 2)
    df <- 15
    x <- rmvt(n, sigma = sigma, df = df, delta = mu)
    near(colMeans(x), mu, .03)
    near(cov(x), sigma * df / (df - 2), .1)
    near(apply(x, 2, kurtosis), 6 / (df - 4), .12)

    x <- rmvt(n, sigma = sigma, df = Inf, delta = mu)
    near(cov(x), sigma, .08)

    # noncentral t mean
    x <- rmvt(n, sigma = diag(2), df = df, delta = c(1, 2), Kshirsagar = TRUE)
    near(colMeans(x), c(1, 2) * sqrt(df / 2) * gamma((df - 1) / 2) / gamma(df / 2), .02)

    # E(X) = sigma / (df - p - 1)
    x <- rinvWishart(2e4, df = df, sigma = sigma)
    near(Reduce(`+`, x) / length(x), sigma / (df - 3), .01)
    expect_true(isSymmetric(x[[1L]]))
    expect_equal(dim(rinvWishart(df = df, sigma = sigma)), c(2L, 2L))
})

test_that('rValeMaurelli matches the target moments', {
    set.seed(2)
    x <- rValeMaurelli(n, mean = mu, sigma = sigma, skew = c(1, -1.5), kurt = c(2, 4))
    near(colMeans(x), mu, .03)
    near(cov(x), sigma, .12)
    near(apply(x, 2, skewness), c(1, -1.5), .06)
    near(apply(x, 2, kurtosis), c(2, 4), .4)

    x <- rValeMaurelli(n, mean = 10, sigma = 5, skew = 1, kurt = 3)
    near(c(mean(x), var(x), skewness(x)), c(10, 5, 1), .1)
})

test_that('rHeadrick matches the target moments', {
    set.seed(3)
    x <- rHeadrick(n, mean = mu, sigma = sigma, skew = c(1, -1), kurt = c(2, 2))
    near(colMeans(x), mu, .03)
    near(cov(x), sigma, .12)
    near(apply(x, 2, skewness), c(1, -1), .06)
    near(apply(x, 2, kurtosis), c(2, 2), .3)
})

test_that('rmgh matches the g-and-h moments', {
    set.seed(4)
    g <- .5
    x <- rmgh(n, g = g, h = 0)[, 1]
    near(mean(x), (exp(g^2 / 2) - 1) / g, .02)
    near(var(x), exp(g^2) * (exp(g^2) - 1) / g^2, .04)

    x <- rmgh(n, g = c(0, 0), h = c(0, 0), mean = mu, sigma = sigma)
    near(colMeans(x), mu, .03)
    near(cov(x), sigma, .08)
})

test_that('rint, rtruncate, rejectionSampling, and addMissing', {
    set.seed(5)
    x <- rint(n, min = -3, max = 4)
    expect_setequal(x, -3:4)
    near(table(x) / n, 1/8, .005)
    expect_setequal(rint(8, min = -3, max = 4, replace = FALSE), -3:4)

    x <- rtruncate(n, rnorm, c(-1, 2))
    expect_true(all(x >= -1 & x <= 2))
    near(mean(x), (dnorm(-1) - dnorm(2)) / (pnorm(2) - pnorm(-1)), .01)
    x <- rtruncate(1000, rmvnorm, cbind(c(-1, 4), c(0, 3)), sigma = diag(2))
    expect_true(all(x[, 1] >= -1 & x[, 1] <= 4 & x[, 2] >= 0 & x[, 2] <= 3))

    x <- rejectionSampling(n, df = function(x) dbeta(x, 2, 4), dg = dunif,
                           rg = runif, M = 2.2)
    near(c(mean(x), var(x)), c(1/3, 8 / (36 * 7)), .005)

    y <- addMissing(rnorm(n), rate = .2)
    near(mean(is.na(y)), .2, .005)
    y <- rnorm(n)
    ymis <- addMissing(y, function(y) ifelse(y > 0, .5, 0))
    near(c(mean(is.na(ymis[y > 0])), mean(is.na(ymis[y <= 0]))), c(.5, 0), .01)
    expect_equal(ymis[!is.na(ymis)], y[!is.na(ymis)])
})
