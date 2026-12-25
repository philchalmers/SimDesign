context('truncation-and-utilities')

test_that('rtruncate', {
    set.seed(1)
    x <- rtruncate(500, rnorm, c(-1, 2))
    expect_length(x, 500L)
    expect_true(all(x >= -1 & x <= 2))
    # mean of the truncated normal
    expect_equal(mean(x), (dnorm(-1) - dnorm(2)) / (pnorm(2) - pnorm(-1)), tolerance = .5)
    x <- rtruncate(200, rchisq, c(2, 6), df = 4)
    expect_true(all(x >= 2 & x <= 6))

    # matrices, with the same or with different ranges for each column
    sigma <- matrix(c(2, 1, 1, 1), 2)
    x <- rtruncate(200, rmvnorm, c(-1, 4), sigma = sigma)
    expect_equal(dim(x), c(200L, 2L))
    expect_true(all(x >= -1 & x <= 4))
    x <- rtruncate(200, rmvnorm, cbind(c(-1, 4), c(0, 3)), sigma = sigma)
    expect_true(all(x[, 1] >= -1 & x[, 1] <= 4 & x[, 2] >= 0 & x[, 2] <= 3))

    expect_error(rtruncate(10, rnorm, c(-20, -19)), 'too often')
})

test_that('timeFormater', {
    expect_equal(timeFormater('30'), 30 * 60)
    expect_equal(timeFormater('30:15'), 30 * 60 + 15)
    expect_equal(timeFormater('4:30:15'), 4 * 3600 + 30 * 60 + 15)
    expect_equal(timeFormater('4-12'), 4 * 86400 + 12 * 3600)
    expect_equal(timeFormater('4-12:15'), 4 * 86400 + 12 * 3600 + 15 * 60)
    expect_equal(timeFormater('4-12:15:30'), 4 * 86400 + 12 * 3600 + 15 * 60 + 30)
    expect_equal(timeFormater('4-12', output = 'day'), 4.5)
    expect_equal(timeFormater('90', output = 'hour'), 1.5)
    expect_equal(timeFormater(42), 42 * 60)
    expect_equal(timeFormater(90, input = 'sec', output = 'min'), 1.5)
    expect_equal(timeFormater(2, input = 'day', output = 'hour'), 48)

    expect_equal(timeFormater(60, output = 'SBATCH'), '1:00:00')
    expect_equal(timeFormater(3, output = 'SBATCH', input = 'day'), '3-0:00:00')
    expect_equal(timeFormater(100000, output = 'SBATCH', input = 'sec'), '1-3:46:40')
    # and back again
    expect_equal(timeFormater('1-3:46:40'), 100000)
    expect_error(timeFormater('1:2:3:4'), 'not correctly specified')
})

test_that('colVars and colSDs', {
    x <- cbind(a = c(1, 2, 3), b = c(2, 4, 6))
    expect_equal(colVars(x), c(a = 1, b = 4))
    expect_equal(colSDs(x), c(a = 1, b = 2))
    expect_equal(colSDs(as.data.frame(x), unname = TRUE), c(1, 2))
    x[1, 1] <- NA
    expect_equal(colVars(x), c(a = NA, b = 4))
    expect_equal(colVars(x, na.rm = TRUE), c(a = .5, b = 4))
})

test_that('quiet and nc', {
    f <- function(){
        cat('output\n')
        message('a message')
        1
    }
    expect_silent(out <- quiet(f()))
    expect_identical(out, 1)
    expect_message(quiet(f(), cat = FALSE), NA)
    out <- quiet(f(), keep = TRUE)
    expect_match(attr(out, 'quiet.messages'), 'output', all = FALSE)
    expect_match(attr(out, 'quiet.messages'), 'a message', all = FALSE)

    A <- 1; B <- c(5, 6)
    expect_equal(nc(A, B), c(A = 1, B1 = 5, B2 = 6))
    expect_equal(nc(this = A), c(this = 1))
    expect_equal(nc(A, this = list(2)), list(A = 1, this = 2))
    expect_error(nc(A, A))
})

test_that('expandReplications and genSeeds', {
    expect_equal(expandReplications(1000, c(2, 4)), rep(c(500, 250), c(2, 4)))

    set.seed(1)
    seeds <- genSeeds(5)
    expect_length(unique(seeds), 5L)
    expect_false(any(genSeeds(5, old.seeds = seeds) %in% seeds))
    streams <- genSeeds(3, iseed = 1)
    expect_length(unique(streams), 3L)
    expect_equal(streams[[3]], genSeeds(3, iseed = 1, arrayID = 3)[[1]])
})
