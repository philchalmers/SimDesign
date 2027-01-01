context('speed-improvements')

# The faster code should give the same results as the code that it replaced

test_that('addMissing() makes the same draws as sample() for each element', {
    old <- function(probs)
        sapply(probs, function(p) sample(c(FALSE, TRUE), 1L, prob = c(1-p, p)))
    set.seed(1)
    probs <- c(runif(1000), rep(c(0, .1, .5, .9, 1), each=200))
    set.seed(2)
    expected <- old(probs)
    after <- runif(1)
    set.seed(2)
    y <- addMissing(seq_along(probs), fun=function(y) probs)
    expect_identical(is.na(y), expected)
    expect_identical(runif(1), after)
})

test_that('rmvnorm() gives the same draws when its set-up is reused', {
    sigma <- matrix(c(2, .5, .5, 1), 2)
    draw <- function(sigma){ set.seed(1); rmvnorm(5, mean=c(1, 2), sigma=sigma) }
    ev <- eigen(sigma, symmetric=TRUE)
    root <- t(ev$vectors %*% (t(ev$vectors) * sqrt(ev$values)))
    set.seed(1)
    expected <- sweep(matrix(rnorm(10), 5) %*% root, 2, c(1, 2), '+')
    first <- draw(sigma)
    expect_equal(first, expected)
    expect_identical(draw(sigma), first)
    expect_false(identical(draw(diag(2)), first))
    expect_identical(draw(sigma), first)
})

test_that('rmvnorm() still checks sigma', {
    sigma <- matrix(c(2, .5, .5, 1), 2)
    sigma[1,2] <- .5 + 1e-12  # within tolerance
    expect_equal(dim(rmvnorm(5, sigma=sigma)), c(5L, 2L))
    sigma[1,2] <- .6
    expect_error(rmvnorm(5, sigma=sigma), 'symmetric')
    expect_error(rmvnorm(5, mean=c(0,0), sigma=matrix(1, 2, 3)), 'symmetric')
    # not only the first time
    for(i in 1:2)
        expect_warning(rmvnorm(5, sigma=matrix(c(1, 2, 2, 1), 2)), 'semi-definite')
})

test_that('needed_packages() gives the attached packages that are not in base R', {
    attached <- .packages()
    is_base <- vapply(attached, function(x)
        identical(utils::packageDescription(x, fields='Priority'), 'base'), logical(1L))
    expected <- unique(c('mirai', 'SimDesign', attached[!is_base]))
    # also when the stored values are used
    for(i in 1:2)
        expect_identical(SimDesign:::needed_packages('mirai'), expected)
    expect_false(any(c('stats', 'base') %in% expected))
})

test_that('max_time does not change results or errors', {
    Design <- createDesign(N=c(5, 10))
    generate <- function(condition, fixed_objects) rnorm(condition$N)
    analyse <- function(condition, dat, fixed_objects){
        if(runif(1) < .1) stop('unlucky')
        c(mean=mean(dat))
    }
    summarise <- function(condition, results, fixed_objects) c(M=mean(results$mean))
    run <- function(...) runSimulation(Design, replications=50, generate=generate, seed=1:2,
                                       summarise=summarise, verbose=FALSE, save=FALSE, ...)
    without <- run(analyse=analyse)
    with <- run(analyse=analyse, control=list(max_time='01:00:00'))
    expect_identical(with$M, without$M)
    expect_identical(with$ERRORS, without$ERRORS)
    expect_error(run(analyse=function(condition, dat, fixed_objects) 'text',
                     control=list(max_time='01:00:00')), 'must return a numeric')
})

test_that('a time limit interrupts and is lifted afterwards', {
    # (Sys.sleep() cannot be interrupted on every platform)
    compute <- function(seconds){
        start <- proc.time()[[3L]]
        while(proc.time()[[3L]] - start < seconds) sqrt(2)
        seconds
    }
    expect_warning(ret <- SimDesign:::with_time_limit(compute(5), .2), 'time limit')
    expect_null(ret)
    expect_identical(SimDesign:::with_time_limit(compute(.1), 10), .1)
    expect_identical(compute(.4), .4)
    expect_error(SimDesign:::with_time_limit(stop('my error'), 10), 'my error')
})
