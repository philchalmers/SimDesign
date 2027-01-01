context('Analyse-names')

# replications were stacked by position: names returned in a different order were mixed up, and
# shorter vectors were recycled, without a warning

Design <- createDesign(N=c(10, 20))
Generate <- function(condition, fixed_objects) rnorm(condition$N)
Summarise <- function(condition, results, fixed_objects) colMeans(results)

run <- function(analyse, summarise=Summarise, ...)
    runSimulation(Design, replications=20, Generate, analyse, summarise, seed=1:2, save=FALSE,
                  verbose=FALSE, progress=FALSE, ...)

same_order <- function(condition, dat, fixed_objects)
    c(lo=min(dat), mid=median(dat), hi=max(dat))
any_order <- function(condition, dat, fixed_objects){
    ret <- c(lo=min(dat), mid=median(dat), hi=max(dat))
    if(dat[1] > 0) ret[c('hi', 'lo', 'mid')] else ret
}

test_that('elements returned in a different order are matched by name', {
    expected <- run(same_order)
    expect_silent(sim <- run(any_order))
    # the first replication determines the order of the columns
    nms <- c('lo', 'mid', 'hi')
    expect_setequal(colnames(SimResults(sim)), c('N', nms))
    for(nm in nms){
        expect_equal(sim[[nm]], expected[[nm]], tolerance=0)
        expect_equal(SimResults(sim)[[nm]], SimResults(expected)[[nm]], tolerance=0)
    }

    # without summarise(), and on a cluster
    raw <- runSimulation(Design, replications=20, Generate, any_order, seed=1:2,
                         verbose=FALSE, progress=FALSE)
    expect_equal(raw$hi, SimResults(expected)$hi, tolerance=0)
    cl <- parallel::makeCluster(2)
    on.exit(parallel::stopCluster(cl))
    expect_equal(run(any_order, cl=cl)$hi, expected$hi, tolerance=0)
})

test_that('elements that are missing in some replications become NA', {
    some <- function(condition, dat, fixed_objects)
        if(dat[1] > 0) c(lo=min(dat)) else c(hi=max(dat), lo=min(dat))
    expected <- run(same_order)
    w <- capture_warnings(sim <- run(some))
    expect_length(w, 2)
    n <- tapply(is.na(SimResults(sim)$hi), SimResults(sim)$N, sum)
    for(row in 1:2)
        expect_match(w[row], sprintf('20 replications within design row %i .*: hi \\(missing in %i\\)\\.',
                                     row, n[row]))
    expect_equal(sim$lo, expected$lo, tolerance=0)
    expect_true(all(is.na(sim$hi)))
    res <- SimResults(sim)$hi
    expect_true(anyNA(res))
    expect_equal(res[!is.na(res)], SimResults(expected)$hi[!is.na(res)], tolerance=0)

    # vectors without names
    unnamed <- function(condition, dat, fixed_objects)
        if(dat[1] > 0) min(dat) else c(min(dat), max(dat))
    w <- capture_warnings(sim <- run(unnamed))
    expect_match(w[1], 'element 2 \\(missing in [0-9]+\\)')
    expect_equal(unname(unlist(sim[1, 2])), expected$lo[1], tolerance=0)
})

test_that('conditions can return different elements without a warning', {
    analyse <- function(condition, dat, fixed_objects)
        if(condition$N == 10) c(lo=min(dat), hi=max(dat)) else c(hi=max(dat), mid=median(dat))
    expected <- run(same_order)
    expect_silent(sim <- run(analyse))
    expect_equal(sim$hi, expected$hi, tolerance=0)
    expect_equal(sim$lo, c(expected$lo[1], NA), tolerance=0)
    expect_equal(sim$mid, c(NA, expected$mid[2]), tolerance=0)
    res <- SimResults(sim)
    expect_equal(res$hi, SimResults(expected)$hi, tolerance=0)
    expect_equal(is.na(res$lo), res$N == 20)
    expect_equal(is.na(res$mid), res$N == 10)
})

test_that('names that depend on the data are matched by position', {
    best <- function(condition, dat, fixed_objects)
        c(mean=mean(dat), best=which.max(c(A=dat[1], B=dat[2])))
    w <- capture_warnings(sim <- run(best))
    expect_length(w, 2)
    expect_match(w[1], 'matched by their position')
    expect_equal(ncol(SimResults(sim)), 3)
    expect_false(anyNA(SimResults(sim)))
})

test_that('errors and warnings of reordered replications are kept', {
    analyse <- function(condition, dat, fixed_objects){
        if(dat[2] > 1) stop('too large')
        if(dat[1] > 0) warning('positive')
        any_order(condition, dat, fixed_objects)
    }
    reference <- function(condition, dat, fixed_objects){
        if(dat[2] > 1) stop('too large')
        if(dat[1] > 0) warning('positive')
        same_order(condition, dat, fixed_objects)
    }
    a <- run(analyse, packages='SimDesign')
    b <- run(reference)
    expect_true(all(a$WARNINGS > 0))
    expect_equal(a$WARNINGS, b$WARNINGS)
    expect_equal(a$ERRORS, b$ERRORS)
    expect_equal(SimErrors(a, seeds=TRUE), SimErrors(b, seeds=TRUE))
})

test_that('data frames and lists are unaffected', {
    df <- function(condition, dat, fixed_objects)
        as.data.frame(as.list(any_order(condition, dat, fixed_objects)))
    expected <- run(same_order)
    expect_equal(run(df)$hi, expected$hi, tolerance=0)
    lst <- function(condition, dat, fixed_objects)
        if(dat[1] > 0) list(a=1, b='x') else list(b='x', a=1)
    sim <- run(lst, summarise=function(condition, results, fixed_objects) c(n=length(results)))
    expect_equal(sim$n, c(20, 20))
})
