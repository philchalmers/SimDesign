context('SimSolve maxiter')

# reprex tests: SimSolve() with maxiter <= burnin.iter, and partially supplied
# replications lists falling back to the documented defaults

test_that('SimSolve gives a clear error when maxiter <= burnin.iter', {
    Design <- createDesign(N = NA, d = .5)
    Generate <- function(condition, fixed_objects) rnorm(condition$N)
    Analyse <- function(condition, dat, fixed_objects) t.test(dat)$p.value < .05
    Summarise <- function(condition, results, fixed_objects) mean(results)
    expect_error(SimSolve(Design, interval = c(10, 100), b = .8, generate = Generate,
                          analyse = Analyse, summarise = Summarise, maxiter = 5,
                          verbose = FALSE, save = FALSE),
                 'maxiter \\(5\\) must be larger than replications\\$burnin.iter \\(15\\)')
})

test_that('partial replications lists use the documented defaults', {
    seen <- NULL
    testthat::local_mocked_bindings(
        runSimulation = function(..., replications) {
            seen <<- c(seen, replications)
            stop('stop after first call')
        }, .package = 'SimDesign')
    Design <- createDesign(N = NA, d = .5)
    Generate <- function(condition, fixed_objects) rnorm(condition$N)
    Analyse <- function(condition, dat, fixed_objects) t.test(dat)$p.value < .05
    Summarise <- function(condition, results, fixed_objects) mean(results)
    try(SimSolve(Design, interval = c(10, 100), b = .8, generate = Generate,
                 analyse = Analyse, summarise = Summarise,
                 replications = list(increase.by = 25L),
                 verbose = FALSE, save = FALSE), silent = TRUE)
    expect_equal(seen[1L], 50L)   # documented burnin.reps default (was 100)
})
