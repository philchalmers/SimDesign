context('generate-list-order')

test_that('first valid generate function is used', {
    calls <- character()
    G1 <- function(condition, fixed_objects) { GenerateIf(condition$N == 10); calls <<- c(calls, 'G1'); 1 }
    G2 <- function(condition, fixed_objects) { calls <<- c(calls, 'G2'); 2 }
    Analyse <- function(condition, dat, fixed_objects) c(dat = dat)
    Summarise <- function(condition, results, fixed_objects) colMeans(results)
    run <- function(generate)
        runSimulation(createDesign(N = c(10, 20)), replications = 2, generate = generate,
                      analyse = Analyse, summarise = Summarise, verbose = FALSE)
    res <- run(list(G1 = G1, G2 = G2))
    expect_equal(as.numeric(res$dat), c(1, 2))
    expect_equal(calls, c('G1', 'G1', 'G2', 'G2'))   # G2 not evaluated in the first row
    expect_equal(as.numeric(run(list(G1, G2))$dat), c(1, 2))
    expect_equal(as.numeric(run(list(G2 = G2, G1 = G1))$dat), c(2, 2))
})
