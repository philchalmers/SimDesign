context('reSummarise() with different numbers of replications')

# the stored results were divided over the rows using the replications of the first row
Design <- createDesign(N=c(5, 10, 20))
Generate <- function(condition, fixed_objects) rnorm(condition$N, mean=condition$N)
Analyse <- function(condition, dat, fixed_objects) c(mean=mean(dat), var=var(dat))
Summarise <- function(condition, results, fixed_objects)
    c(reps=nrow(results), mean=mean(results$mean), var=mean(results$var))
run <- function(replications, ..., analyse=Analyse)
    runSimulation(Design, replications=replications, seed=1:3, generate=Generate,
                  analyse=analyse, summarise=Summarise, verbose=FALSE, ...)
columns <- c('N', 'reps', 'mean', 'var')
expect_same <- function(new, original, cols=columns)
    expect_equal(as.data.frame(new)[cols], as.data.frame(original)[cols])

test_that('every row is summarised from its own replications', {
    for(replications in list(10, c(10, 30, 20), c(30, 10, 1))){
        res <- run(replications)
        expect_same(reSummarise(Summarise, results=res), res)
    }
    # with a modified Design
    res <- run(c(10, 30, 20))
    Design2 <- cbind(SimExtract(res, 'design'), shift=1:3)
    new <- reSummarise(function(condition, results, fixed_objects)
        c(shifted=mean(results$mean) + condition$shift), results=res, Design=Design2)
    expect_equal(new$shifted, res$mean + 1:3)
})

test_that('bootstrap intervals use the replications of the row', {
    res <- run(c(10, 200, 50))
    new <- reSummarise(Summarise, results=res, boot_method='percentile', boot_draws=50)
    expect_same(new, res)
    expect_equal(new$BOOT_reps_2.5, c(10, 200, 50))
})

test_that('fatally terminated rows are NA, and do not affect the other rows', {
    for(row in 1:3){
        failing <- function(condition, dat, fixed_objects){
            if(condition$N == c(5, 10, 20)[row]) stop('always fails')
            Analyse(condition, dat, fixed_objects)
        }
        expect_warning(res <- run(c(10, 30, 20), analyse=failing), 'fatally terminated')
        new <- reSummarise(Summarise, results=res)
        expect_same(new, res)
        expect_true(is.na(new$mean[row]))
        expect_false(anyNA(new$mean[-row]))
    }
})

# failed with "object 'obj' not found"
test_that('results of a simulation without summarise can be used', {
    raw <- function(design, replications, analyse=Analyse, ...)
        runSimulation(design, replications=replications, seed=1:nrow(design), generate=Generate,
                      analyse=analyse, verbose=FALSE, ...)
    for(replications in list(10, c(10, 30, 20))){
        res <- run(replications)
        expect_same(reSummarise(Summarise, results=raw(Design, replications), Design=Design), res)
    }
    results <- raw(Design, c(10, 30, 20))
    expect_same(reSummarise(Summarise, results=as.data.frame(results), Design=Design), res)
    new <- reSummarise(Summarise, results=results, Design=Design, boot_method='basic', boot_draws=20)
    expect_same(new, res)

    # rows are found by their values, or by their order when the values were changed
    expect_same(reSummarise(Summarise, results=results, Design=Design[3:1, ]), res[3:1, ])
    changed <- reSummarise(Summarise, results=results, Design=createDesign(N=c(6, 11, 21)))
    expect_equal(changed$mean, res$mean)
    expect_error(reSummarise(Summarise, results=results, Design=createDesign(N=c(6, 11))),
                 'could not be matched')

    # vectors within the design
    nested <- createDesign(N=c(5, 10), means=list(c(0, 1), c(0, 2)))
    expect_equal(reSummarise(Summarise, results=raw(nested, 4:7), Design=nested)$reps, 4:7)

    # one condition, with and without Design
    one <- raw(Design[1, ], 10)
    first <- run(10)[1, ]
    expect_same(reSummarise(Summarise, results=one, Design=Design[1, ]), first)
    expect_same(reSummarise(Summarise, results=one), first, columns[-1])
    expect_same(reSummarise(function(results, fixed_objects)
        c(reps=nrow(results), mean=mean(results$mean), var=mean(results$var)),
        results=as.matrix(one)), first, columns[-1])

    # several conditions as a list
    lists <- raw(Design, 10, analyse=function(condition, dat, fixed_objects) list(m=mean(dat)))
    new <- reSummarise(function(condition, results, fixed_objects)
        c(mean=mean(sapply(results, `[[`, 'm'))), results=lists, Design=Design)
    expect_equal(new$mean, run(10)$mean)
})
