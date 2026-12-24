context('mixed-RNG-error-seeds')

# rows run in this session and rows run on the cluster have .Random.seed states of different
# lengths, which could not be combined when both kinds of row had errors (or stored warnings).
# This requires replication_streams = FALSE, or files from version 2.29 or earlier

Design <- createDesign(N=c(10, 20, 30))
Generate <- function(condition, fixed_objects) rnorm(condition$N)
Analyse <- function(condition, dat, fixed_objects){
    if(dat[1] > .8) stop('large first value')
    if(dat[2] > .8) warning('large second value')
    c(mean=mean(dat))
}
Summarise <- function(condition, results, fixed_objects) c(mean=mean(results$mean))

test_that('serial and parallel rows with errors can be combined', {
    for(not_parallel in list(1, 2:3)){
        sim <- runSimulation(Design, replications=30, Generate, Analyse, Summarise,
                             seed=1:3, parallel=TRUE, ncores=2, not_parallel=not_parallel,
                             control=list(use_mirai=FALSE, store_warning_seeds=TRUE,
                                          replication_streams=FALSE),
                             save=FALSE, verbose=FALSE, progress=FALSE)
        expect_true(all(sim$ERRORS > 0))
        expect_true(all(sim$WARNINGS > 0))
        errors <- SimExtract(sim, what='error_seeds')
        expect_equal(ncol(errors), sum(sim$ERRORS))
        expect_equal(ncol(SimExtract(sim, what='warning_seeds')), sum(sim$WARNINGS))

        # the stored seeds of both kinds of row still replay their error
        kind <- RNGkind()
        for(row in 1:3){
            pick <- which(startsWith(colnames(errors), paste0('Design_row_', row, '.')))[1]
            for(seed in list(errors[[pick]], errors[, pick]))
                expect_error(runSimulation(Design[row, ], replications=1, Generate, Analyse,
                                           Summarise, load_seed=seed, max_errors=1,
                                           verbose=FALSE, progress=FALSE), 'large first value')
        }
        RNGkind(kind[1], kind[2], kind[3])
    }
})

test_that('SimCollect() combines files from serial and parallel runs', {
    dir <- tempfile('collect'); dir.create(dir)
    old <- setwd(dir)
    on.exit({setwd(old); unlink(dir, recursive=TRUE)})
    run <- function(...)
        runSimulation(Design, replications=30, Generate, Analyse, Summarise,
                      control=list(use_mirai=FALSE, store_warning_seeds=TRUE,
                                          replication_streams=FALSE),
                      save=FALSE, verbose=FALSE, progress=FALSE, ...)
    serial <- run(seed=1:3, filename='serial')
    parallel <- run(seed=4:6, parallel=TRUE, ncores=2, filename='parallel')
    sim <- SimCollect(files=c('serial.rds', 'parallel.rds'))
    expect_equal(ncol(SimExtract(sim, what='error_seeds')),
                 sum(serial$ERRORS) + sum(parallel$ERRORS))
    expect_equal(ncol(SimExtract(sim, what='warning_seeds')),
                 sum(serial$WARNINGS) + sum(parallel$WARNINGS))
})
