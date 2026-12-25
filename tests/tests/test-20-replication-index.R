context('REPLICATION column in the stored results')

# the index was correct within the simulation functions, but 0 for every stored replication
Design <- createDesign(N=c(5, 10))
Generate <- function(condition, fixed_objects) rnorm(condition$N)
Analyse <- function(condition, dat, fixed_objects)
    c(mean=mean(dat), index=condition$REPLICATION)
Summarise <- function(condition, results, fixed_objects)
    c(columns=ncol(results), mean=mean(results$mean))
run <- function(replications=20, ..., analyse=Analyse, control=list())
    runSimulation(Design, replications=replications, seed=1:2, generate=Generate,
                  analyse=analyse, summarise=Summarise, verbose=FALSE, ...,
                  control=c(control, list(include_replication_index=TRUE)))

test_that('stored results contain the index of each replication', {
    results <- SimResults(run())
    expect_equal(results$REPLICATION, rep(1:20, 2))
    expect_equal(results$REPLICATION, results$index)

    # different numbers of replications, and one-row data.frames from Analyse()
    results <- SimResults(run(c(5, 8), analyse=function(condition, dat, fixed_objects)
        data.frame(mean=mean(dat), index=condition$REPLICATION)))
    expect_equal(results$REPLICATION, c(1:5, 1:8))
    expect_equal(results$REPLICATION, results$index)

    # include_reps is the same option, and the column is absent by default
    results <- SimResults(runSimulation(Design, replications=3, generate=Generate, analyse=Analyse,
                                        summarise=Summarise, verbose=FALSE,
                                        control=list(include_reps=TRUE)))
    expect_equal(results$REPLICATION, rep(1:3, 2))
    results <- SimResults(runSimulation(Design, replications=3, generate=Generate,
                                        analyse=function(condition, dat, fixed_objects)
                                            c(mean=mean(dat)),
                                        summarise=Summarise, verbose=FALSE))
    expect_equal(colnames(results), c('N', 'mean'))
})

test_that('the index is that of the replications which were evaluated before max_time', {
    slow <- function(condition, dat, fixed_objects){
        Sys.sleep(.2)
        Analyse(condition, dat, fixed_objects)
    }
    expect_warning(res <- runSimulation(Design[1, ], replications=50, seed=1, generate=Generate,
                                        analyse=slow, summarise=Summarise, verbose=FALSE,
                                        save=FALSE, control=list(include_replication_index=TRUE,
                                                                 max_time='00:00:02')),
                   'max_time exceeded')
    results <- SimResults(res)
    expect_lt(nrow(results), 50)
    expect_equal(results$REPLICATION, results$index)
})

test_that('the index is kept when resuming', {
    old <- setwd(withr::local_tempdir())
    on.exit(setwd(old))
    stop_in_row2 <- function(condition, dat, fixed_objects){
        if(condition$N == 10 && condition$REPLICATION == 7) rlang::interrupt()
        Analyse(condition, dat, fixed_objects)
    }
    tryCatch(run(analyse=stop_in_row2), interrupt=function(e) NULL)
    expect_true(any(grepl('^SIMDESIGN-TEMPFILE', dir())))
    expect_equal(SimResults(run())$REPLICATION, rep(1:20, 2))
})

test_that('reSummarise() gives summarise the same columns as runSimulation()', {
    res <- run()
    again <- reSummarise(Summarise, results=res)
    expect_equal(again$columns, res$columns)
    expect_equal(again$mean, res$mean)
})
