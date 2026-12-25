context('load balancing')

Design <- createDesign(N=c(10, 20))
Generate <- function(condition, fixed_objects) rnorm(condition$N) + fixed_objects$shift
Analyse <- function(condition, dat, fixed_objects) c(mean=mean(dat), pid=Sys.getpid())
Summarise <- function(condition, results, fixed_objects)
    c(mean=mean(results$mean), workers=length(unique(results$pid)),
      most=max(table(results$pid)))
# replication 1 takes as long as all the others together
Uneven <- function(condition, fixed_objects){
    Sys.sleep(if(condition$REPLICATION == 1) 2 else .02)
    rnorm(condition$N)
}
psock <- list(use_mirai=FALSE, type='PSOCK')
run <- function(generate=Generate, design=Design, replications=60, ..., control=list())
    runSimulation(design, replications=replications, generate=generate, analyse=Analyse,
                  summarise=Summarise, fixed_objects=list(shift=1), seed=1:nrow(design),
                  save=FALSE, verbose=FALSE, ...,
                  control=c(control, list(include_replication_index=TRUE)))
types <- c(list(PSOCK=psock), if(requireNamespace('mirai', quietly=TRUE)) list(mirai=list()))

test_that('results do not depend on load balancing', {
    means <- function(x) SimResults(x)$mean
    serial <- means(run())
    for(type in types) for(balance in c(TRUE, FALSE))
        expect_identical(means(run(parallel=TRUE, ncores=3,
                                   control=c(type, load_balance=balance))), serial)
    old_plan <- future::plan(future::multisession, workers=2)
    on.exit(future::plan(old_plan))
    expect_identical(means(run(parallel='future', control=list(load_balance=TRUE))), serial)
})

test_that('a busy core receives fewer replications', {
    for(type in types){
        # one core has the slow replication, the other should do nearly all of the rest
        res <- run(Uneven, Design[1,], 100, parallel=TRUE, ncores=2, control=type)
        expect_equal(res$workers, 2)
        expect_gt(res$most, 75)
        res <- run(Uneven, Design[1,], 100, parallel=TRUE, ncores=2,
                   control=c(type, load_balance=FALSE))
        expect_equal(res$most, 50)
    }
})

test_that('fewer replications than cores, and every progress bar, work', {
    for(type in types){
        expect_equal(run(replications=2, parallel=TRUE, ncores=3, control=type)$REPLICATIONS, c(2, 2))
        capture.output(res <- run(parallel=TRUE, ncores=2, progress=TRUE, control=type))
        expect_equal(res$REPLICATIONS, c(60, 60))
    }
})

test_that('errors are the same as in a serial run', {
    Fails <- function(condition, fixed_objects){
        if(condition$N == 20 && condition$REPLICATION >= 7)
            stop('failed in replication ', condition$REPLICATION)
        rnorm(condition$N)
    }
    fatal <- function(...) suppressWarnings(run(Fails, max_errors=3, ...))$FATAL_TERMINATION
    serial <- fatal()
    expect_match(serial[2], 'failed in replication 7')
    for(type in types) expect_identical(fatal(parallel=TRUE, ncores=3, control=type), serial)
    for(type in types)
        expect_error(run(Fails, parallel=TRUE, ncores=2, max_errors=3,
                         control=c(type, stop_on_fatal=TRUE)), 'failed in replication 7')
})

test_that('large fixed_objects are not sent with many small chunks', {
    expect_equal(SimDesign:::chunks_per_worker(list(1)), 10)
    expect_equal(SimDesign:::chunks_per_worker(numeric(2^20)), 2)
})

test_that('load_balance is checked', {
    expect_error(run(control=list(load_balance=2)), 'load_balance must be TRUE or FALSE')
})
