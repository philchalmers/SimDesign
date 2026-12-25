context('max_time on a cluster')

# max_time was compared with proc.time() on the workers, which counts from when each worker was
# started. In a session that was open for longer than max_time it was never reached
test_that('max_time stops the replications on the workers', {
    Generate <- function(condition, fixed_objects) { Sys.sleep(.25); 1 }
    Analyse <- function(condition, dat, fixed_objects) c(value=1)
    Summarise <- function(condition, results, fixed_objects) c(m=mean(results$value))
    limited <- function(cl)
        runSimulation(createDesign(N=1), replications=80, generate=Generate, analyse=Analyse,
                      summarise=Summarise, cl=cl, seed=1, save=FALSE, progress=FALSE,
                      verbose=FALSE, control=list(max_time='00:00:03'))

    # the session has to be older than the workers by more than max_time
    while(proc.time()[3L] < 10) Sys.sleep(.5)
    cl <- parallel::makePSOCKcluster(2)
    on.exit(parallel::stopCluster(cl), add=TRUE)

    expect_warning(res <- limited(cl), 'max_time exceeded')
    expect_gt(res$REPLICATIONS, 2)      # some were completed ...
    expect_lt(res$REPLICATIONS, 40)     # ... but far from the 80, which take 10 seconds
    expect_warning(res <- limited(NULL), 'max_time exceeded')
    expect_lt(res$REPLICATIONS, 20)
})
