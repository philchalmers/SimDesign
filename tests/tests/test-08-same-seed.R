context('same-seed')

# One seed must give the same simulation whichever way it is run (#101). Each simulation below is run serially first and
# every other way of running it is compared with that.

# everything in the returned object, other than timings, dates and the way it was run
comparable <- function(sim){
    if(!is(sim, 'SimDesign')) return(sim)
    drop_times <- function(x){
        attr(x, 'generate_analyse_time') <- NULL
        if(is.list(x) && !is.data.frame(x)) lapply(x, drop_times) else x
    }
    info <- attr(sim, 'extra_info')
    list(sim=as.data.frame(sim)[setdiff(colnames(sim), c('SIM_TIME', 'RAM_USED', 'COMPLETED'))],
         results=drop_times(info$stored_results),
         Random.seeds=info$stored_Random.seeds_list,
         prepare_seeds=info$prepare_seeds,
         errors=attr(sim, 'ERROR_msg'), error_seeds=info$error_seeds,
         warnings=attr(sim, 'WARNING_msg'), warning_seeds=info$warning_seeds)
}

make_runner <- function(...){
    fixed <- list(..., save=FALSE)
    function(..., control=list(), verbose=FALSE, progress=FALSE){
        args <- c(fixed, list(...), list(verbose=verbose, progress=progress))
        args$control <- modifyList(list(store_Random.seeds=TRUE, store_warning_seeds=TRUE,
                                        print_RAM=FALSE), control)
        capture.output(sim <- suppressMessages(do.call(runSimulation, args)))
        comparable(sim)
    }
}

run_array <- function(..., iseed, rows){
    file <- basename(tempfile('sameseed'))
    on.exit(unlink(dir(pattern=file)))
    lapply(rows, \(row)
        comparable(runArraySimulation(..., iseed=iseed, arrayID=row, filename=file, verbose=FALSE,
                                      control=list(store_Random.seeds=TRUE,
                                                   store_warning_seeds=TRUE, print_RAM=FALSE))))
}

expect_same_everywhere <- function(run, mirai=TRUE){
    serial <- run()
    psock <- list(use_mirai=FALSE, type='PSOCK')
    expect_identical(run(), serial, label='second serial run')
    expect_identical(run(progress=TRUE, verbose=TRUE), serial, label='serial with progress bar')
    expect_identical(run(parallel=TRUE, ncores=2, control=psock), serial, label='2 cores')
    expect_identical(run(parallel=TRUE, ncores=3, control=psock), serial, label='3 cores')
    expect_identical(run(parallel=TRUE, ncores=2, control=psock, progress=TRUE, verbose=TRUE),
                     serial, label='2 cores with progress bar')
    if(mirai && requireNamespace('mirai', quietly=TRUE))
        expect_identical(run(parallel=TRUE, ncores=3), serial, label='3 mirai cores')

    old_plan <- future::plan(future::sequential)
    on.exit(future::plan(old_plan))
    expect_identical(run(parallel='future'), serial, label='future, sequential')
    future::plan(future::multisession, workers=2)
    expect_identical(run(parallel='future'), serial, label='future, 2 workers')
    invisible(serial)
}

Design <- createDesign(N=c(10, 20))

Generate <- function(condition, fixed_objects){
    if(runif(1) < .15) stop('bad draw')
    rnorm(condition$N)
}

Analyse <- function(condition, dat, fixed_objects){
    if(mean(dat) > .4) warning('large mean')
    if(mean(dat) < -.5) stop('small mean')
    c(mean=mean(dat), boot=mean(sample(dat, replace=TRUE)))
}

Summarise <- function(condition, results, fixed_objects)
    c(colMeans(results), noise=rnorm(1))

test_that('errors, warnings, seeds and results match', {
    # integer seeds
    run <- make_runner(design=Design, replications=25, generate=Generate, analyse=Analyse,
                       summarise=Summarise, seed=c(1, 2))
    serial <- expect_same_everywhere(run)
    # the checks above are only worth something if these occurred
    expect_true(all(serial$sim$ERRORS > 0))
    expect_true(any(serial$sim$WARNINGS > 0))
    expect_equal(nrow(serial$results), 50)
    expect_equal(anyDuplicated(serial$results$mean), 0)

    # genSeeds() seeds
    run <- make_runner(design=Design, replications=25, generate=Generate, analyse=Analyse,
                       summarise=Summarise, seed=genSeeds(Design, iseed=1234))
    expect_same_everywhere(run)
})

test_that('array jobs match runSimulation()', {
    args <- list(design=Design, replications=25, generate=Generate, analyse=Analyse,
                 summarise=Summarise)
    whole <- do.call(make_runner, c(args, list(seed=genSeeds(Design, iseed=1234))))()
    arrays <- do.call(run_array, c(args, list(iseed=1234, rows=1:2)))
    arrays2 <- do.call(run_array, c(args, list(iseed=1234, rows=1:2, parallel=TRUE, ncores=2)))
    expect_identical(arrays2, arrays)
    for(row in 1:2){
        expect_equal(arrays[[row]]$sim$mean, whole$sim$mean[row], tolerance=0)
        expect_equal(arrays[[row]]$sim$noise, whole$sim$noise[row], tolerance=0)
        expect_equal(arrays[[row]]$Random.seeds[[1]], whole$Random.seeds[[row]], tolerance=0)
        expect_identical(arrays[[row]]$results$boot,
                         whole$results$boot[whole$results$N == Design$N[row]])
    }
})

test_that('prepare(), bootstrap CIs and lists of functions match', {
    Prepare <- function(condition, fixed_objects) list(shift=rnorm(1))
    run <- make_runner(design=Design, replications=20, prepare=Prepare,
                       generate=list(norm=function(condition, fixed_objects){
                                         GenerateIf(condition$N == 10)
                                         rnorm(condition$N, fixed_objects$shift)},
                                     unif=function(condition, fixed_objects){
                                         GenerateIf(condition$N == 20)
                                         runif(condition$N, fixed_objects$shift, 5)}),
                       analyse=list(mean=function(condition, dat, fixed_objects) mean(dat),
                                    median=function(condition, dat, fixed_objects) median(dat)),
                       summarise=function(condition, results, fixed_objects) colMeans(results),
                       seed=c(3, 4), boot_method='percentile', boot_draws=50)
    serial <- expect_same_everywhere(run)
    expect_false(is.null(serial$prepare_seeds[[1]]))
    expect_true(any(grepl('^BOOT', colnames(serial$sim))))
})

test_that('results without a summarise function match', {
    run <- make_runner(design=Design, replications=15, generate=Generate, analyse=Analyse,
                       seed=c(5, 6))
    expect_same_everywhere(run)

    # list output
    run <- make_runner(design=Design, replications=15, generate=Generate, seed=c(5, 6),
                       analyse=function(condition, dat, fixed_objects) list(dat[1:2], mean(dat)),
                       summarise=function(condition, results, fixed_objects)
                           c(first=results[[1]][[1]][1], n=length(results)))
    expect_same_everywhere(run)
})

test_that('load balancing does not change the results', {
    # unequal run times, so that the cores finish out of order
    run <- make_runner(design=Design, replications=24, generate=Generate,
                       analyse=function(condition, dat, fixed_objects){
                           Sys.sleep(abs(dat[1]) / 100)
                           c(mean=mean(dat))
                       }, summarise=Summarise, seed=c(7, 8))
    serial <- run()
    old <- pbapply::pboptions(use_lb=TRUE)
    on.exit(pbapply::pboptions(old))
    for(use_mirai in c(FALSE, requireNamespace('mirai', quietly=TRUE)))
        expect_identical(run(parallel=TRUE, ncores=3, progress=TRUE, verbose=TRUE,
                             control=list(use_mirai=use_mirai)), serial)
})

test_that('stored seeds replay a replication', {
    args <- list(design=Design, replications=10, generate=Generate, analyse=Analyse, seed=c(1, 2))
    sim <- do.call(make_runner, c(args, list(summarise=Summarise)))(parallel=TRUE, ncores=2)
    rows <- which(sim$results$N == 10)
    # seeds of the accepted draws
    for(r in c(1, 6, 10)){
        replay <- runSimulation(Design[1, ], replications=1, generate=Generate, analyse=Analyse,
                                load_seed=as.integer(sim$Random.seeds[[1]][r, ]),
                                verbose=FALSE, progress=FALSE)
        expect_equal(replay$mean, sim$results$mean[rows[r]], tolerance=0)
        expect_equal(replay$boot, sim$results$boot[rows[r]], tolerance=0)
    }
})

test_that('more replications keep the earlier ones', {
    run <- function(replications)
        make_runner(design=Design, replications=replications, generate=Generate, analyse=Analyse,
                    summarise=Summarise, seed=c(1, 2))()$results
    few <- run(10); many <- run(30)
    for(N in Design$N)
        expect_identical(many$mean[many$N == N][1:10], few$mean[few$N == N])
})

test_that("the session's random numbers are left alone", {
    run <- make_runner(design=Design, replications=5, generate=Generate, analyse=Analyse,
                       summarise=Summarise, seed=c(1, 2))
    set.seed(1)
    kind <- RNGkind(); state <- .Random.seed
    # (starting mirai's own cluster draws from the session's random numbers)
    run(); run(parallel=TRUE, ncores=2, control=list(use_mirai=FALSE)); run(parallel='future')
    expect_identical(RNGkind(), kind)
    expect_identical(.Random.seed, state)

    # and nothing the session did before matters
    first <- run()
    rnorm(10)
    expect_identical(run(), first)
})

test_that('replication_streams = FALSE gives the results of earlier versions', {
    # version 2.29 and earlier: one set.seed() per design row, or one stream per core
    run <- function(...)
        runSimulation(Design, 6, generate=function(condition, fixed_objects) rnorm(condition$N),
                      analyse=function(condition, dat, fixed_objects) c(mean=mean(dat)),
                      summarise=function(condition, results, fixed_objects) c(m=mean(results$mean)),
                      verbose=FALSE, progress=FALSE, save=FALSE,
                      control=list(replication_streams=FALSE, use_mirai=FALSE), ...)
    kind <- RNGkind()
    on.exit(RNGkind(kind[1], kind[2], kind[3]))
    by_hand <- function(N, replications) replicate(replications, mean(rnorm(N)))

    sim <- run(seed=c(1, 2))
    expected <- c(sapply(1:2, \(i){ set.seed(i); by_hand(Design$N[i], 6) }))
    expect_equal(SimResults(sim)$mean, expected, tolerance=0)

    sim <- run(seed=c(1, 2), parallel=TRUE, ncores=2)
    RNGkind("L'Ecuyer-CMRG")
    expected <- c(sapply(1:2, \(i){
        set.seed(i)
        first <- .Random.seed
        core1 <- by_hand(Design$N[i], 3)
        assign('.Random.seed', parallel::nextRNGStream(first), envir=globalenv())
        c(core1, by_hand(Design$N[i], 3))
    }))
    expect_equal(SimResults(sim)$mean, expected, tolerance=0)
})

test_that('replication_streams and seed inputs are checked', {
    run <- make_runner(design=Design, replications=5, generate=Generate, analyse=Analyse,
                       summarise=Summarise)
    expect_error(run(seed=1:2, control=list(replication_streams=NA)), 'replication_streams')
    set.seed(1)
    expect_error(run(seed=list(.Random.seed, .Random.seed)), 'genSeeds')
})
