context('checkpoints')

Design <- createDesign(N=c(10, 20))
Generate <- function(condition, fixed_objects){
    if(runif(1) < .1) stop('bad draw', call.=FALSE)
    rnorm(condition$N)
}
Analyse <- function(condition, dat, fixed_objects){
    if(mean(dat) > .4) warning('large mean')
    c(mean=mean(dat), u=runif(1))
}
Summarise <- function(condition, results, fixed_objects)
    c(mean=mean(results$mean), u=mean(results$u), draw=runif(1))
# stops the R session, as if it was killed, when the given replication is reached
stop_at <- function(row, rep) function(condition, fixed_objects){
    if(condition$ID == row && condition$REPLICATION == rep)
        rlang::interrupt()
    Generate(condition, fixed_objects)
}
run <- function(generate=Generate, design=Design, replications=50, checkpoint=10, ...,
                details=list(), control=list())
    runSimulation(design, replications=replications, generate=generate, analyse=Analyse,
                  summarise=Summarise, verbose=FALSE, ...,
                  save_details=c(details, list(checkpoint=checkpoint)),
                  control=c(control, list(include_replication_index=TRUE, store_Random.seeds=TRUE,
                                          store_warning_seeds=TRUE)))
interrupted <- function(...) tryCatch(run(...), interrupt=function(e) 'interrupted')
comparable <- function(sim){
    info <- attr(sim, 'extra_info')
    list(as.data.frame(sim)[setdiff(colnames(sim), c('SIM_TIME', 'RAM_USED', 'COMPLETED'))],
         info[c('stored_results', 'stored_Random.seeds_list', 'error_seeds', 'warning_seeds')],
         attr(sim, 'ERROR_msg'), attr(sim, 'WARNING_msg'))
}
in_tempdir <- function(code){
    old <- setwd(withr::local_tempdir())
    on.exit(setwd(old))
    code
}
temps <- function() sort(sub('_.*-row-', '-', dir(pattern='^SIMDESIGN-TEMPROWS')))

test_that('checkpoints do not change the results and leave no files', in_tempdir({
    whole <- run(seed=1:2, checkpoint=NULL)
    for(size in c(1, 7, 50, 1000))
        expect_identical(comparable(run(seed=1:2, checkpoint=size)), comparable(whole))
    capture.output(res <- run(seed=1:2, progress=TRUE))
    expect_identical(comparable(res), comparable(whole))
    expect_length(dir(), 0)
}))

test_that('an interrupted row continues after the last checkpoint', in_tempdir({
    whole <- comparable(run(seed=1:2))
    for(row in 1:2){
        expect_equal(interrupted(stop_at(row, 38), seed=1:2), 'interrupted')
        reps <- paste0('SIMDESIGN-TEMPROWS-', row, '-reps-', c('1-10', '11-20', '21-30'))
        expect_true(all(reps %in% temps()))
        # replications up to 30 are not evaluated again
        evaluated <- integer()
        record <- function(condition, fixed_objects){
            if(condition$ID == row) evaluated <<- c(evaluated, condition$REPLICATION)
            Generate(condition, fixed_objects)
        }
        res <- run(record, seed=1:2, checkpoint=8)
        expect_equal(unique(evaluated), 31:50)
        expect_identical(comparable(res), whole)
        expect_length(dir(), 0)
    }
}))

test_that('a row can be finished on a cluster, or with more replications', in_tempdir({
    whole <- comparable(run(seed=1:2))
    interrupted(stop_at(1, 38), seed=1:2)
    expect_identical(comparable(run(seed=1:2, parallel=TRUE, ncores=2)), whole)
    interrupted(stop_at(2, 38), seed=1:2)
    expect_identical(comparable(run(seed=1:2, replications=c(50, 90))),
                     comparable(run(seed=1:2, replications=c(50, 90), checkpoint=NULL)))
    interrupted(stop_at(1, 38), seed=1:2)
    expect_identical(comparable(run(seed=1:2, replications=25)),
                     comparable(run(seed=1:2, replications=25, checkpoint=NULL)))
}))

test_that('without a seed the resumed run uses the seeds of the first', in_tempdir({
    interrupted(stop_at(2, 38))
    res <- run()
    expect_identical(comparable(run(seed=attr(res, 'extra_info')$seeds)), comparable(res))
}))

test_that('saved replications are not mixed with those of another simulation', in_tempdir({
    interrupted(stop_at(1, 38), seed=1:2)
    expect_warning(res <- run(seed=3:4), 'seed or the design has changed')
    expect_identical(comparable(res), comparable(run(seed=3:4)))
    interrupted(stop_at(1, 38), seed=1:2)
    other <- createDesign(N=c(11, 20))
    expect_warning(res <- run(design=other, seed=1:2), 'seed or the design has changed')
    expect_identical(comparable(res), comparable(run(design=other, seed=1:2)))
    # nor used after resume = FALSE
    interrupted(stop_at(1, 38), seed=1:2)
    interrupted(stop_at(1, 5), seed=1:2, resume=FALSE)
    expect_length(temps(), 0)
    SimClean()
    expect_length(dir(), 0)
}))

test_that('files that were being written are ignored', in_tempdir({
    whole <- comparable(run(seed=1:2))
    interrupted(stop_at(1, 38), seed=1:2)
    file <- dir(pattern='reps-21-30$')
    writeBin(readBin(file, 'raw', 50), paste0(file, '.tmp'))
    file.remove(file)
    expect_identical(comparable(run(seed=1:2)), whole)
    expect_length(dir(), 0)
}))

test_that('checkpoints work together with save_results, save_seeds and prepare', in_tempdir({
    prepare <- function(condition, fixed_objects) list(z=rnorm(1))
    args <- list(seed=1:2, save_results=TRUE, prepare=prepare, control=list(save_seeds=TRUE))
    whole <- do.call(run, args)
    whole_results <- SimResults(whole)
    SimClean(results=TRUE, seeds=TRUE)
    for(row in 1:2){
        do.call(interrupted, c(stop_at(row, 38), args))
        res <- do.call(run, args)
        expect_identical(comparable(res), comparable(whole))
        expect_identical(SimResults(res), whole_results)
        SimClean(results=TRUE, seeds=TRUE)
        expect_length(dir(), 0)
    }
}))

test_that('checkpoint is checked', in_tempdir({
    expect_error(run(checkpoint=0), 'checkpoint must be a single number')
    expect_error(run(control=list(replication_streams=FALSE)), 'requires control\\$replication_streams')
    expect_warning(run(save=FALSE), 'checkpoint has no effect')
}))

# array jobs, with files in the directory sims/
job <- function(arrayID, generate=Generate, checkpoint=10, replications=50, iseed=1234, ...)
    tryCatch(runArraySimulation(Design, replications=replications, generate=generate,
                                analyse=Analyse, summarise=Summarise, iseed=iseed,
                                arrayID=arrayID, filename='mysim', dirname='sims', verbose=FALSE,
                                save_details=list(checkpoint=checkpoint),
                                control=list(include_replication_index=TRUE,
                                             store_Random.seeds=TRUE), ...),
             interrupt=function(e) 'interrupted')
stop_job <- function(rep, N=c(10, 20)) function(condition, fixed_objects){
    if(condition$REPLICATION == rep && condition$N %in% N) rlang::interrupt()
    Generate(condition, fixed_objects)
}

test_that('interrupted array jobs continue, also when several share a directory', in_tempdir({
    whole <- lapply(1:2, \(id) comparable(job(id, checkpoint=NULL)))
    unlink('sims', recursive=TRUE)
    for(id in 1:2) expect_equal(job(id, stop_job(38)), 'interrupted')
    expect_equal(sum(grepl('sims_mysim-array1-row1-row-1-reps-', dir())), 3)
    expect_equal(sum(grepl('sims_mysim-array2-row2-row-1-reps-', dir())), 3)
    expect_length(dir('sims'), 0)
    # finishing one job leaves the files of the other
    evaluated <- integer()
    record <- function(condition, fixed_objects){
        evaluated <<- c(evaluated, condition$REPLICATION)
        Generate(condition, fixed_objects)
    }
    expect_identical(comparable(job(2L, record)), whole[[2]])
    expect_equal(unique(evaluated), 31:50)
    expect_equal(sum(grepl('array1-row1-row-1-reps-', dir())), 3)
    expect_identical(comparable(job(1L)), whole[[1]])
    expect_equal(dir(), 'sims')
    expect_setequal(dir('sims'), c('mysim-1.rds', 'mysim-2.rds'))
    expect_identical(comparable(readRDS('sims/mysim-1.rds')), whole[[1]])
    expect_equal(SimCollect('sims')$REPLICATIONS, c(50, 50))
}))

test_that('an interrupted array job with several rows does not repeat the completed rows', in_tempdir({
    both <- function(arrayID) 1:2
    job(1, array2row=both, checkpoint=NULL)
    whole <- lapply(dir('sims', full.names=TRUE), \(f) comparable(readRDS(f)))
    unlink('sims', recursive=TRUE)
    expect_equal(job(1, stop_job(38, N=20), array2row=both), 'interrupted')
    expect_equal(dir('sims'), 'mysim-1.rds')
    job(1, array2row=both)
    expect_equal(dir('sims'), c('mysim-1.rds', 'mysim-2.rds'))
    expect_identical(lapply(dir('sims', full.names=TRUE), \(f) comparable(readRDS(f))), whole)
    expect_equal(dir(), 'sims')
}))
