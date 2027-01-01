context('SimCollect-duplicates')

# replications with the same seed were counted once for every file that contained them, for
# example after submitting an array job twice

Design <- createDesign(N=c(10, 20, 30))
Design2 <- expandDesign(Design, 2)
Generate <- function(condition, fixed_objects) rnorm(condition$N)
Analyse <- function(condition, dat, fixed_objects){
    if(dat[1] > 1) warning('large')
    if(dat[1] < -1) stop('small')
    c(mean=mean(dat))
}
Summarise <- function(condition, results, fixed_objects) c(mean=mean(results$mean))

submit <- function(jobs, replications=10, summarise=Summarise, analyse=Analyse, iseed=123, filename='job')
    for(i in jobs)
        runArraySimulation(Design2, replications=replications, generate=Generate, analyse=analyse,
                           summarise=summarise, iseed=iseed, arrayID=i, filename=filename, dirname='sim',
                           verbose=FALSE)
run <- function(seed, ..., design=Design, replications=10, analyse=Analyse, summarise=Summarise)
    runSimulation(design, replications=replications, Generate, analyse, summarise, seed=seed, save=FALSE,
                  verbose=FALSE, progress=FALSE, ...)
in_tempdir <- function(expr){
    dir <- tempfile('collect'); dir.create(dir)
    old <- setwd(dir)
    on.exit({setwd(old); unlink(dir, recursive=TRUE)})
    force(expr)
}
expect_same <- function(x, y){
    for(nm in c('N', 'mean', 'REPLICATIONS', 'WARNINGS', 'ERRORS'))
        expect_equal(x[[nm]], y[[nm]], tolerance=0)
    expect_equal(SimResults(x)$mean, SimResults(y)$mean, tolerance=0)
    expect_equal(SimExtract(x, 'errors'), SimExtract(y, 'errors'))
    expect_equal(SimExtract(x, 'warnings'), SimExtract(y, 'warnings'))
    expect_equal(SimExtract(x, 'Design.ID'), SimExtract(y, 'Design.ID'))
}

test_that('array jobs that were submitted twice are counted once', in_tempdir({
    submit(1:6)
    expect_silent(once <- SimCollect('sim/'))
    expect_equal(once$REPLICATIONS, rep(20, 3))

    submit(1)
    expect_true(file.exists('sim/job-1-1.rds'))
    expect_silent(SimCheck('sim/'))
    expect_warning(twice <- SimCollect('sim/'), 'duplicates were not included:\nsim/job-1')
    expect_same(twice, once)

    submit(2:6)
    expect_silent(SimCheck('sim/'))
    expect_warning(twice <- SimCollect('sim/'), 'duplicates were not included')
    expect_same(twice, once)
    suppressWarnings(expect_message(SimCollect('sim/', check.only=TRUE, target.reps=20), 'All replications'))
}))

test_that('the file with the most replications is used', in_tempdir({
    submit(1:6)
    once <- SimCollect('sim/')
    file.remove('sim/job-3.rds')
    submit(3, replications=4)
    submit(3)
    expect_warning(sim <- SimCollect('sim/'), 'duplicates were not included:\nsim/job-3.rds$')
    expect_same(sim, once)
}))

test_that('the last file is used when the replications are equal', in_tempdir({
    submit(1:6)
    submit(1:6, analyse=function(condition, dat, fixed_objects) c(mean=mean(dat) + 100))
    for(shift in c(-60, 60)){
        Sys.setFileTime(paste0('sim/job-', 1:6, '-1.rds'), Sys.time() + shift)
        sim <- suppressWarnings(SimCollect('sim/'))
        expect_equal(all(sim$mean > 50), shift > 0)
    }
}))

test_that('only the duplicated design rows of a file are removed', in_tempdir({
    run(1:3, filename='a')
    run(c(4L, 2L, 5L), filename='b')
    run(c(4L, 6L, 5L), filename='c')
    expect_warning(sim <- SimCollect(files=c('a.rds', 'b.rds')), 'duplicates were not included:\na.rds')
    expect_equal(sim$REPLICATIONS, c(20, 10, 20))
    a <- readRDS('a.rds'); b <- readRDS('b.rds')
    expect_equal(sim$mean[2], a$mean[2])
    expect_equal(sim$mean[c(1, 3)], ((a$mean + b$mean) / 2)[c(1, 3)])
    expect_equal(sim$WARNINGS[c(1, 3)], (a$WARNINGS + b$WARNINGS)[c(1, 3)])
    expect_equal(sim$WARNINGS[2], a$WARNINGS[2])

    # the same file twice
    expect_warning(sim <- SimCollect(files=c('a.rds', 'a.rds')), 'duplicates')
    expect_equal(sim$mean, a$mean)
    # different seeds
    sim <- expect_silent(SimCollect(files=c('a.rds', 'c.rds')))
    expect_equal(sim$REPLICATIONS, rep(20, 3))
}))

test_that('the same seed in different conditions is not a duplicate', in_tempdir({
    run(c(1L, 1L, 1L), filename='a')
    run(c(1L, 1L, 1L), design=createDesign(N=c(40, 50, 60)), filename='b')
    sim <- expect_silent(SimCollect(files=c('a.rds', 'b.rds'), force=TRUE))
    expect_equal(sim$REPLICATIONS, rep(10, 6))
}))

test_that('files that were collected before are recognised', in_tempdir({
    submit(1:6)
    once <- SimCollect('sim/', filename='sim/all.rds')
    expect_warning(sim <- SimCollect('sim/'), 'duplicates were not included')
    expect_same(sim, once)

    # new replications can be added
    more <- paste0('sim/more-', 1:6, '.rds')
    submit(1:6, iseed=321, filename='more')
    sim <- expect_no_warning(SimCollect(files=c('sim/all.rds', more), filename='total.rds'))
    expect_equal(sim$REPLICATIONS, rep(40, 3))
    expect_warning(again <- SimCollect(files=c('total.rds', more[1:2])), 'sim/more-1.rds\nsim/more-2.rds')
    expect_same(again, sim)

    # two collected files that have some replications in common cannot be separated
    submit(1:6, iseed=99, filename='other')
    SimCollect(files=c(paste0('sim/job-', c(1, 3, 5), '.rds'), paste0('sim/other-', c(1, 3, 5), '.rds')),
               filename='both.rds')
    expect_warning(SimCollect(files=c('both.rds', 'total.rds')), 'counted twice')
}))

test_that('list results are supported', in_tempdir({
    analyse <- function(condition, dat, fixed_objects) list(mean=mean(dat), x='a')
    summarise <- function(condition, results, fixed_objects)
        c(mean=mean(sapply(results, `[[`, 'mean')))
    run(1:3, filename='a', analyse=analyse, summarise=summarise)
    run(c(4L, 2L, 5L), filename='b', analyse=analyse, summarise=summarise)
    expect_warning(sim <- SimCollect(files=c('a.rds', 'b.rds')), 'duplicates')
    expect_equal(sim$REPLICATIONS, c(20, 10, 20))
    expect_equal(sim$mean[2], readRDS('a.rds')$mean[2])
}))
