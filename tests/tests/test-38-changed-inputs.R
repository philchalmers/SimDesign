context('changed-inputs')

# a resumed simulation kept the completed rows, and SimCollect() pooled files, without noticing that
# the design, seed, or functions had changed

Design <- createDesign(N=c(10, 20, 30, 40))
Generate <- function(condition, fixed_objects) rnorm(condition$N)
Analyse <- function(condition, dat, fixed_objects) c(mean=mean(dat))
Analyse2 <- function(condition, dat, fixed_objects) c(mean=mean(dat) + 100)
Summarise <- function(condition, results, fixed_objects) c(mean=mean(results[[1]]))

run <- function(design=Design, analyse=Analyse, seed=1:nrow(design), replications=5,
                generate=Generate, ...)
    runSimulation(design, replications=replications, generate, analyse, Summarise, seed=seed,
                  verbose=FALSE, progress=FALSE, ...)
# as though R was terminated in the third row. The functions remain the same
Generate_stop <- function(condition, fixed_objects){
    if(condition$N == 30 && file.exists('stop')) stop('interrupted')
    rnorm(condition$N)
}
interrupt <- function(...){
    file.create('stop')
    expect_error(run(generate=Generate_stop, control=list(stop_on_fatal=TRUE), ...), 'interrupted')
    file.remove('stop')
}
resume <- function(..., generate=Generate_stop) run(generate=generate, ...)
in_tempdir <- function(expr){
    dir <- tempfile('changed'); dir.create(dir)
    old <- setwd(dir)
    on.exit({setwd(old); unlink(dir, recursive=TRUE)})
    force(expr)
}

test_that('resuming with the same inputs is silent', in_tempdir({
    full <- run(save=FALSE)
    interrupt()
    expect_silent(sim <- resume())
    expect_equal(sim$mean, full$mean, tolerance=0)
    # comments and formatting do not matter
    interrupt()
    commented <- eval(parse(text='function(condition, dat, fixed_objects)   # the mean
                                      c(mean = mean(dat))', keep.source=TRUE))
    expect_silent(resume(analyse=commented))
}))

test_that('a changed design stops', in_tempdir({
    interrupt()
    expect_error(resume(design=createDesign(N=c(10, 200, 30, 40))), 'changed for row\\(s\\) 2')
    # nothing was lost
    expect_silent(sim <- resume())
    expect_equal(nrow(sim), 4)

    # rows that were not completed may change
    interrupt()
    sim <- expect_silent(resume(design=createDesign(N=c(10, 20, 35, 45))))
    expect_equal(sim$N, c(10, 20, 35, 45))
    expect_length(dir(), 0)
}))

test_that('a changed seed, number of replications, or function gives a warning', in_tempdir({
    full <- run(save=FALSE)
    interrupt()
    expect_warning(sim <- resume(seed=11:14), 'row\\(s\\) 1,2 .*different seed')
    # the seeds are those that were used
    expect_equal(sim$SEED, c(1, 2, 13, 14))
    expect_equal(sim$mean[1:2], full$mean[1:2], tolerance=0)

    interrupt()
    expect_warning(sim <- resume(replications=8), 'row\\(s\\) 1,2 .*different replications')
    expect_equal(sim$REPLICATIONS, c(5, 5, 8, 8))

    interrupt()
    expect_warning(sim <- resume(analyse=Analyse2), 'row\\(s\\) 1,2 .*different analyse function')
    expect_equal(sim$mean, full$mean + c(0, 0, 100, 100))

    # one function of several
    interrupt(analyse=list(a=Analyse, b=Analyse))
    expect_silent(resume(analyse=list(a=Analyse, b=Analyse)))
    interrupt(analyse=list(a=Analyse, b=Analyse))
    expect_warning(resume(analyse=list(a=Analyse, b=Analyse2)), 'different analyse function')

    # a random seed is not a change
    interrupt(seed=NULL)
    expect_silent(resume(seed=NULL))
    expect_length(dir(), 0)
}))

test_that('a changed function is reported when resuming within a row', in_tempdir({
    # stops after two checkpoints, in the same way as an interrupted session
    analyse <- function(condition, dat, fixed_objects){
        if(file.exists('stop') && length(dir(pattern='-reps-')) == 2L) stop('interrupted')
        c(mean=mean(dat))
    }
    analyse2 <- function(condition, dat, fixed_objects) c(mean=mean(dat) + 100)
    go <- function(analyse, ...)
        run(Design[1:2, ], analyse=analyse, replications=10, save_details=list(checkpoint=2), ...)
    file.create('stop')
    expect_error(go(analyse, control=list(stop_on_fatal=TRUE)), 'interrupted')
    file.remove('stop')
    saved <- dir()
    expect_length(grep('-reps-', saved), 2)
    expect_silent(sim <- go(analyse))
    full <- run(Design[1:2, ], replications=10, save=FALSE)
    expect_equal(sim$mean, full$mean, tolerance=0)

    file.create('stop')
    expect_error(go(analyse, control=list(stop_on_fatal=TRUE)), 'interrupted')
    file.remove('stop')
    w <- capture_warnings(sim <- go(analyse2))
    expect_length(w, 1)
    expect_match(w, 'design row 1 were created with a different analyse function')
    expect_equal(sim$mean, full$mean + c(60, 100))
}))

test_that('SimCollect() reports files that were created with other functions', in_tempdir({
    run(filename='a')
    run(filename='b', seed=5:8)
    run(filename='c', seed=9:12, analyse=Analyse2)
    run(filename='d', seed=13:16, analyse=list(a=Analyse, b=Analyse))
    expect_silent(SimCollect(files=c('a.rds', 'b.rds')))
    expect_warning(SimCollect(files=c('a.rds', 'b.rds', 'c.rds')),
                   'analyse function in the following files differs from "a.rds":\nc.rds$')

    # files of earlier versions do not contain this information
    a <- readRDS('a.rds')
    attr(a, 'extra_info')$code <- NULL
    saveRDS(a, 'old.rds')
    expect_silent(SimCollect(files=c('old.rds', 'c.rds')))
    expect_false('code' %in% names(summary(readRDS('b.rds'))))
}))
