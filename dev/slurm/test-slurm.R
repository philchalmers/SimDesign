# Tests that need a Slurm scheduler; run inside the container (see README.md)
library(testthat)
library(SimDesign)

mpi <- '/tmp/SimDesign/tests/tests/mpi'

slurm <- function(cmd, args) system2(cmd, args, stdout=TRUE, stderr=TRUE)

# submit and return the job ID
sbatch <- function(args){
    out <- slurm('sbatch', c('--parsable', args))
    if(!is.null(attr(out, 'status'))) stop(paste(out, collapse='\n'))
    sub(';.*', '', tail(out, 1L))
}

# states of the tasks of a job, named by the array ID
states <- function(id){
    out <- slurm('scontrol', c('-o', 'show', 'job', id))
    task <- ifelse(grepl('ArrayTaskId=', out), sub('.*ArrayTaskId=(\\S+).*', '\\1', out), '')
    setNames(sub('.*JobState=(\\S+).*', '\\1', out), task)
}

wait_for <- function(cond, seconds=180){
    end <- Sys.time() + seconds
    while(!cond()){
        if(Sys.time() > end) stop('timed out: ', paste(slurm('squeue', '-a'), collapse='\n'))
        Sys.sleep(.5)
    }
}

finish <- function(id, ...){
    active <- c('PENDING', 'CONFIGURING', 'RUNNING', 'COMPLETING', 'SUSPENDED', 'REQUEUED')
    wait_for(\() !any(states(id) %in% active), ...)
    s <- states(id)
    s[order(as.integer(names(s)))]
}

in_shared_dir <- function(code){
    dir <- tempfile('job', tmpdir=path.expand('~'))
    dir.create(dir)
    old <- setwd(dir)
    on.exit(setwd(old))
    code
}

comparable <- function(sim){
    drop <- c('SIM_TIME', 'RAM_USED', 'COMPLETED')
    list(as.data.frame(sim)[setdiff(colnames(sim), drop)], SimExtract(sim, 'results'))
}

logs <- function(id, task) paste(readLines(sprintf('slurm-%s_%s.out', id, task), warn=FALSE),
                                 collapse='\n')

# writes a script whose job is to run the rows of Design, returns the shell script to submit
write_job <- function(generate='rnorm(condition$N)', details='list()'){
    writeLines(sprintf("
library(SimDesign)
Design <- expandDesign(createDesign(N=c(10, 20)), 8)
Generate <- function(condition, fixed_objects) { %s }
Analyse <- function(condition, dat, fixed_objects) c(mean=mean(dat), u=runif(1))
Summarise <- function(condition, results, fixed_objects) colMeans(results)
runArraySimulation(Design, replications=30, generate=Generate, analyse=Analyse,
                   summarise=Summarise, iseed=1234, dirname='sims', filename='mysim',
                   save_details=%s)", generate, details), 'job.R')
    writeLines(c('#!/bin/bash', 'module load r', 'Rscript --vanilla job.R'), 'job.slurm')
    'job.slurm'
}

# what the same rows return without a scheduler
expected <- function(rows){
    Design <- expandDesign(createDesign(N=c(10, 20)), 8)
    lapply(rows, \(i) comparable(
        runArraySimulation(Design, replications=30,
                           generate=function(condition, fixed_objects) rnorm(condition$N),
                           analyse=function(condition, dat, fixed_objects) c(mean=mean(dat), u=runif(1)),
                           summarise=function(condition, results, fixed_objects) colMeans(results),
                           iseed=1234, arrayID=i, dirname='expected', filename='mysim',
                           verbose=FALSE)))
}
saved <- function(rows) lapply(rows, \(i) comparable(readRDS(sprintf('sims/mysim-%i.rds', i))))

test_that('the scripts in tests/tests/mpi run as they are', in_shared_dir({
    file.copy(dir(mpi, full.names=TRUE), '.')
    serial <- sbatch('slurm.slurm')
    parallel <- sbatch('slurm_par.slurm')
    expect_equal(finish(serial), c('1'='COMPLETED', '2'='COMPLETED', '3'='COMPLETED'))
    expect_equal(finish(parallel), c('1'='COMPLETED', '2'='COMPLETED', '3'='COMPLETED'))
    expect_match(logs(serial, 2), 'Array Task: 2')
    # 5 CPUs are requested, of which one is left for the main process
    ncores <- min(5, parallel::detectCores()) - 1
    if(ncores > 1)
        expect_match(logs(parallel, 2), paste('SLURM ncores requested:', ncores))
    expect_setequal(dir('serial'), sprintf('mysim-%i.rds', 1:3))
    for(i in 1:3)
        expect_identical(comparable(readRDS(sprintf('serial/mysim-%i.rds', i))),
                         comparable(readRDS(sprintf('parallel/mysim-%i.rds', i))))
}))

test_that('tasks that start together share a directory, and match a local run', in_shared_dir({
    id <- sbatch(c('--array=1-16', write_job()))
    expect_true(all(finish(id) == 'COMPLETED'))
    expect_identical(saved(1:16), expected(1:16))
    res <- SimCollect('sims/')
    expect_equal(res$REPLICATIONS, c(240, 240))
}))

test_that('a task that uses too much memory is killed, and is the only one missing', in_shared_dir({
    job <- write_job('if(condition$N == 20) { x <- numeric(1e8); x[] <- 1; Sys.sleep(5) }
                      rnorm(condition$N)')
    id <- sbatch(c('--array=1,2,9', '--mem=400M', job))
    s <- finish(id)
    expect_equal(s[['1']], 'COMPLETED')
    expect_equal(s[['2']], 'COMPLETED')
    expect_true(s[['9']] %in% c('OUT_OF_MEMORY', 'FAILED', 'CANCELLED'))
    expect_setequal(dir('sims'), c('mysim-1.rds', 'mysim-2.rds'))
}))

slow <- 'Sys.sleep(if(file.exists("fast")) 0 else 5); rnorm(condition$N)'

test_that('a task that ran out of time continues from its checkpoint', in_shared_dir({
    job <- write_job(slow, 'list(checkpoint=5)')
    id <- sbatch(c('--array=1,9', '--time=1', job)) # needs 150 seconds, 1 minute is allowed
    expect_equal(finish(id), c('1'='TIMEOUT', '9'='TIMEOUT'))
    expect_length(dir('sims'), 0L)
    expect_gt(length(dir(pattern='^SIMDESIGN-TEMPROWS')), 0L)
    file.create('fast')
    id <- sbatch(c('--array=1,9', job))
    expect_true(all(finish(id) == 'COMPLETED'))
    expect_identical(saved(c(1L, 9L)), expected(c(1L, 9L)))
    expect_length(dir(pattern='^SIMDESIGN-TEMP'), 0L)
}))

test_that('a requeued task continues from its checkpoint', in_shared_dir({
    job <- write_job(slow, 'list(checkpoint=2)')
    id <- sbatch(c('--array=3', '--requeue', job))
    wait_for(\() length(dir(pattern='^SIMDESIGN-TEMPROWS')) > 0L)
    file.create('fast')
    slurm('scontrol', c('requeue', paste0(id, '_3')))
    expect_equal(finish(id), c('3'='COMPLETED'))
    expect_identical(saved(3L), expected(3L))
}))

test_that('runSimulation() can submit its replications via future.batchtools', in_shared_dir({
    skip_if_not_installed('future.batchtools')
    writeLines(c('#!/bin/bash',
                 '#SBATCH --job-name=<%= job.name %>',
                 '#SBATCH --output=<%= log.file %>',
                 "Rscript -e 'batchtools::doJobCollection(\"<%= uri %>\")'"), 'batchtools.slurm.tmpl')
    run <- function(...)
        runSimulation(createDesign(N=c(10, 20)), replications=20, seed=1:2, verbose=FALSE,
                      generate=function(condition, fixed_objects) rnorm(condition$N),
                      analyse=function(condition, dat, fixed_objects) c(mean=mean(dat)),
                      summarise=function(condition, results, fixed_objects) colMeans(results), ...)
    old <- future::plan(future.batchtools::batchtools_slurm, workers=2,
                        template=normalizePath('batchtools.slurm.tmpl'))
    on.exit(future::plan(old))
    expect_identical(comparable(run(parallel='future')), comparable(run()))
}))
