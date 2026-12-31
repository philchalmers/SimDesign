context('slurm environment')

# Slurm only communicates with R through environment variables, which are imitated here.
# For tests with an actual scheduler see dev/slurm

hpc_vars <- grep('^(SLURM_|PBS_|LSF_|SGE_|LSB_JOBID$|ENVIRONMENT$)', names(Sys.getenv()), value=TRUE)
outside <- setNames(rep(NA_character_, length(hpc_vars)), hpc_vars)
with_job <- function(vars, code) withr::with_envvar(c(outside, vars), code)
task <- function(id, ...) c(SLURM_JOB_ID='812', SLURM_ARRAY_JOB_ID='810',
                            SLURM_ARRAY_TASK_ID=as.character(id), ...)

Design <- createDesign(N=c(10, 20, 30))
run <- function(...)
    runArraySimulation(Design, replications=5, iseed=1234, filename='mysim', ...,
                       generate=function(condition, fixed_objects) rnorm(condition$N),
                       analyse=function(condition, dat, fixed_objects) c(mean=mean(dat)),
                       summarise=function(condition, results, fixed_objects) colMeans(results))

test_that('getArrayID() reads the task ID', {
    expect_identical(with_job(task(7), getArrayID()), 7L)
    expect_identical(with_job(task(7), getArrayID(ID.shift=1000L)), 1007L)
    expect_warning(id <- with_job(c(SLURM_JOB_ID='812'), getArrayID()), 'array ID is missing')
    expect_true(is.na(id))
})

test_that('schedulers are detected', {
    expect_false(with_job(NULL, SimDesign:::on_HPC.cluster()))
    expect_true(with_job(task(1), SimDesign:::on_HPC.cluster()))
    expect_true(with_job(c(PBS_JOBID='1'), SimDesign:::on_HPC.cluster()))
    expect_true(with_job(c(LSB_JOBID='1'), SimDesign:::on_HPC.cluster()))
})

test_that('a job evaluates the row of its task, and reports the resources', {
    withr::local_dir(withr::local_tempdir())
    out <- capture.output(with_job(task(2, SLURM_CPUS_PER_TASK='3', SLURM_MEM_PER_NODE='4096'), run()))
    expect_equal(dir(), 'mysim-2.rds')
    expect_equal(readRDS('mysim-2.rds')$N, 20)
    expect_true(any(grepl('SLURM_JOB_ID: 812 (Array Task: 2)', out, fixed=TRUE)))
    expect_true(any(grepl('SLURM_CPUS_PER_TASK: 3', out)))
    expect_true(any(grepl('SLURM_MEM_PER_NODE: 4096', out)))
    # without a task ID nothing is evaluated
    expect_error(suppressWarnings(with_job(c(SLURM_JOB_ID='812'), run())), 'arrayID')
    expect_equal(dir(), 'mysim-2.rds')
})

test_that('no more cores are used than Slurm allocated', {
    skip_if_not_installed('SimDesign')
    # in a new session, as parallelly remembers the first value of SLURM_CPUS_PER_TASK
    ncores <- function(cpus)
        with_job(task(1, SLURM_CPUS_PER_TASK=cpus, R_LIBS=paste(.libPaths(), collapse=.Platform$path.sep)),
                 system2(file.path(R.home('bin'), 'Rscript'), stdout=TRUE, stderr=FALSE,
                         c('-e', shQuote('cat(eval(formals(SimDesign::runArraySimulation)$ncores))'))))
    # one is left for the main process
    expect_equal(ncores('2'), '1')
    skip_if(parallel::detectCores() < 4)
    expect_equal(ncores('3'), '2')
})
