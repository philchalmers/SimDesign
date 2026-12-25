context('resume-design-length')

# resuming stopped with "non-character object(s)" when the design had fewer or more rows than
# the interrupted simulation

Design <- createDesign(N=c(10, 20, 30, 40))
Generate <- function(condition, fixed_objects) rnorm(condition$N)
Analyse <- function(condition, dat, fixed_objects) c(mean=mean(dat))
Summarise <- function(condition, results, fixed_objects) c(mean=mean(results$mean))

run <- function(design, analyse=Analyse, ...)
    runSimulation(design, replications=5, Generate, analyse, Summarise, seed=1:nrow(design),
                  verbose=FALSE, progress=FALSE, ...)

# stops in the third row, so that two rows are in the temporary file
interrupt <- function(design)
    expect_error(run(design, analyse=function(condition, dat, fixed_objects){
        if(condition$N == 30) stop('interrupted')
        Analyse(condition, dat, fixed_objects)
    }, control=list(stop_on_fatal=TRUE)), 'interrupted')

test_that('a simulation resumes with fewer or more design rows', {
    dir <- tempfile('resume'); dir.create(dir)
    old <- setwd(dir)
    on.exit({setwd(old); unlink(dir, recursive=TRUE)})
    full <- run(Design, save=FALSE)
    expect_length(dir(), 0)

    # the last row is evaluated again when the others are complete
    for(rows in list(1:2, 1:3, 1)){
        interrupt(Design)
        expect_true(any(grepl('SIMDESIGN-TEMPFILE', dir())))
        sim <- run(Design[rows, ])
        expect_equal(sim$N, Design$N[rows])
        expect_equal(sim$mean, full$mean[rows], tolerance=0)
        expect_equal(nrow(SimResults(sim)), 5 * length(rows))
        expect_length(dir(), 0)
    }

    # more rows
    interrupt(Design[1:3, ])
    sim <- run(Design)
    expect_equal(sim$mean, full$mean, tolerance=0)
    expect_equal(nrow(SimResults(sim)), 20)
    expect_length(dir(), 0)
})
