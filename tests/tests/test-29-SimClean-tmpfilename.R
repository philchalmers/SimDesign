library(testthat)
library(SimDesign)

test_that('SimClean() removes a temporary file with a custom name', {
    dir <- tempfile('simclean')
    dir.create(dir)
    on.exit(unlink(dir, recursive = TRUE))

    # an interrupted simulation leaves its temporary files behind
    Design <- createDesign(N = c(10, 20))
    generate <- function(condition, fixed_objects) rnorm(condition$N)
    analyse <- function(condition, dat, fixed_objects){
        if(condition$N == 20) stop('interrupted')
        c(mean=mean(dat))
    }
    summarise <- function(condition, results, fixed_objects) colMeans(results)
    details <- list(out_rootdir = dir, tmpfilename = 'mytemp')
    expect_error(runSimulation(Design, replications = 5, generate = generate,
                               analyse = analyse, summarise = summarise, save = TRUE,
                               save_details = details, max_errors = 2, verbose = FALSE,
                               control = list(stop_on_fatal = TRUE)))
    expect_true(all(c('mytemp', 'mytemp-row-1') %in% dir(dir)))

    # names used by checkpoints and array jobs, and files that only look similar
    temps <- c('mytemp-row-2-reps-1-50', 'mytemp-array3-row3', 'mytemp-array3-row3-row-1')
    others <- c('mytemp.rds', 'mytemp-row-notes.txt', 'mytemp2', 'my')
    file.create(file.path(dir, c(temps, others)))

    # kept unless temporary files are to be removed
    before <- dir(dir)
    SimClean(temp = FALSE, save_details = details)
    expect_setequal(dir(dir), before)

    wd <- getwd()
    expect_no_warning(SimClean(save_details = details))
    expect_setequal(dir(dir), others)
    expect_identical(getwd(), wd)

    # nothing left to remove
    expect_no_warning(SimClean(save_details = details))
})
