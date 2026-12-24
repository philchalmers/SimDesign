context('array-progress')

test_that('runArraySimulation() hides the progress bar by default', {

    Design <- createDesign(N = c(10, 20))
    Generate <- function(condition, fixed_objects) rnorm(condition$N)
    Analyse <- function(condition, dat, fixed_objects) c(mean = mean(dat))
    Summarise <- function(condition, results, fixed_objects) colMeans(results)

    owd <- setwd(tempdir())
    on.exit(setwd(owd), add = TRUE)

    # text printed by an array job, including the pbapply progress bar
    job_output <- function(...){
        out <- capture.output(
            res <- runArraySimulation(design = Design, replications = 10,
                                      generate = Generate, analyse = Analyse,
                                      summarise = Summarise, iseed = 1276149341,
                                      arrayID = 1L, filename = 'arrayprogress',
                                      verbose = TRUE, ...))
        unlink(dir(pattern = '^arrayprogress'))
        paste0(out, collapse = '\n')
    }

    bar <- '\\|=+'
    expect_true(grepl(bar, job_output(progress = TRUE)))
    expect_false(grepl(bar, job_output()))
    expect_false(formals(runArraySimulation)$progress)

})
