context('minor-touches')

test_that('RD accepts lists', {
    pop <- matrix(c(2, .5, .5, 1), 2)
    ests <- list(a = pop + .1, b = pop - .2)
    expect_equal(RD(ests, pop), list(a = RD(ests$a, pop), b = RD(ests$b, pop)))
    expect_equal(RD(ests, pop, as.vector = FALSE)$b, (ests$b - pop) %*% solve(pop))

    expect_equal(RD(list(c(2, 6), c(1, 2)), c(1, 4)), list(c(1, .5), c(0, -.5)))
})

test_that('print methods return their input', {
    Design <- createDesign(N = c(10, 20), x = list(1:2, 3))
    capture.output(out <- withVisible(print(Design)))
    expect_identical(out$value, Design)
    expect_false(out$visible)
    capture.output(out <- print(Design, show.IDs = TRUE))
    expect_identical(out, Design)

    res <- runSimulation(Design, replications = 2,
                         generate = function(condition, fixed_objects) rnorm(condition$N),
                         analyse = function(condition, dat, fixed_objects) c(m = mean(dat)),
                         summarise = function(condition, results, fixed_objects) colMeans(results),
                         verbose = FALSE, progress = FALSE)
    capture.output(out <- print(res))
    expect_identical(out, res)

    rm <- RobbinsMonro(function(p) p - 1, p = 0, verbose = FALSE)
    capture.output(out <- print(rm))
    expect_identical(out, rm)
    pba <- PBA(function(x) x - .3, interval = c(0, 1), verbose = FALSE)
    capture.output(out <- print(pba))
    expect_identical(out, pba)
    sfa <- SFA(data.frame(N = 1:20, y = 2 * (1:20) + rep(c(-.1, .1), 10)), y ~ N, family = 'gaussian',
               b = 20, design = data.frame(N = NA))
    capture.output(out <- print(sfa))
    expect_identical(out, sfa)
})

test_that('SimClean restores the working directory', {
    root <- tempfile('clean')
    dir.create(root)
    on.exit(unlink(root, recursive = TRUE))
    file.create(file.path(root, 'SIMDESIGN-TEMPFILE_a.rds'))
    file.create(file.path(root, 'keep.rds'))
    wd <- getwd()
    # invalid file name
    expect_error(SimClean(1, save_details = list(out_rootdir = root)))
    expect_identical(getwd(), wd)
    SimClean(save_details = list(out_rootdir = root))
    expect_identical(getwd(), wd)
    expect_identical(dir(root), 'keep.rds')
})
