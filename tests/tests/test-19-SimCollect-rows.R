context('SimCollect rows')

# Files with more than one design row, and with different sets of loaded packages

test_that('SimCollect pools replications by design row', {

    library(SimDesign)
    owd <- setwd(tempfile('collect') |> (\(d){ dir.create(d); d })())
    on.exit(setwd(owd))

    Design <- createDesign(N = 10, mu = c(0, 100, 200, 300))
    Generate <- function(condition, fixed_objects) rnorm(condition$N, condition$mu)
    Analyse <- function(condition, dat, fixed_objects) c(m = mean(dat))
    Summarise <- function(condition, results, fixed_objects)
        c(mean = mean(results$m), row_mu = condition$mu, n = nrow(results))
    run <- function(design, replications, filename, analyse = Analyse, summarise = Summarise)
        runSimulation(design, replications = replications, generate = Generate,
                      analyse = analyse, summarise = summarise, filename = filename,
                      verbose = FALSE, progress = FALSE)
    by_mu <- function(x) unname(as.vector(tapply(SimResults(x)$m, SimResults(x)$mu, mean)))

    # same design, different replications
    r1 <- run(Design, 20, 'a1')
    r2 <- run(Design, 60, 'a2')
    out <- SimCollect(files = c('a1.rds', 'a2.rds'))
    expect_equal(out$REPLICATIONS, rep(80, 4))
    expect_equal(out$n, rep(80, 4))
    expect_equal(out$mean, (r1$mean * 20 + r2$mean * 60) / 80)
    expect_equal(out$mean, by_mu(out))
    expect_equal(nrow(SimResults(out)), 320L)

    # collecting collected files, including those whose results are not in design order
    run(Design, 40, 'a3')
    run(Design, 40, 'a4')
    saveRDS(SimCollect(files = c('a3.rds', 'a4.rds')), 'c2.rds')
    saveRDS(out, 'c1.rds')
    old <- out
    attr(old, 'extra_info')$stored_results <- rbind(SimResults(r1), SimResults(r2))
    saveRDS(old, 'c1-old.rds')
    new <- SimCollect(files = c('c1.rds', 'c2.rds'))
    expect_equal(new$mean, by_mu(new))
    expect_equal(new$mean, SimCollect(files = c('c1-old.rds', 'c2.rds'))$mean)

    # different rows of the same design
    b1 <- run(Design[1:2, ], 20, 'b1')
    b2 <- run(Design[3:4, ], 20, 'b2')
    b3 <- run(Design[3:4, ], 20, 'b3')
    out <- SimCollect(files = c('b2.rds', 'b1.rds'))
    expect_equal(out$row_mu, c(0, 100, 200, 300))
    expect_equal(out$mean, c(b1$mean, b2$mean))
    out <- SimCollect(files = c('b2.rds', 'b3.rds'))
    expect_equal(out$mean, (b2$mean + b3$mean) / 2)
    run(Design[2:3, ], 20, 'b4')
    # partial overlap (mu = 100 is in both files)
    b4 <- readRDS('b4.rds')
    out <- suppressWarnings(SimCollect(files = c('b1.rds', 'b4.rds')))
    expect_equal(out$row_mu, c(0, 100, 200))
    expect_equal(out$REPLICATIONS, c(20, 40, 20))
    expect_equal(out$mean, c(b1$mean[1], (b1$mean[2] + b4$mean[1]) / 2, b4$mean[2]))
    expect_equal(out$mean, by_mu(out))

    # lists returned by Summarise() and Analyse()
    Summarise_list <- function(condition, results, fixed_objects)
        list(mean = mean(results$m), n = nrow(results))
    for(i in 1:2) run(Design, 20, paste0('d', i), summarise = Summarise_list)
    out <- SimCollect(files = c('d1.rds', 'd2.rds'))
    expect_equal(sapply(out$SUMMARISE, \(x) x$n), rep(40, 4))
    expect_equal(sapply(out$SUMMARISE, \(x) x$mean), by_mu(out))

    Analyse_list <- function(condition, dat, fixed_objects) list(m = mean(dat), x = dat[1:2])
    Summarise_from_list <- function(condition, results, fixed_objects)
        c(mean = mean(sapply(results, \(x) x$m)), n = length(results))
    e <- lapply(1:2, \(i) run(Design, 20, paste0('e', i), analyse = Analyse_list,
                              summarise = Summarise_from_list))
    out <- SimCollect(files = c('e1.rds', 'e2.rds'))
    expect_equal(out$n, rep(40, 4))
    expect_equal(out$mean, (e[[1]]$mean + e[[2]]$mean) / 2)
    expect_equal(unname(lengths(SimResults(out))), rep(40, 4))
})

test_that('SimCollect compares versions of the packages that files share', {

    library(SimDesign)
    owd <- setwd(tempfile('collect') |> (\(d){ dir.create(d); d })())
    on.exit(setwd(owd))

    res <- runSimulation(createDesign(N = c(10, 20)), replications = 5,
                         generate = function(condition, fixed_objects) rnorm(condition$N),
                         analyse = function(condition, dat, fixed_objects) c(m = mean(dat)),
                         summarise = function(condition, results, fixed_objects) colMeans(results),
                         verbose = FALSE, progress = FALSE)
    saveRDS(res, 'f1.rds')
    packages <- attr(res, 'extra_info')$sessionInfo[[2]]

    # fewer packages were loaded (and other seeds, as the files would otherwise be duplicates)
    attr(res, 'extra_info')$seeds <- 1:2
    attr(res, 'extra_info')$sessionInfo[[2]] <- packages[-c(1, 3), ]
    saveRDS(res, 'f2.rds')
    expect_silent(SimCollect(files = c('f1.rds', 'f2.rds')))
    expect_silent(SimCollect(files = c('f2.rds', 'f1.rds')))

    # one shared package has another version
    attr(res, 'extra_info')$seeds <- 3:4
    changed <- packages[-1, ]
    changed$ondiskversion[2] <- '0.0.1'
    attr(res, 'extra_info')$sessionInfo[[2]] <- changed
    saveRDS(res, 'f3.rds')
    printed <- capture.output(
        expect_warning(SimCollect(files = c('f1.rds', 'f3.rds')), 'versions mismatched'))
    expect_true(any(grepl(changed$package[2], printed, fixed = TRUE)))
    expect_true(any(grepl('1 x 5|1 × 5', printed)))
})

test_that('SimCollect stops for different designs unless forced', {

    library(SimDesign)
    owd <- setwd(tempfile('collect') |> (\(d){ dir.create(d); d })())
    on.exit(setwd(owd))

    Generate <- function(condition, fixed_objects) rnorm(5, condition$mu)
    Analyse <- function(condition, dat, fixed_objects) {
        if(condition$mu == 100 && runif(1) < .3) stop('failed')
        c(m = mean(dat))
    }
    Summarise <- function(condition, results, fixed_objects)
        c(mean = mean(results$m), row_mu = condition$mu, n = nrow(results))
    run <- function(design, filename, ...)
        runSimulation(design, replications = 20, generate = Generate, analyse = Analyse,
                      summarise = Summarise, filename = filename, verbose = FALSE,
                      progress = FALSE, ...)
    Design <- createDesign(mu = c(0, 100))
    r1 <- run(Design, 'a1', seed = 1:2)
    r2 <- run(Design, 'a2', seed = 3:4)
    new <- run(createDesign(mu = 200), 'new', seed = 5)          # one new condition
    part <- run(createDesign(mu = c(100, 300)), 'part', seed = 6:7)  # one old, one new

    expect_error(SimCollect(files = c('a1.rds', 'new.rds')), 'different designs')
    expect_error(SimCollect(files = c('a1.rds', 'a2.rds', 'part.rds')), 'part.rds')
    expect_error(SimCollect(files = c('a1.rds', 'new.rds'), check.only = TRUE), 'different designs')

    out <- SimCollect(files = c('a1.rds', 'new.rds'), force = TRUE)
    expect_equal(out$mu, c(0, 100, 200))
    expect_equal(out$row_mu, out$mu)
    expect_equal(out$mean, c(r1$mean, new$mean))
    expect_equal(nrow(SimResults(out)), 60L)

    out <- suppressWarnings(SimCollect(files = c('a1.rds', 'a2.rds', 'part.rds', 'new.rds'),
                                       force = TRUE))
    expect_equal(out$mu, c(0, 100, 300, 200))
    expect_equal(out$row_mu, out$mu)
    expect_equal(out$REPLICATIONS, c(40, 60, 20, 20))
    expect_equal(out$n, out$REPLICATIONS)
    expect_equal(out$mean[2], mean(c(r1$mean[2], r2$mean[2], part$mean[1])))
    expect_equal(out$ERRORS[2], r1$ERRORS[2] + r2$ERRORS[2] + part$ERRORS[1])
    expect_equal(as.numeric(SimExtract(out, 'errors', append = FALSE)[[1]][2]), out$ERRORS[2])

    # the collected object can be collected again, where the copy is not counted
    saveRDS(out, 'c.rds')
    again <- suppressWarnings(SimCollect(files = c('c.rds', 'c.rds')))
    expect_equal(again$mean, out$mean)
    expect_equal(again$REPLICATIONS, out$REPLICATIONS)

    # only some of the files contain errors, one row per file as in array jobs
    e1 <- run(Design[1, ], 'e1', seed = 1)
    e2 <- run(Design[2, ], 'e2', seed = 2)
    expect_false('ERRORS' %in% colnames(e1))
    out <- SimCollect(files = c('e1.rds', 'e2.rds'))
    expect_equal(out$ERRORS, c(NA, e2$ERRORS))
    expect_equal(ncol(SimExtract(out, 'error_seeds')), e2$ERRORS)

    # force does not change the results when the designs are the same
    expect_equal(SimCollect(files = c('a1.rds', 'a2.rds'), force = TRUE)$mean,
                 SimCollect(files = c('a1.rds', 'a2.rds'))$mean)

    # rows of the same design are not different designs
    sub <- run(Design[2, ], 'sub', seed = 8)
    out <- suppressWarnings(SimCollect(files = c('a1.rds', 'sub.rds')))
    expect_equal(out$REPLICATIONS, c(20, 40))

    # designs with other variables cannot be collected
    run(createDesign(mu = 1, other = 1), 'other')
    expect_error(SimCollect(files = c('a1.rds', 'other.rds'), force = TRUE), 'same variables')

    # list columns in the design
    D1 <- createDesign(mu = 1, x = list(a = 1:3, b = 4:5))
    D2 <- createDesign(mu = 1, x = list(a = 1:3, b = 4:6))
    for(i in 1:2) run(D1, paste0('l', i))
    run(D2, 'l3')
    expect_equal(SimCollect(files = c('l1.rds', 'l2.rds'))$REPLICATIONS, c(40, 40))
    expect_error(SimCollect(files = c('l1.rds', 'l3.rds')), 'different designs')
    expect_equal(suppressWarnings(SimCollect(files = c('l1.rds', 'l3.rds'), force = TRUE))$REPLICATIONS,
                 c(40, 20, 20))
})
