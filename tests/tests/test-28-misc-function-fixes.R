context('misc-function-fixes')

Generate <- function(condition, fixed_objects) rnorm(10, condition$N)
Analyse <- function(condition, dat, fixed_objects){
    if(runif(1) < .5) stop(if(condition$N >= 10) 'large N' else paste0('failed ', condition$N))
    if(runif(1) < .5) warning('careful')
    c(m = mean(dat))
}
Summarise <- function(condition, results, fixed_objects) c(mean = mean(results[, 'm']))
run <- function(design, seed, replications = 5, ...)
    runSimulation(design, replications = replications, generate = Generate, analyse = Analyse,
                  summarise = Summarise, seed = seed, max_errors = Inf, verbose = FALSE,
                  progress = FALSE, save = FALSE, ...)

test_that('rbind keeps the information of every object', {
    Design <- createDesign(N = 1:4)
    control <- list(store_warning_seeds = TRUE)
    full <- run(Design, 1:4, control = control)
    parts <- list(run(Design[1:2, ], 1:2, control = control), run(Design[3, ], 3, control = control),
                  run(Design[4, ], 4, control = control))
    out <- do.call(rbind, parts)

    expect_equal(SimResults(out), SimResults(full))
    for(what in c('errors', 'warnings')){
        x <- SimExtract(out, what, fuzzy = FALSE)
        expect_equal(x, SimExtract(full, what, fuzzy = FALSE)[names(x)])
    }
    for(what in c('error_seeds', 'warning_seeds', 'seeds', 'Design.ID', 'prepare_seeds'))
        expect_equal(SimExtract(out, what), SimExtract(full, what))
    expect_equal(SimErrors(out, seeds = TRUE, fuzzy = FALSE), SimErrors(full, seeds = TRUE, fuzzy = FALSE))
    expect_equal(rowSums(SimExtract(out, 'errors', fuzzy = FALSE)[-1], na.rm = TRUE), out$ERRORS)

    expect_equal(SimResults(rbind(parts[[1]])), SimResults(parts[[1]]))
    # results that are only stored in some of the objects
    without <- parts[[2]]
    attr(without, 'extra_info')$stored_results <- NULL
    expect_warning(out <- rbind(parts[[1]], without), 'dropped')
    expect_error(SimResults(out), 'save_results')

    # results stored as lists, and designs created separately
    run_list <- function(N) runSimulation(createDesign(N = N), replications = 2, generate = Generate,
        analyse = function(condition, dat, fixed_objects) list(x = 1:condition$N, y = 'a'),
        summarise = function(condition, results, fixed_objects) c(n = length(results)),
        verbose = FALSE, progress = FALSE, save = FALSE)
    out <- rbind(run_list(1:2), run_list(3))
    expect_equal(unname(sapply(SimResults(out), \(x) length(x[[1]]$x))), 1:3)
    expect_equal(SimExtract(out, 'Design.ID'), 1:3)
})

test_that('SimErrors returns the seeds of the matching rows only', {
    res <- run(createDesign(N = 1:12), 1:12)
    seeds <- SimErrors(res, seeds = TRUE, subset = FALSE, fuzzy = FALSE)$SEEDS
    expect_equal(sapply(seeds, \(x) sum(vapply(x, ncol, 1L))), res$ERRORS)
    expect_equal(length(seeds[[1]]), 1L)
    expect_match(names(seeds[[1]]), 'failed')
})

test_that('bootPredict passes the same results to summarise as runSimulation', {
    boot <- function(analyse, summarise) bootPredict(createDesign(N = 5, z = 3), generate = Generate,
        analyse = analyse, summarise = summarise, Rstar = c(50, 100), boot_draws = 100,
        verbose = FALSE, progress = FALSE)
    set.seed(1)
    out <- boot(function(condition, dat, fixed_objects) c(m = mean(dat), v = var(dat)),
                function(condition, results, fixed_objects){
                    stopifnot(identical(colnames(results), c('m', 'v')))
                    c(mean = mean(results[, 'm']))
                })
    expect_named(out, 'mean')
    expect_equal(unname(coef(out$mean)), 1 / sqrt(10), tolerance = .3)

    # lists
    out <- boot(function(condition, dat, fixed_objects) list(m = mean(dat), dat = dat),
                function(condition, results, fixed_objects) c(mean = mean(sapply(results, `[[`, 'm'))))
    expect_equal(unname(coef(out$mean)), 1 / sqrt(10), tolerance = .3)
})

test_that('manageMessages with several patterns, and without a result', {
    chatty <- function(ret = 1){
        message('first')
        cat('output\n')
        message('second')
        ret
    }
    raised <- function(...){
        msgs <- character()
        withCallingHandlers(ret <- manageMessages(...), warning = function(w){
            msgs <<- c(msgs, trimws(conditionMessage(w)))
            invokeRestart('muffleWarning')
        })
        expect_equal(ret, 1)
        msgs
    }
    expect_equal(raised(chatty(), message2warning = c('first', 'second')), c('first', 'second'))
    expect_equal(raised(chatty(), message2warning = c('first', 'not raised')), 'first')
    expect_equal(raised(chatty(), message2warning = c('first|second', 'first')), c('first', 'second'))
    expect_length(raised(chatty(), message2error = c('not raised', 'neither')), 0L)
    expect_error(manageMessages(chatty(), message2error = c('not raised', 'second')), 'second')

    expect_null(manageMessages(chatty(NULL)))
    expect_message(manageMessages(chatty(NULL), allow = 'first'), 'first')
})

test_that('SimSolve plots for a single design row', {
    pdf(NULL)
    on.exit(dev.off())
    set.seed(1)
    solve <- function(design, interval, ...) SimSolve(design, b = .8, interval = interval,
        generate = function(condition, fixed_objects) rnorm(condition$N, condition$d),
        analyse = function(condition, dat, fixed_objects) c(p = t.test(dat)$p.value),
        summarise = function(condition, results, fixed_objects) EDR(results),
        maxiter = 40, verbose = FALSE, save = FALSE, ...)
    solved <- list(solve(createDesign(N = NA, d = .5), c(10, 100)),
                   solve(createDesign(N = 50, d = NA), c(.1, 1), integer = FALSE))
    for(x in solved){
        expect_null(suppressWarnings(plot(x, type = 'density')))
        expect_null(plot(x, type = 'iterations'))
    }
})

test_that('SimShiny supports designs from createDesign', {
    # functions defined elsewhere also print their environment
    f <- local(function(condition, fixed_objects) 1)
    code <- capture.output(SimShiny(design = createDesign(N = c(10, 20), group = c('a', 'b')),
                                    generate = f, analyse = Analyse))
    expect_error(parse(text = code), NA)
    expect_true(any(grepl('choices = c(10,20)', code, fixed = TRUE)))
    expect_true(any(grepl('choices = c("a","b")', code, fixed = TRUE)))
})

test_that('printing of designs and data.frames', {
    Design <- createDesign(N = 10, x = list(1:2, c(3.5, 1)))
    out <- capture.output(print(Design))
    expect_true(any(grepl('[3.5, 1]', out, fixed = TRUE)))
    expect_true(any(grepl('<lst>', out, fixed = TRUE)))
    expect_false(any(grepl('3.5', capture.output(print(Design, list2char = FALSE)), fixed = TRUE)))
    # only for vectors
    expect_output(print(createDesign(N = 1, x = list(1:2, diag(2)))), 'dbl [2 x 2]', fixed = TRUE)
    expect_type(Design$x, 'list')

    data(BF_sim, package = 'SimDesign')
    expect_output(print(head(BF_sim)), 'alpha.05.F')
    expect_output(print(createDesign(N = 1:2, tibble = FALSE)), 'N')
})

test_that('Attach omits several variables', {
    f <- function(){
        Attach(list(a = 1, b = 2, c = 3), data.frame(d = 4), omit = c('a', 'b'))
        ls()
    }
    expect_equal(f(), c('c', 'd'))
})

test_that('quiet keeps the messages of functions that return NULL', {
    f <- function(){
        message('a message')
        cat('output\n')
        NULL
    }
    out <- quiet(f(), keep = TRUE)
    expect_type(out, 'list')
    expect_length(out, 0L)
    expect_match(attr(out, 'quiet.messages'), 'a message', all = FALSE)
    expect_match(attr(out, 'quiet.messages'), 'output', all = FALSE)
    expect_null(quiet(f()))
})
