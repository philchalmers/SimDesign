context('objects-and-templates')

pdf(NULL)
withr::defer(dev.off(), teardown_env())

Generate <- function(condition, fixed_objects) rnorm(condition$N, condition$d)
Analyse <- function(condition, dat, fixed_objects) c(p = t.test(dat)$p.value)
Summarise <- function(condition, results, fixed_objects) EDR(results)

test_that('rbind for SimDesign objects', {
    Design <- createDesign(N = c(10, 20, 30), d = .5)
    run <- function(design, seed)
        runSimulation(design, replications = 5, generate = Generate, analyse = Analyse,
                      summarise = Summarise, seed = seed, verbose = FALSE, progress = FALSE, save = FALSE)
    all_rows <- run(Design, 1:3)
    first <- run(Design[1:2, ], 1:2)
    last <- run(Design[3, ], 3)
    out <- rbind(first, last)
    expect_s3_class(out, 'SimDesign')
    pick <- c('N', 'd', 'p', 'REPLICATIONS', 'SEED')
    expect_equal(as.data.frame(out)[pick], as.data.frame(all_rows)[pick])
    expect_equal(SimExtract(out, 'design')$N, c(10, 20, 30))
    expect_equal(summary(out)$number_of_conditions, 3)
    expect_error(rbind(first, data.frame(N = 1)))
})

test_that('print and plot methods for root solvers', {
    set.seed(1)
    # conditions with an integer root, and with a numeric root
    solved <- SimSolve(createDesign(N = NA, d = c(.5, .8)), b = .8, interval = c(10, 100),
                       generate = Generate, analyse = Analyse, summarise = Summarise,
                       maxiter = 40, verbose = FALSE, save = FALSE)
    expect_named(summary(solved), c('condition_1', 'condition_2'))
    # power.t.test(power = .8, delta = .5, type = 'one.sample') is 33.4, and 14.3 for .8
    expect_true(all(abs(solved$N - c(33.4, 14.3)) < c(12, 6)))
    tab <- summary(solved, tab.only = TRUE, reps.cutoff = 0)
    expect_length(tab, 2L)
    expect_true(all(c('y', 'x', 'reps') %in% colnames(tab[[1]])))
    expect_output(print(summary(solved)[[1]]), 'root')
    expect_silent(plot(solved))
    expect_silent(plot(solved, 2, type = 'history'))
    expect_null(suppressWarnings(plot(solved, 1, type = 'density')))
    expect_null(plot(solved, 2, type = 'iterations'))

    f <- function(x) x - .3
    pba <- PBA(f, interval = c(0, 1), verbose = FALSE)
    expect_equal(pba$root, .3, tolerance = .05)
    expect_output(print(pba), 'iterations')
    expect_silent(plot(pba))
    expect_silent(plot(pba, type = 'history'))
    expect_true(PBA(f, interval = c(0, 1), check.interval.only = TRUE, verbose = FALSE))

    rm <- RobbinsMonro(f, p = 0, verbose = FALSE)
    expect_equal(as.numeric(rm$root), .3, tolerance = .05)
    expect_output(print(rm), '0.')
    expect_silent(plot(rm))
    expect_silent(plot(rm, Polyak_Juditsky = TRUE))
})

test_that('print for designs', {
    Design <- createDesign(N = c(10, 20), x = list(1:2, 3))
    expect_output(print(Design), 'A tibble: 4')
    expect_output(print(Design, show.IDs = TRUE), 'Design.ID')
    expect_output(print(Design, list2char = FALSE), 'list')
})

test_that('SimFunctions writes templates that can be parsed', {
    owd <- setwd(tempfile('templates') |> (\(d){ dir.create(d); d })())
    on.exit(setwd(owd))

    # to the console
    objects <- function(...){
        env <- new.env()
        code <- parse(text = capture.output(SimFunctions(...)))
        # only define the functions, without running the simulation
        for(e in code[grepl('function', sapply(code, \(x) deparse(x)[1]))]) eval(e, env)
        ls(env)
    }
    expect_equal(objects(), c('Analyse', 'Generate', 'Summarise'))
    expect_equal(objects(comments = TRUE, summarise = FALSE), c('Analyse', 'Generate'))
    expect_equal(objects(nAnalyses = 2, nGenerate = 2),
                 c('Analyse.A1', 'Analyse.A2', 'Generate.G1', 'Generate.G2', 'Summarise'))
    expect_equal(objects(nGenerate = 0), c('Analyse', 'Summarise'))
    expect_output(SimFunctions(SimSolve = TRUE), 'SimSolve(design=Design', fixed = TRUE)

    # to files
    capture.output({
        SimFunctions('one', openFiles = FALSE)
        SimFunctions('two', save_structure = 'double', extra_file = TRUE, openFiles = FALSE)
        SimFunctions('all', save_structure = 'all', openFiles = FALSE)
    })
    expect_setequal(dir(), c('one.R', 'two.R', 'two-functions.R', 'two-extras.R', 'all.R',
                             'all-generate.R', 'all-analyse.R', 'all-summarise.R'))
    for(file in dir()) expect_error(parse(file), NA)
    expect_equal(sink.number(), 0L)
    expect_error(SimFunctions('one', openFiles = FALSE), 'already exists')
    expect_error(SimFunctions(save_structure = 'other'), 'invalid')
})

test_that('SimShiny writes an application that can be parsed', {
    file <- tempfile(fileext = '.R')
    # functions as defined in a script, as others print their environment too
    environment(Generate) <- environment(Analyse) <- environment(Summarise) <- globalenv()
    capture.output(SimShiny(filename = file, design = data.frame(N = c(10, 20), group = c('a', 'b')),
                            generate = Generate, analyse = Analyse, summarise = Summarise))
    expect_equal(sink.number(), 0L)
    expect_error(parse(file), NA)
    code <- paste(readLines(file), collapse = '\n')
    expect_match(code, 'choices = c(10,20)', fixed = TRUE)
    expect_match(code, 'choices = c("a","b")', fixed = TRUE)
    expect_match(code, 'shinyApp(ui=ui, server=server)', fixed = TRUE)
})
