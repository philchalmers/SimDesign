context('SimFunctions-from')

# write code to a file, and return the modified version
modify <- function(code, ..., quiet = TRUE){
    file <- tempfile(fileext = '.R')
    writeLines(enc2utf8(code), file, useBytes = TRUE)
    f <- if(quiet) suppressMessages else identity
    new <- tempfile()
    capture.output(f(SimFunctions(new, from = file, openFiles = FALSE, ...)))
    out <- readLines(paste0(new, '.R'), encoding = 'UTF-8')
    expect_equal(readLines(file, encoding = 'UTF-8'), enc2utf8(code))  # original is untouched
    expect_error(parse(text = out), NA)
    # everything in the original is still there, in the same order
    expect_true(is_subsequence(code, out))
    out
}
is_subsequence <- function(x, y){
    x <- utf8ToInt(paste(enc2utf8(x), collapse = '\n'))
    y <- utf8ToInt(paste(enc2utf8(y), collapse = '\n'))
    at <- 1L
    for(char in y) if(at <= length(x) && char == x[at]) at <- at + 1L
    at > length(x)
}
flat <- function(x) gsub('\\s+', ' ', paste(x, collapse = ' '))

script <- c('library(SimDesign)',
            'Design <- createDesign(N = c(10, 20))   # my design',
            '',
            '# normal data',
            'Generate <- function(condition, fixed_objects) {',
            '\tx <- "runSimulation(analyse=Analyse)"; rnorm(condition$N)',
            '}',
            '',
            'Analyse <- function(condition, dat, fixed_objects)',
            '    c(p = t.test(dat)$p.value)  # keep',
            '',
            'Summarise <- function(condition, results, fixed_objects) colMeans(results)',
            '',
            '# Run',
            'res <- runSimulation(Design, 3, Generate, # the data',
            '                     analyse=Analyse, summarise = Summarise, seed = 1:2,',
            '                     verbose = FALSE)')

test_that('templates can be extended', {
    template <- function(...){
        file <- tempfile()
        capture.output(SimFunctions(file, openFiles = FALSE, ...))
        readLines(paste0(file, '.R'))
    }
    out <- modify(template(), nAnalyses = 3, nGenerate = 2)
    expect_match(flat(out), 'generate=list(G2=Generate.G2, G1=Generate), analyse=list(A1=Analyse, A2=Analyse.A2, A3=Analyse.A3), summarise=Summarise)', fixed = TRUE)
    expect_equal(sum(grepl('GenerateIf(TRUE)', out, fixed = TRUE)), 1L)

    out <- modify(template(nAnalyses = 2, comments = TRUE), nAnalyses = 3)
    expect_match(flat(out), 'analyse=list(A1=Analyse.A1, A2=Analyse.A2, A3=Analyse.A3)', fixed = TRUE)
    # can be used on its own output
    again <- modify(out, nAnalyses = 4)
    expect_match(flat(again), 'A3=Analyse.A3, A4=Analyse.A4)', fixed = TRUE)

    out <- modify(template(nGenerate = 0, summarise = FALSE), nGenerate = 1, summarise = TRUE)
    expect_match(flat(out), 'generate=Generate, analyse=Analyse, summarise=Summarise)', fixed = TRUE)
    out <- modify(template(nGenerate = 0), nGenerate = 2)
    expect_match(flat(out), 'generate=list(G1=Generate.G1, G2=Generate.G2)', fixed = TRUE)
    expect_equal(sum(grepl('GenerateIf(TRUE)', out, fixed = TRUE)), 1L)
    out <- modify(template(SimSolve = TRUE, summarise = FALSE), nAnalyses = 2, summarise = TRUE)
    expect_match(flat(out), 'analyse=list(A1=Analyse, A2=Analyse.A2), summarise=Summarise)', fixed = TRUE)
    expect_match(flat(out), 'ret <- EDR(results)', fixed = TRUE)
})

test_that('the modified file runs, and existing functions give the same results', {
    out <- modify(script, nAnalyses = 2, nGenerate = 2)
    expect_match(flat(out), 'list(G2=Generate.G2, G1=Generate), # the data', fixed = TRUE)
    # fill in the new functions
    out <- sub('GenerateIf(TRUE)', 'GenerateIf(condition$N == 20)', out, fixed = TRUE)
    out <- sub('dat <- data.frame()', 'dat <- rep(1:2, 5)', out, fixed = TRUE)
    out <- sub('nc(stat1 = NaN, stat2 = NaN)', 'nc(n = length(dat))', out, fixed = TRUE)
    old <- new.env()
    new <- new.env()
    eval(parse(text = script), old)
    eval(parse(text = out), new)
    expect_equal(as.numeric(new$res$A1.p[1]), as.numeric(old$res$p[1]))
    expect_equal(as.numeric(new$res$A2.n), c(10, 10))
})

test_that('different ways of supplying the functions', {
    # lists defined outside of the call, several calls, and pipes
    code <- c('A <- function(condition, dat, fixed_objects) 1; # one',
              'B <- function(condition, dat, fixed_objects) 2',
              'G <- function(condition, fixed_objects) { GenerateIf(condition$N == 1); 1 }',
              'funs <- list(first = A,  # one',
              '             second = B  # two',
              '             )',
              'Design |> runSimulation(replications = 2, gen = list(G), analyse = funs)',
              'final <- Design |> SimDesign::runSimulation(replications = 100, gen = list(G), analyse = funs)')
    out <- modify(code, nAnalyses = 3, nGenerate = 2)
    expect_equal(sum(grepl('gen = list(G, Generate.G2)', out, fixed = TRUE)), 2L)
    expect_equal(sum(grepl('second = B, A3=Analyse.A3', out, fixed = TRUE)), 1L)
    expect_lt(grep('^Analyse.A3', out), grep('^funs', out))

    # inline functions and names already in use
    code <- c('Analyse.A2 <- 1',
              'res <- runSimulation(Design, 2, analyse = function(condition, dat, fixed_objects) {',
              '   dat', '})')
    out <- modify(code, nAnalyses = 2)
    expect_match(flat(out), 'dat }, A3=Analyse.A3))', fixed = TRUE)

    # accented characters
    code <- sub('my design', 'donn\u00e9es \u00e9l\u00e8ve', script)
    code <- sub('res <- run', '"\u00e9\u00e9"; res <- run', code)
    out <- modify(code, nAnalyses = 2, nGenerate = 2)
    expect_match(flat(out), 'analyse=list(A1=Analyse, A2=Analyse.A2), summarise = Summarise', fixed = TRUE)
    expect_match(flat(out), '3, list(G2=Generate.G2, G1=Generate), #', fixed = TRUE)
})

test_that('files', {
    dir <- tempfile('from')
    dir.create(dir)
    owd <- setwd(dir)
    on.exit(setwd(owd))
    capture.output(SimFunctions('sim', save_structure = 'all', nGenerate = 2, openFiles = FALSE))
    before <- tools::md5sum(dir())
    capture.output(SimFunctions('sim2', from = 'sim', nAnalyses = 2, nGenerate = 3, openFiles = FALSE)) |>
        suppressMessages()
    expect_equal(tools::md5sum(names(before)), before)
    expect_equal(setdiff(dir(), names(before)), 'sim2.R')
    out <- readLines('sim2.R')
    expect_true('source("sim-analyse.R")' %in% out)
    # Generate.G2 has no GenerateIf(), hence later functions would never be reached
    expect_match(flat(out), 'list(G1=Generate.G1, G3=Generate.G3, G2=Generate.G2)', fixed = TRUE)
    expect_error(SimFunctions('sim2', from = 'sim.R', nAnalyses = 2, openFiles = FALSE), 'already exists')
    dir.create('sub')
    capture.output(SimFunctions('new', from = 'sim.R', dir = 'sub', nAnalyses = 2, openFiles = FALSE)) |>
        suppressMessages()
    expect_true(file.exists('sub/new.R'))
    expect_error(SimFunctions(from = 'sim-analyse.R', nAnalyses = 2), 'No runSimulation')
})

test_that('console output and file encoding', {
    file <- tempfile(fileext = '.R')
    writeLines(script, file)
    out <- capture.output(suppressMessages(SimFunctions(from = file, nAnalyses = 2)))
    expect_true(is_subsequence(script, out))
    expect_match(flat(out), 'list(A1=Analyse, A2=Analyse.A2)', fixed = TRUE)

    latin1 <- iconv(sub('my design', 'donn\u00e9es', script), 'UTF-8', 'latin1')
    writeLines(latin1, file, useBytes = TRUE)
    new <- tempfile()
    capture.output(SimFunctions(new, from = file, nGenerate = 2, openFiles = FALSE))
    out <- readLines(paste0(new, '.R'), encoding = 'latin1')
    expect_true(is_subsequence(latin1, out))
})

test_that('informative messages', {
    expect_message(modify(script, nAnalyses = 2, quiet = FALSE), 'A1.', fixed = TRUE)
    expect_silent(modify(script, nGenerate = 2, quiet = FALSE))
    expect_error(modify(script), 'Nothing to add')
    expect_error(modify(script, nAnalyses = 1), 'Nothing to add')
    expect_error(modify(script, nGenerate = 0), 'not removed')
    expect_error(modify(script, summarise = FALSE), 'not removed')
    expect_error(modify(script, nAnalyses = 2, save_structure = 'all'), 'save_structure')
    expect_error(modify(c(script, 'x <- ('), nAnalyses = 2), 'could not be read')
    expect_error(SimFunctions(from = tempfile(), nAnalyses = 2), 'does not exist')
    expect_error(modify(sub('analyse=Analyse', 'analyse=make_list()', script), nAnalyses = 2),
                 'make_list')
    two <- c(script, 'runSimulation(Design, 3, Generate, analyse=Other)')
    expect_error(modify(two, nAnalyses = 2), 'different analyse')
    # only matters for the functions that change
    expect_error(modify(two, nGenerate = 2), NA)
})
