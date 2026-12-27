library(testthat)
library(SimDesign)

test_that('quiet() captures messages and output', {
    chatty <- function(x, warn = FALSE){
        message('first message')
        cat('printed line\n')
        message('second message')
        cat('no line break')
        if(warn) warning('a warning')
        x
    }
    expect_silent(out <- quiet(chatty(1:3)))
    expect_identical(out, 1:3)
    out <- quiet(chatty(1:3), keep = TRUE)
    expect_identical(attr(out, 'quiet.messages'),
                     c(message.1 = 'first message\n', message.2 = 'second message\n',
                       cat.1 = 'printed line', cat.2 = 'no line break'))
    # output is only shown when it is not captured
    expect_output(out <- quiet(chatty(1), cat = FALSE), 'printed line')
    expect_identical(out, 1)
    # nothing to capture
    expect_length(attr(quiet(1, keep = TRUE), 'quiet.messages'), 0L)
    # line breaks do not depend on the size of the console
    oldwidth <- options(width = 200)
    out <- quiet({print(1:60); 1}, keep = TRUE)
    expect_true(all(nchar(attr(out, 'quiet.messages')) <= 80))
    expect_identical(getOption('width'), 200L)
    options(oldwidth)
    # warnings and errors pass through, after which output is shown again
    expect_warning(quiet(chatty(1, warn = TRUE)), 'a warning')
    sinks <- sink.number()
    expect_error(quiet({cat('hidden'); stop('an error')}), 'an error')
    expect_identical(sink.number(), sinks)
    # nested
    expect_silent(out <- quiet(quiet(chatty(2))))
    expect_identical(out, 2)
})

test_that('packages for optional features are checked at the start', {
    expect_error(SimDesign:::check_suggested('notInstalledPackage', 'beep = TRUE'),
                 'beep = TRUE requires the package notInstalledPackage')
    expect_true(SimDesign:::check_suggested('stats', 'x'))
    skip_if(requireNamespace('beepr', quietly = TRUE))
    evaluated <- FALSE
    expect_error(runSimulation(replications = 1, verbose = FALSE, beep = TRUE,
                               generate = function(condition, fixed_objects) evaluated <<- TRUE,
                               analyse = function(condition, dat, fixed_objects) c(a = 1)),
                 'beepr')
    expect_false(evaluated)
})
