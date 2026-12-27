library(testthat)
library(SimDesign)

# runSimulation(notification = 'condition') stopped after the first design row when
# there was no summarise function, and 'complete' did not send anything

sent <- new.env()
registerS3method('notify', 'TestNotifier', function(notifier, event, event_data)
    sent$all[[length(sent$all) + 1L]] <-
        c(event = event, SimDesign:::generate_notification(notifier, event, event_data)),
    envir = asNamespace('SimDesign'))
notifier <- structure(list(verbose_issues = TRUE), class = c('TestNotifier', 'Notifier'))

Design <- createDesign(N = c(10, 20, 30))
generate <- function(condition, fixed_objects) rnorm(condition$N)
analyse <- function(condition, dat, fixed_objects){
    # number of errors and warnings known in advance
    count <<- count + 1
    if(condition$N == 20 && count %% 2 == 0) stop('an error')
    if(condition$N == 30) warning('a warning')
    c(mean = mean(dat))
}
analyse_list <- function(condition, dat, fixed_objects) as.list(analyse(condition, dat))
run <- function(analyse, ...){
    count <<- 0
    sent$all <- list()
    runSimulation(Design, replications = 4, seed = 1:3, generate = generate,
                  analyse = analyse, verbose = FALSE, ...)
}

test_that('notifications are sent without a summarise function', {
    for(fun in list(analyse, analyse_list)){
        expected <- run(fun)
        expect_length(sent$all, 0L)

        out <- run(fun, notification = 'condition', notifier = notifier)
        expect_identical(unlist(out), unlist(expected)) # (attributes contain timings)
        expect_identical(sapply(sent$all, `[[`, 'event'),
                         c('condition', 'condition', 'condition', 'complete'))
        expect_match(sent$all[[1L]]$title, 'Condition 1/3 completed')
        expect_match(sent$all[[1L]]$body, 'Errors: 0\nWarnings: 0')
        expect_match(sent$all[[2L]]$body, 'Errors: [1-9]')
        expect_match(sent$all[[2L]]$issue_details, 'an error')
        expect_match(sent$all[[3L]]$body, 'Errors: 0\nWarnings: 4')
        expect_match(sent$all[[3L]]$issue_details, 'a warning = 4')
        expect_match(sent$all[[4L]]$title, 'Simulation completed')
        expect_match(sent$all[[4L]]$body, 'Errors: [1-9][0-9]*\nWarnings: 4')
        expect_match(sent$all[[4L]]$issue_details, 'an error.*a warning')

        out <- run(fun, notification = 'complete', notifier = notifier)
        expect_identical(unlist(out), unlist(expected)) # (attributes contain timings)
        expect_length(sent$all, 1L)
        expect_identical(sent$all[[1L]]$event, 'complete')
    }
})

test_that('errors and warnings are the same with a summarise function', {
    counts <- function() sub('.*\n(Errors.*)', '\\1', sapply(sent$all, `[[`, 'body'))
    run(analyse, notification = 'condition', notifier = notifier)
    without <- counts()
    run(analyse, notification = 'condition', notifier = notifier,
        summarise = function(condition, results, fixed_objects) c(m = mean(results$mean)))
    expect_identical(without, counts())
})
