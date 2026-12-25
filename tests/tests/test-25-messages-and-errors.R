context('messages-and-errors')

chatty <- function(){
    message('first message')
    cat('some output\n')
    message('second message')
    5
}

test_that('manageMessages', {
    expect_silent(out <- manageMessages(chatty()))
    expect_identical(out, 5)
    expect_message(expect_output(manageMessages(chatty(), allow = c('first', 'some')), 'some output'),
                   'first message')
    expect_silent(manageMessages(chatty(), allow = 'not raised'))
    expect_warning(out <- manageMessages(chatty(), message2warning = 'second'), 'second message')
    expect_identical(out, 5)
    expect_error(manageMessages(chatty(), message2error = 'some'), 'some output')
})

Design <- createDesign(N = c(10, 20, 30))
Generate <- function(condition, fixed_objects) rnorm(condition$N)
Analyse <- function(condition, dat, fixed_objects){
    if(condition$N == 20){
        if(runif(1) < .5) stop('bad luck')
        if(runif(1) < .5) stop('something else entirely')
    }
    if(condition$N == 30) warning('careful')
    c(m = mean(dat))
}
Summarise <- function(condition, results, fixed_objects) c(mean = mean(results[, 'm']))
res <- runSimulation(Design, replications = 10, generate = Generate, analyse = Analyse,
                     summarise = Summarise, seed = 1:3, max_errors = Inf,
                     verbose = FALSE, progress = FALSE, save = FALSE)

test_that('SimErrors and SimWarnings', {
    err <- SimErrors(res, fuzzy = FALSE)
    expect_equal(nrow(err), 1L)
    expect_equal(err$N, 20)
    expect_true(any(grepl('bad luck', colnames(err))))
    expect_equal(sum(err[, -1]), res$ERRORS[2])
    expect_equal(nrow(SimErrors(res, subset = FALSE, fuzzy = FALSE)), 3L)

    # one seed per error, and the seeds reproduce the errors
    seeds <- SimErrors(res, seeds = TRUE, fuzzy = FALSE)$SEEDS[[1]]
    expect_equal(sum(sapply(seeds, ncol)), res$ERRORS[2])
    seed <- as.integer(seeds[[grep('bad luck', names(seeds))]][[1]])
    old <- RNGkind()
    on.exit(RNGkind(old[1], old[2], old[3]))
    assign('.Random.seed', seed, envir = globalenv())
    dat <- Generate(Design[2, ])
    expect_error(Analyse(Design[2, ], dat), 'bad luck')

    warn <- SimWarnings(res, fuzzy = FALSE)
    expect_equal(warn$N, 30)
    expect_equal(sum(warn[, -1]), 10)
    expect_equal(nrow(SimWarnings(res, subset = FALSE, fuzzy = FALSE)), 3L)

    # nothing to report
    data(BF_sim, package = 'SimDesign')
    expect_equal(nrow(SimErrors(BF_sim)), 0L)
    expect_equal(nrow(SimWarnings(BF_sim)), 0L)
})

test_that('notifications', {
    expect_true(all(c('PushbulletNotifier', 'TelegramNotifier') %in% listAvailableNotifiers()))

    # collect what would have been sent
    sent <- list()
    registerS3method('notify', 'TestNotifier', function(notifier, event, event_data){
        sent[[length(sent) + 1L]] <<- c(event = event, SimDesign:::generate_notification(notifier, event, event_data))
        invisible(NULL)
    }, envir = asNamespace('SimDesign'))
    run <- function(verbose_issues){
        notifier <- structure(list(verbose_issues = verbose_issues),
                              class = c('TestNotifier', 'Notifier'))
        runSimulation(Design, replications = 10, generate = Generate, analyse = Analyse,
                      summarise = Summarise, seed = 1:3, max_errors = Inf, verbose = FALSE,
                      progress = FALSE, save = FALSE, notification = 'condition', notifier = notifier)
    }
    run(FALSE)
    expect_equal(sapply(sent, `[[`, 'event'), rep(c('condition', 'complete'), c(3, 1)))
    expect_equal(sent[[2]]$title, 'Condition 2/3 completed')
    expect_match(sent[[2]]$body, paste0('Errors: ', res$ERRORS[2]))
    expect_match(sent[[4]]$body, paste0('Errors: ', res$ERRORS[2], '\nWarnings: 10'))
    expect_null(sent[[4]]$issue_details)

    sent <- list()
    run(TRUE)
    expect_match(sent[[2]]$issue_details, 'bad luck')
    expect_match(sent[[4]]$issue_details, 'careful')
})
