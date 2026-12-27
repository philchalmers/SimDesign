library(testthat)
library(SimDesign)

# SimCheck(), rbindDesign(), CheckPackages(), clusterSetRNGSubStream(), and the notifiers

test_that('SimCheck() finds missing and empty files', {
    olddir <- setwd(tempfile() |> (\(x) {dir.create(x); x})())
    on.exit(setwd(olddir))
    Design <- createDesign(N = c(10, 20, 30, 40, 50))
    generate <- function(condition, fixed_objects) rnorm(condition$N)
    analyse <- function(condition, dat, fixed_objects) c(mean = mean(dat))
    summarise <- function(condition, results, fixed_objects) c(mean = mean(results$mean))
    for(i in 1:5)
        runArraySimulation(Design, replications = 2, generate = generate, analyse = analyse,
                           summarise = summarise, iseed = 1234, arrayID = i,
                           dirname = 'my-sims', filename = 'mysim', verbose = FALSE)
    expect_length(dir('my-sims'), 5L)

    # nothing missing, with each way to specify the files
    fullnames <- dir('my-sims', full.names = TRUE)
    expect_silent(out <- SimCheck('my-sims'))
    expect_identical(out, list())
    expect_identical(SimCheck('my-sims/'), list())
    expect_identical(SimCheck(files = fullnames), list())
    expect_identical(SimCheck(files = normalizePath(fullnames, winslash = '/')), list())
    setwd('my-sims')
    expect_identical(SimCheck(files = dir()), list())
    setwd('..')

    # row 2 missing, rows 1 and 4 without content
    file.remove('my-sims/mysim-2.rds')
    file.create('my-sims/mysim-1.rds', 'my-sims/mysim-4.rds')
    check <- function(...){
        warns <- capture_warnings(out <- SimCheck(...))
        expect_length(warns, 2L)
        expect_match(warns[1], 'missing:\n2\n')
        expect_match(warns[2], 'nothing saved:\n1,4\n')
        expect_equal(out, list(Missing_Row_Conditions = 2, Empty_Row_Conditions = c(1, 4),
                               Empty_Missing_Row_Conditions = c(1, 2, 4)))
    }
    check('my-sims')
    check('my-sims/', max = 5)
    check(files = dir('my-sims', full.names = TRUE))
    # other files in the directory do not matter
    saveRDS(1, 'my-sims/collected.rds')
    file.create('my-sims/a-log.txt')
    check('my-sims')

    # only part of the rows
    expect_identical(SimCheck('my-sims', min = 5, max = 5), list())
    expect_warning(out <- SimCheck('my-sims', min = 2, max = 3), 'missing')
    expect_equal(out$Missing_Row_Conditions, 2)

    expect_error(SimCheck(), 'must be specified')
    expect_error(SimCheck('my-sims', files = 'mysim-1.rds'), 'not both')
    expect_error(SimCheck('no-such-directory'), 'does not exist')
    dir.create('empty')
    expect_error(SimCheck('empty'), 'no saved simulation files')
    file.create('empty/mysim-1.rds')
    expect_error(SimCheck('empty'), 'please specify max')
})

test_that('rbindDesign() combines designs', {
    Design <- createDesign(N = c(10, 20, 30), sd = c(1, 2))
    first <- Design[1:2, ]
    last <- Design[6, ]
    out <- rbindDesign(first, last)
    expect_s3_class(out, 'Design')
    expect_equal(out$N, c(10, 20, 30))
    expect_equal(out$sd, c(1, 1, 2))
    expect_equal(attr(out, 'Design.ID'), 1:3)
    out <- rbindDesign(first, last, keep.IDs = TRUE)
    expect_equal(attr(out, 'Design.ID'), c(1, 2, 6))
    expect_identical(out, rbind(first, last, keep.IDs = TRUE))
    # columns that are not in every design
    out <- rbindDesign(createDesign(N = 10), createDesign(N = 20, sd = 2))
    expect_equal(out$sd, c(NA, 2))
})

test_that('CheckPackages() compares versions', {
    version <- as.character(packageVersion('dplyr'))
    pass <- paste('dplyr', c('==', '>=', '<='), version)
    for(p in c(pass, 'dplyr > 0.0.1', 'dplyr < 999', 'dplyr>=0.0.1'))
        expect_identical(CheckPackages(p), 'dplyr')
    expect_invisible(CheckPackages(pass[1]))
    expect_identical(CheckPackages('dplyr > 0.0.1', 'stats >= 4.1.0'), c('dplyr', 'stats'))

    expect_error(CheckPackages('dplyr == 0.0.1'), 'dplyr version is not equal to 0.0.1')
    expect_error(CheckPackages('dplyr >= 999'), 'not greater than or equal to 999')
    expect_error(CheckPackages(paste('dplyr >', version)), 'not greater than')
    expect_error(CheckPackages('dplyr <= 0.0.1'), 'not less than or equal to 0.0.1')
    expect_error(CheckPackages(paste('dplyr <', version)), 'not less than')
    # any one of several
    expect_error(CheckPackages('dplyr > 0.0.1', 'stats > 999'), 'stats version')
    expect_error(CheckPackages('dplyr'), 'malformed')
    expect_error(CheckPackages('notInstalledPackage > 1'), 'notInstalledPackage')
})

test_that('clusterSetRNGSubStream() gives each worker its own sub-stream', {
    oldkind <- RNGkind()
    cl <- parallel::makeCluster(3)
    on.exit({parallel::stopCluster(cl); do.call(RNGkind, as.list(oldkind))})
    seed <- genSeeds(3, iseed = 1234, arrayID = 2)
    expect_type(seed, 'list')
    expected <- vector('list', 3L)
    expected[[1L]] <- seed[[1L]]
    for(i in 2:3) expected[[i]] <- parallel::nextRNGSubStream(expected[[i - 1L]])

    expect_null(clusterSetRNGSubStream(cl, seed))
    expect_identical(parallel::clusterEvalQ(cl, .Random.seed), expected)
    draws <- parallel::clusterEvalQ(cl, runif(2))
    expect_length(unique(unlist(draws)), 6L)

    # the vector itself, as given by .Random.seed
    clusterSetRNGSubStream(cl, seed[[1L]])
    expect_identical(parallel::clusterEvalQ(cl, .Random.seed), expected)
    expect_identical(parallel::clusterEvalQ(cl, runif(2)), draws)
})

test_that('new_PushbulletNotifier() checks its requirements', {
    if(!requireNamespace('RPushbullet', quietly = TRUE)){
        expect_error(new_PushbulletNotifier(), 'RPushbullet has to be installed')
        skip('RPushbullet is not installed')
    }
    expect_error(new_PushbulletNotifier(tempfile()), 'configuration file not found')
    config <- tempfile(fileext = '.json')
    file.create(config)
    notifier <- new_PushbulletNotifier(config, verbose_issues = TRUE)
    expect_s3_class(notifier, c('PushbulletNotifier', 'Notifier'), exact = TRUE)
    expect_identical(notifier$config_path, config)
    expect_true(notifier$verbose_issues)
})

test_that('new_TelegramNotifier() is used by runSimulation()', {
    if(!requireNamespace('httr', quietly = TRUE)){
        expect_error(new_TelegramNotifier('token', '1'), 'httr has to be installed')
        skip('httr is not installed')
    }
    notifier <- new_TelegramNotifier(bot_token = 'token', chat_id = '1')
    expect_s3_class(notifier, c('TelegramNotifier', 'Notifier'), exact = TRUE)
    expect_identical(unclass(notifier),
                     list(bot_token = 'token', chat_id = '1', verbose_issues = FALSE))

    # nothing is sent: the function that sends the message is replaced
    sent <- list()
    local_mocked_bindings(POST = function(url, body, ...)
        sent[[length(sent) + 1L]] <<- c(url = url, body), .package = 'httr')
    runSimulation(createDesign(N = c(10, 20)), replications = 2, seed = 1:2,
                  generate = function(condition, fixed_objects) rnorm(condition$N),
                  analyse = function(condition, dat, fixed_objects) c(mean = mean(dat)),
                  summarise = function(condition, results, fixed_objects) c(m = mean(results$mean)),
                  notification = 'condition', notifier = notifier,
                  verbose = FALSE, save = FALSE)
    expect_length(sent, 3L)
    expect_match(sent[[1L]]$url, 'bottoken/sendMessage')
    expect_match(sent[[1L]]$text, 'Condition 1/2 completed')
    expect_match(sent[[3L]]$text, 'Simulation completed')
})
