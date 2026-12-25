context('robustness-and-prediction')

test_that('Bradley1978', {
    expect_equal(Bradley1978(), c(liberal.lower = .025, liberal.upper = .075))
    expect_equal(Bradley1978(type = 'stringent'),
                 c(stringent.lower = .045, stringent.upper = .055))
    expect_equal(unname(Bradley1978(alpha = .01)), c(.005, .015))
    expect_equal(unname(Bradley1978(CI = TRUE)), c(.925, .975))

    edr <- c(a = .05, b = .024, c = .076)
    expect_equal(Bradley1978(edr), c(a = 'robust', b = 'conservative', c = 'liberal'))
    expect_equal(Bradley1978(edr, out.logical = TRUE), c(a = TRUE, b = FALSE, c = FALSE))
    expect_null(names(Bradley1978(edr, unname = TRUE)))
    # low coverage is liberal, high coverage conservative
    expect_equal(Bradley1978(c(.95, .92, .98), CI = TRUE),
                 c('robust', 'liberal', 'conservative'))
    expect_error(Bradley1978(1.2))
})

test_that('Serlin2000', {
    out <- Serlin2000(p = c(.05, .06, .076), alpha = .05, delta = .025, R = 1000)
    expect_equal(nrow(out), 3L)
    z <- (abs(c(.05, .06, .076) - .05) - .025) / sqrt(.05 * .95 / 1000)
    expect_equal(out[['z(|p-a| - d))']], z)
    expect_equal(out[['Pr(>|z|)']], pnorm(z))
    expect_equal(out$robust, c('yes', 'yes', 'no'))

    # critical values only
    cv <- Serlin2000(alpha = .05, R = 1000)
    expect_named(cv, c('CV1', 'CV2'))
    expect_true(cv$CV1 < .05 && cv$CV2 > .05)
    expect_equal(unlist(out[1, c('CV1', 'CV2')]), unlist(cv))
    # narrower with more replications
    cv2 <- Serlin2000(alpha = .05, R = 10000)
    expect_true(cv2$CV1 > cv$CV1 && cv2$CV2 < cv$CV2)
})

test_that('SimAnova', {
    # balanced design, so that the sums of squares are the same as in aov()
    dat <- expand.grid(A = factor(1:3), B = factor(1:2), rep = 1:2)
    dat$y <- c(1, 3, 2, 5, 9, 4, 2, 3, 4, 7, 8, 5)
    out <- SimAnova(y ~ A * B, dat, rates = FALSE)
    aov_tab <- anova(lm(y ~ A * B, dat))
    expect_equal(rownames(out), c('A', 'B', 'A:B', 'Residuals'))
    expect_equal(out$SS, round(aov_tab[['Sum Sq']], 3))
    expect_equal(out$df, aov_tab$Df)
    expect_equal(out$F, round(aov_tab[['F value']], 3))
    expect_equal(out$eta.sq, round(aov_tab[['Sum Sq']] / sum(aov_tab[['Sum Sq']]), 3))

    # SimDesign objects
    data(BF_sim, package = 'SimDesign')
    one <- SimAnova(alpha.05.F ~ groups_equal * distribution, BF_sim, subset = var_ratio == 1)
    all_dvs <- SimAnova(~ groups_equal * distribution, BF_sim, subset = var_ratio == 1)
    expect_type(all_dvs, 'list')
    expect_true('alpha.05.F' %in% names(all_dvs))
    expect_equal(all_dvs$alpha.05.F, one)
})

test_that('SFA', {
    set.seed(1)
    dat <- data.frame(N = rep(seq(10, 200, by = 10), each = 50))
    dat$sig <- rbinom(nrow(dat), 1, plogis(-2 + .03 * dat$N))
    mod <- SFA(dat, sig ~ N)
    expect_equal(coef(mod), coef(glm(sig ~ N, binomial, dat)))

    out <- SFA(dat, sig ~ N, b = .8, design = data.frame(N = NA))
    expect_s3_class(out, 'SFA')
    # root in closed form
    expect_equal(out$root, unname((qlogis(.8) - coef(mod)[1]) / coef(mod)[2]), tolerance = 1e-4)
    expect_true(out$CI[1] < .8 && out$CI[2] > .8)
    expect_output(print(out), 'CI.lower')
    expect_error(SFA(dat, sig ~ N, b = .8), 'Must specify design')
})

test_that('bootPredict', {
    set.seed(1)
    out <- bootPredict(createDesign(N = 25),
                       generate = function(condition, fixed_objects) rnorm(condition$N),
                       analyse = function(condition, dat, fixed_objects)
                           c(m = mean(dat), v = var(dat)),
                       summarise = function(condition, results, fixed_objects)
                           c(mean = mean(results$m), var = mean(results$v)),
                       Rstar = c(100, 200, 400), boot_draws = 200,
                       verbose = FALSE, progress = FALSE)
    expect_named(out, c('mean', 'var'))
    expect_s3_class(out$mean, 'lm')
    # the standard error of the mean of R results is their SD divided by sqrt(R)
    expect_equal(unname(coef(out$mean)), 1 / sqrt(25), tolerance = .2)
    expect_equal(unname(coef(out$var)), sqrt(2 / 24), tolerance = .2)
})
