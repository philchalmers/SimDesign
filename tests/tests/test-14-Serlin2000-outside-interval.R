context('Serlin2000 outside interval')

test_that('rates outside the robustness interval are not called robust', {
    # before the fix the sign of the test statistic was dropped, so rates far
    # outside alpha +/- delta gave small p-values and were labelled "yes"
    out <- Serlin2000(p = c(.05, .06, .076, .09, .2), alpha = .05, delta = .025, R = 1000)
    expect_equal(out$robust, c('yes', 'yes', 'no', 'no', 'no'))
    z <- (abs(.06 - .05) - .025) / sqrt(.05 * .95 / 1000)
    expect_equal(out[2, 'Pr(>|z|)'], pnorm(z))
})
