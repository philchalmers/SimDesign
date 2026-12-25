context('performance-values')

# Small inputs whose answers can be worked out by hand

est <- c(1, 2, 3, 6)                    # mean 3, error from 2: -1, 0, 1, 4
mat <- cbind(a = est, b = est * 2)

test_that('bias', {
    expect_equal(bias(est, 2), 1)
    expect_equal(bias(est - 2), 1)
    expect_equal(bias(est, 4, abs = TRUE), 1)
    expect_equal(bias(est, 2, type = 'relative'), .5)
    expect_equal(bias(est, 2, type = 'relative', percent = TRUE), 50)
    expect_equal(bias(est, 2, type = 'abs_relative'), .75)
    expect_equal(bias(est, 2, type = 'standardized'), 1 / sqrt(14/3))
    expect_equal(bias(est, 2, center = median), .5)
    expect_equal(bias(mat, c(2, 5)), c(a = 1, b = 1))
    expect_equal(bias(mat, c(2, 5), type = 'relative'), c(a = .5, b = .2))
    expect_equal(bias(as.data.frame(mat), 2, unname = TRUE), c(1, 4))
    expect_equal(bias(c(2, 6), c(1, 4), type = 'relative'), .75)
    expect_error(bias(est, 0, type = 'relative'))
})

test_that('RMSE and MAE', {
    rmse <- sqrt(18 / 4)
    expect_equal(RMSE(est, 2), rmse)
    expect_equal(RMSD(est, 2), rmse)
    expect_equal(RMSE(est - 2), rmse)
    expect_equal(RMSE(est, 2, MSE = TRUE), 4.5)
    expect_equal(RMSE(est, 2, type = 'NRMSE'), rmse / 5)
    expect_equal(RMSE(est, 2, type = 'SRMSE'), rmse / sqrt(14/3))
    expect_equal(RMSE(est, 2, type = 'CV'), rmse / 3)
    expect_equal(RMSE(c(0, exp(2) - 1), 0, type = 'RMSLE'), sqrt(2))
    expect_equal(RMSE(mat, c(2, 4)), c(a = rmse, b = 2 * rmse))

    expect_equal(MAE(est, 2), 1.5)
    expect_equal(MAE(est, 2, type = 'NMAE'), .3)
    expect_equal(MAE(est, 2, type = 'SMAE'), 1.5 / sqrt(14/3))
    expect_equal(MAE(mat, c(2, 4)), c(a = 1.5, b = 3))
    # lists hold one element per replication
    lst <- list(c(1, 5), c(3, 9))
    pars <- c(x = 2, y = 4)
    expect_equal(MAE(lst, pars), c(x = 1, y = 3))
    expect_equal(RMSE(lst, pars), c(x = 1, y = sqrt(13)))
    expect_equal(bias(lst, pars), c(x = 0, y = 3))
})

test_that('IRMSE', {
    fn <- function(theta, p) p[1] + p[2] * theta
    # integral of (1 + x)^2 over 0 to 1 is 7/3; its N(0,1) expectation is 2
    expect_equal(IRMSE(c(1, 2), c(0, 1), fn, lower = 0, upper = 1), sqrt(7/3))
    expect_equal(IRMSE(c(1, 2), c(0, 1), fn, density = function(theta) dnorm(theta)),
                 sqrt(2), tolerance = 1e-5)
})

test_that('ratio statistics', {
    expect_equal(RE(c(2, 4)), c(1, 4))
    expect_equal(RE(c(2, 4), MSE = TRUE, percent = TRUE), c(100, 200))
    expect_equal(RE(rbind(c(1, 2), c(2, 3))), rbind(c(1, 4), c(1, 9/4)))
    expect_equal(RAB(c(-2, 1)), c(1, .5))
    expect_equal(RSE(cbind(c(1, 3), c(2, 2)), cbind(c(0, 2), c(0, 4))),
                 c(2 / sqrt(2), 2 / sqrt(8)))
    expect_equal(MSRSE(2, 4), .25)
    expect_equal(RD(c(2, 6), c(1, 4)), c(1, .5))
    expect_equal(RD(diag(c(2, 6)), diag(c(1, 4)), as.vector = FALSE), diag(c(1, .5)))
    expect_equal(CC(c(1, 2), c(2, 1)), .8)
    expect_equal(CC(cbind(a = c(1, 0), b = c(0, 1), c = c(1, 1)))['a', 'c'], 1 / sqrt(2))
    expect_equal(colVars(mat), c(a = 14/3, b = 56/3))
    expect_equal(colSDs(mat, unname = TRUE), sqrt(c(14/3, 56/3)))
})

test_that('EDR, ECR, and Bradley1978', {
    p <- c(.01, .05, .06, .5)
    expect_equal(EDR(p), .5)
    expect_equal(ERR(cbind(a = p, b = 1), alpha = .01), c(a = .25, b = 0))

    CIs <- cbind(c(0, 2, -3, 0), c(2, 3, 0, 4))    # contain 1: yes, no, no, yes
    expect_equal(ECR(CIs, 1), .5)
    expect_equal(ECR(CIs, 1, tails = TRUE), c(.25, .25))
    expect_equal(ECR(CIs, 1, complement = TRUE), .5)
    expect_equal(ECR(CIs, 1, CI_width = TRUE), 2.5)
    expect_equal(ECR(CIs, c(1, 2.5, -1, 5)), .75)
    expect_equal(ECR(c(0, 2), 1), 1)
    expect_equal(ECR(cbind(CIs, CIs + 1), 1, names = c('a', 'b')), c(a = .5, b = .75))

    expect_equal(unname(Bradley1978()), c(.025, .075))
    expect_equal(unname(Bradley1978(CI = TRUE)), c(.925, .975))
    expect_equal(Bradley1978(c(.02, .05, .08)), c('conservative', 'robust', 'liberal'))
    expect_equal(Bradley1978(c(.9, .95, .98), CI = TRUE), c('liberal', 'robust', 'conservative'))
})
