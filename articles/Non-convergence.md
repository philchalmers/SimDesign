# Handling non-convergence

## Introduction

In simulation studies, some analysis and inferential methods do not give
a usable answer for every data set. Optimizer can stop prior to reaching
a solution (e.g., run out of iterations), or may reach a solution that
is not admissible (e.g., negative variance estimates). A simulation has
to do something with these replications, and the choice can change its
conclusions. By default,
[`runSimulation()`](http://philchalmers.github.io/SimDesign/reference/runSimulation.md)
draws a new set of data whenever
[`Analyse()`](http://philchalmers.github.io/SimDesign/reference/Analyse.md)
throws an error. This is often convenient, and generally harmless, so
long as failures are rare. However, this also means that the results
only describe the data sets for which *every* method worked.

This vignette shows when managing convergence issues matters using two
estimators of the slope in a logistic regression, and describes three
ways of handling the failures:

1.  Draw new data (the default),
2.  Keep the data set and record the failure as `NA`, and
3.  Make the estimator a condition in the `Design`, so that a failure
    only affects the estimator that failed.

## Example

For small samples it can happen that the predictor separates the zeros
from the ones perfectly, leading to a step function in the predictor
space. The maximum likelihood (ML) estimate of the slope therefore
becomes infinite, and functions such as
[`glm()`](https://rdrr.io/r/stats/glm.html), as show below, return only
the point at which the optimizer stopped trying. The second estimator,
on the other hand, uses a weakly informative prior, which is implemented
by adding two observations with a weight of one half (see Greenland &
Mansournia, 2015). In comparison, its estimate is always finite.

``` r

library(SimDesign)

Design <- createDesign(N = c(15, 25, 50),
                       slope = 2)

Generate <- function(condition, fixed_objects) {
    Attach(condition)
    x <- rnorm(N)
    y <- rbinom(N, size=1, prob=plogis(slope * x))
    dat <- data.frame(y, x)
    dat
}

# do the ones and zeros of y occupy different ranges of x?
separated <- function(dat) {
    x0 <- dat$x[dat$y == 0]
    x1 <- dat$x[dat$y == 1]
    if(!length(x0) || !length(x1)) return(TRUE)
    max(x0) < min(x1) || max(x1) < min(x0)
}

fit_ML <- function(dat) {
    mod <- glm.fit(cbind(1, dat$x), dat$y, family=binomial())
    unname(coef(mod)[2])
}

fit_prior <- function(dat) {
    X <- cbind(c(rep(1, nrow(dat)), 0, 0), c(dat$x, 1, 1))
    mod <- glm.fit(X, c(dat$y, 0, 1), weights=c(rep(1, nrow(dat)), .5, .5),
                   family=quasibinomial())
    unname(coef(mod)[2])
}

Summarise <- function(condition, results, fixed_objects) {
    ret <- c(bias = bias(results, parameter=condition$slope))
    ret
}
```

Deciding what counts as a failure is part of designing the study, and
generally requires more than looking at the optimizer’s convergence
flag. In this example, [`glm()`](https://rdrr.io/r/stats/glm.html) may
happily report that it converged when the data are separated. Likewise,
a structural equation model may ‘converge’ to a solution with negative
variances, which is why `lavaan` has the additional check
`lavInspect(fit, "post.check")`. Whether or not such solutions should be
treated as failures depends on what you would do with them if you came
across one in a real analysis.

## Drawing new data

Let’s start with the default behaviour, where an error in
[`Analyse()`](http://philchalmers.github.io/SimDesign/reference/Analyse.md)
triggers a new draw and is counted in the output.

``` r

Analyse <- function(condition, dat, fixed_objects) {
    if(separated(dat)) stop('ML estimate does not exist')
    ret <- c(ML = fit_ML(dat), prior = fit_prior(dat))
    ret
}

redraw <- runSimulation(Design, replications = 1000, seed = 1:3,
                        generate=Generate, analyse=Analyse, summarise=Summarise,
                        verbose=FALSE)
redraw
```

    ## # A tibble: 3 × 10
    ##       N slope bias.ML bias.prior REPLICATIONS SIM_TIME  SEED COMPLETED    ERRORS
    ##   <dbl> <dbl>   <dbl>      <dbl>        <dbl> <chr>    <int> <chr>         <int>
    ## 1    15     2 1.2686   -0.060425         1000 0.93s        1 Thu Dec 31 …     93
    ## 2    25     2 0.59639   0.043946         1000 0.88s        2 Thu Dec 31 …      8
    ## 3    50     2 0.20374   0.032670         1000 0.89s        3 Thu Dec 31 …      0
    ## # ℹ 1 more variable: WARNINGS <int>

The `ERRORS` column shows how often this happened (the `WARNINGS` are
from data that are *nearly* separated). In other words, the proportion
of all generated data sets that ended up in the trash is

``` r

with(redraw, ERRORS / (REPLICATIONS + ERRORS))
```

    ## [1] 0.085087 0.007937 0.000000

## Keeping the data

Alternatively, returning `NA` for the method that failed will keep the
analysis information rather than discarding the attempt altogether. This
requires `control = list(allow_na = TRUE)`, as missing values are
treated as errors otherwise (a built-in safety protocol). In this case,
the analysis summary now has to remove the missing values, and should
report how many there were.

``` r

Analyse_NA <- function(condition, dat, fixed_objects) {
    ret <- c(ML = if(separated(dat)) NA else fit_ML(dat),
             prior = fit_prior(dat))
    ret
}

Summarise_NA <- function(condition, results, fixed_objects) {
    observed <- function(x) x[!is.na(x)]
    ret <- c(bias.ML = bias(observed(results$ML), parameter=condition$slope),
             bias.prior = bias(results$prior, parameter=condition$slope),
             failed.ML = mean(is.na(results$ML)))
    ret
}

keep <- runSimulation(Design, replications = 1000, seed = 1:3,
                      generate=Generate, analyse=Analyse_NA, summarise=Summarise_NA, verbose=FALSE,
                      control=list(allow_na=TRUE))
keep
```

    ## # A tibble: 3 × 10
    ##       N slope bias.ML bias.prior failed.ML REPLICATIONS SIM_TIME  SEED COMPLETED
    ##   <dbl> <dbl>   <dbl>      <dbl>     <dbl>        <dbl> <chr>    <int> <chr>    
    ## 1    15     2 1.2567    0.094444     0.085         1000 0.84s        1 Thu Dec …
    ## 2    25     2 0.60151   0.070418     0.008         1000 0.89s        2 Thu Dec …
    ## 3    50     2 0.20374   0.032670     0             1000 0.83s        3 Thu Dec …
    ## # ℹ 1 more variable: WARNINGS <int>

The two simulations use the same seeds, so they only differ in the
replications where ML/[`glm()`](https://rdrr.io/r/stats/glm.html)
failed. Now, compare the bias of the second estimator, which itself
never fails.

``` r

data.frame(N = Design$N,
           redraw = redraw$bias.prior,
           keep = keep$bias.prior)
```

    ##    N   redraw    keep
    ## 1 15 -0.06042 0.09444
    ## 2 25  0.04395 0.07042
    ## 3 50  0.03267 0.03267

With 15 observations the estimator appears to be slightly biased towards
zero when new data are drawn (-0.0604), whereas its bias over all data
sets is in the opposite direction (0.0944). Data sets are mostly
separated when the predictor happens to be strongly related to the
outcome, so throwing them out removes data sets with large slopes. ML
failed for 8.5% of the data sets in this condition, and because of the
new draws this changed the results of a method that had no trouble with
any of them. With 50 observations, nothing failed in this case, and the
choice makes no difference.

## Estimators as conditions

When failures are common it can be clearer to make the estimator a
variable in the `Design`. Each row then has only one estimator, selected
via
[`AnalyseIf()`](http://philchalmers.github.io/SimDesign/reference/AnalyseIf.md)
(or `if(estimator)` forks in a single
[`Analyse()`](http://philchalmers.github.io/SimDesign/reference/Analyse.md)
definition), so errors and new draws are restricted to the estimator
that caused them and are counted for each estimator separately.

``` r

Design2 <- createDesign(N = c(15, 25, 50),
                        estimator = c('ML', 'prior'),
                        slope=2)

Analyse.ML <- function(condition, dat, fixed_objects) {
    AnalyseIf(estimator == 'ML', condition)
    if(separated(dat)) stop('ML estimate does not exist')
    ret <- c(slope = fit_ML(dat))
    ret
}

Analyse.prior <- function(condition, dat, fixed_objects) {
    AnalyseIf(estimator == 'prior', condition)
    ret <- c(slope = fit_prior(dat))
    ret
}

# the same seed per sample size, so that the estimators receive the same data
separate <- runSimulation(Design2, replications = 1000, seed = c(1:3, 1:3),
                          generate=Generate,
                          analyse=list(ML=Analyse.ML, prior=Analyse.prior),
                          summarise=Summarise, verbose=FALSE)
separate
```

    ## # A tibble: 6 × 11
    ##       N estimator slope bias.ML.slope bias.prior.slope REPLICATIONS SIM_TIME
    ##   <dbl> <chr>     <dbl>         <dbl>            <dbl>        <dbl> <chr>   
    ## 1    15 ML            2       1.2686         NA                1000 0.72s   
    ## 2    25 ML            2       0.59639        NA                1000 0.67s   
    ## 3    50 ML            2       0.20374        NA                1000 0.70s   
    ## 4    15 prior         2      NA               0.094444         1000 0.63s   
    ## 5    25 prior         2      NA               0.070418         1000 0.65s   
    ## 6    50 prior         2      NA               0.032670         1000 0.67s   
    ## # ℹ 4 more variables: SEED <int>, COMPLETED <chr>, ERRORS <int>, WARNINGS <int>

The rows for `prior` now describe all data sets again, just as in the
previous section. The downside is that the data are generated once per
estimator, which will take longer if
[`Generate()`](http://philchalmers.github.io/SimDesign/reference/Generate.md)
is slow.

## Which one to use?

| Approach | Suitable when |
|:---|:---|
| Draw new data (default) | Failures are rare, or the question is about data sets where all methods work |
| Return `NA` | Failures are common, and all methods should be compared on the same data sets |
| Estimator in `Design` | Failures are common, and each method should be judged by itself |

With each of these approaches in the example above, ML is only
summarised for the data sets where it has a solution, so the failure
rate has to be read together with the bias. When comparing two
estimators it may also be informative to compare them on the data sets
where both work *and* on all data sets, which is possible with the
second approach because the results of each replication are stored.

``` r

results <- SimResults(keep)
both <- subset(results, !is.na(ML))
with(both, tapply(prior - 2, N, mean))      # similar to drawing new data
```

    ##       15       25       50 
    ## -0.06257  0.04656  0.03267

``` r

with(results, tapply(prior - 2, N, mean))   # all data sets
```

    ##      15      25      50 
    ## 0.09444 0.07042 0.03267

## What to report?

Whichever approach you pick, be sure to tell the reader about it. At a
minimum, this should include:

- What you treated as a failure, and how this was detected
- What you did with the replications that failed
- The failure rate for each method and condition (not only the average
  across conditions, which can hide the bad ones)
- Whether the conclusions depend on your choice, if the failure rates
  are not close to zero

For information about how to inspect the errors, and how to reproduce
the data sets that caused them, see the vignette *“Managing warning and
error messages”*.

## References

Greenland, S., & Mansournia, M. A. (2015). Penalization, bias reduction,
and default priors in logistic and related categorical and survival
regressions. *Statistics in Medicine, 34*(23), 3133-3143.
<https://doi.org/10.1002/sim.6537>
