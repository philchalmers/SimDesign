# Solving for sample sizes and other design values

## Introduction

A simulation usually starts from known conditions and estimates a
result, such as the power of a test when $`N = 50`$. However, sometimes
the question is the reverse: which $`N`$ gives a specific power rate?
One could run
[`runSimulation()`](http://philchalmers.github.io/SimDesign/reference/runSimulation.md)
over a fine grid of sample sizes and pick the closest, though most of
the replications would then be spent on sample sizes that are of less
interest.

To avoid wasting time and computational resources, the function
[`SimSolve()`](http://philchalmers.github.io/SimDesign/reference/SimSolve.md)
can be use to search for the value. It uses the same generate, analyse,
and summarise functions as
[`runSimulation()`](http://philchalmers.github.io/SimDesign/reference/runSimulation.md),
though solves

``` math
f(x) - b = 0
```

instead, where $`x`$ is the unknown design value, $`f(x)`$ is the number
returned by the summarise function, and $`b`$ is the target. As $`f(x)`$
comes from a simulation, each evaluation contains sampling error, which
ordinary root finders (e.g.,
[`uniroot()`](https://rdrr.io/r/stats/uniroot.html)) are not designed
for.
[`SimSolve()`](http://philchalmers.github.io/SimDesign/reference/SimSolve.md)
therefore uses the probabilistic bisection algorithm with bolstering and
interpolations (ProBABLI; Chalmers, 2024), which spends few replications
early on, more replications as the search narrows, and uses the
collected evaluations to predict the solution. See also the package
`Spower` (Chalmers, 2025) if the goal is power analyses more generally.

## Solving for a sample size

This example finds the sample size per group for which an independent
samples $`t`$-test has a power of .80, given standardized mean
differences of .5 and .8. The value to solve is marked with `NA` in the
design. Each row must contain exactly one `NA`.

``` r

library(SimDesign)

Design <- createDesign(N = NA,
                       d = c(.5, .8),
                       sig.level = .05)
Design
```

    ## # A tibble: 2 × 3
    ##       N     d sig.level
    ##   <dbl> <dbl>     <dbl>
    ## 1    NA   0.5      0.05
    ## 2    NA   0.8      0.05

The three functions are written as if `N` were known.

``` r

Generate <- function(condition, fixed_objects) {
    Attach(condition)
    list(group1 = rnorm(N),
         group2 = rnorm(N, mean=d))
}

Analyse <- function(condition, dat, fixed_objects) {
    p <- t.test(dat$group1, dat$group2, var.equal=TRUE)$p.value
    c(p = p)
}

Summarise <- function(condition, results, fixed_objects) {
    # must return a single number, f(x)
    c(power = EDR(results, alpha = condition$sig.level))
}
```

There are two further inputs. `b` is the target, and `interval` contains
the lowest and highest values to search between. Unlike
[`runSimulation()`](http://philchalmers.github.io/SimDesign/reference/runSimulation.md),
there is no `seed` argument, so use
[`set.seed()`](https://rdrr.io/r/base/Random.html) to make the search
reproducible.

``` r

set.seed(8675309)
solved <- SimSolve(design=Design, b=.8, interval=c(10, 200),
                   generate=Generate, analyse=Analyse, summarise=Summarise,
                   verbose=FALSE)
solved
```

    ## # A tibble: 2 × 3
    ##       N     d sig.level
    ##   <dbl> <dbl>     <dbl>
    ## 1  64.3   0.5      0.05
    ## 2  26.0   0.8      0.05

The result is the design with the `NA`s filled in. Values are not
rounded, so round up to reach at least the target power.

``` r

ceiling(solved$N)
```

    ## [1] 65 26

### How precise is the answer?

The solution is an estimate.
[`summary()`](https://rdrr.io/r/base/summary.html) returns one element
per design row, with the interval for the solution (`predCI.root`), the
interval for the target quantity at this solution (`predCI.b`), and how
many iterations and replications were used. The table `tab` lists the
sample sizes that were visited more often, along with their estimated
power.

``` r

summary(solved)$condition_1
```

    ## $root
    ## [1] 64.25
    ## 
    ## $predCI.root
    ##  CI_2.5 CI_97.5 
    ##   63.25   65.26 
    ## 
    ## $b
    ## [1] 0.8
    ## 
    ## $predCI.b
    ## [1] 0.7935 0.8064
    ## 
    ## $terminated_early
    ## [1] TRUE
    ## 
    ## $time
    ## [1] 5.92s
    ## 
    ## $iterations
    ## [1] 72
    ## 
    ## $total.replications
    ## [1] 18900
    ## 
    ## $tab
    ##         y  x reps
    ## 7  0.7419 57  430
    ## 9  0.7468 59  470
    ## 10 0.7756 60  450
    ## 11 0.7829 61 1170
    ## 12 0.7826 62  860
    ## 13 0.7874 63 5400
    ## 14 0.8114 64 3170
    ## 15 0.8045 65 3080
    ## 16 0.8032 66 1580
    ## 18 0.8323 68  310
    ## 20 0.8448 72  580

This particular problem has a known answer, which can be used to check
the result.

``` r

c(power.t.test(delta=.5, power=.8)$n,
  power.t.test(delta=.8, power=.8)$n)
```

    ## [1] 63.77 25.52

If there is no known answer, as is usually the case when a simulation is
used, then check the solution with an independent run of
[`runSimulation()`](http://philchalmers.github.io/SimDesign/reference/runSimulation.md).
The same functions can be used without modification.

``` r

Check <- createDesign(N = ceiling(solved$N[1]), d = .5, sig.level = .05)
runSimulation(Check, replications=5000, generate=Generate, analyse=Analyse,
              summarise=Summarise, seed=4321, verbose=FALSE)
```

    ## # A tibble: 1 × 8
    ##       N     d sig.level power.p REPLICATIONS SIM_TIME  SEED COMPLETED           
    ##   <dbl> <dbl>     <dbl>   <dbl>        <dbl> <chr>    <dbl> <chr>               
    ## 1    65   0.5      0.05  0.7972         5000 1.01s     4321 Sun Dec 27 20:45:17…

### Following the search

The default plot shows where the algorithm believes the solution to be
after the final iteration, and `type = 'history'` shows the value that
was tried at each iteration. The second input selects the design row.

``` r

plot(solved, 1, type='history')
```

![](SimSolve_files/figure-html/unnamed-chunk-8-1.png)

Values should settle around one area. If they are still drifting at the
end, or are close to one end of the `interval`, then the solution should
not be trusted. The plot with `type = 'iterations'` shows the estimates
that were used to predict the solution, where the dashed lines are the
target and the solution. Larger circles are less precise, as they are
based on fewer replications.

``` r

plot(solved, 1, type='iterations')
```

![](SimSolve_files/figure-html/unnamed-chunk-9-1.png)

## Controlling the precision

By default, the search stops once the predicted solution hardly changes
between iterations. There are two alternatives when a specific precision
is needed.

- `predCI.tol` stops when the interval for the target is narrow enough.
  For instance, `predCI.tol = .01` continues until the interval for the
  power is within \[.795, .805\].
- `wait.time` stops after a fixed amount of time per design row. For
  instance, `wait.time = "5"` searches for five minutes, and
  `wait.time = "1:00:00"` for one hour.

``` r

# interval for the power must be within [.795, .805]
SimSolve(design=Design, b=.8, interval=c(10, 200),
         generate=Generate, analyse=Analyse, summarise=Summarise,
         predCI.tol=.01)

# use five minutes per design row
SimSolve(design=Design, b=.8, interval=c(10, 200),
         generate=Generate, analyse=Analyse, summarise=Summarise,
         wait.time="5")
```

If `terminated_early` is `FALSE` in the
[`summary()`](https://rdrr.io/r/base/summary.html) output of a search
without `wait.time` then the maximum number of iterations was reached
before the stopping rule was satisfied. In this case, increase `maxiter`
(default 100).

## Solving for an effect size

Any numeric column in the design can be solved. In a sensitivity
analysis the sample size is fixed, and the question is how large an
effect must be to reach the target power. The only differences are the
location of the `NA`, the search interval, and `integer = FALSE`, as
effect sizes are not whole numbers.

``` r

Design2 <- createDesign(N = 50,
                        d = NA,
                        sig.level = .05)

set.seed(12)
solved2 <- SimSolve(design=Design2, b=.8, interval=c(.1, 2),
                    generate=Generate, analyse=Analyse, summarise=Summarise,
                    integer=FALSE, verbose=FALSE)
solved2
```

    ## # A tibble: 1 × 3
    ##       N     d sig.level
    ##   <dbl> <dbl>     <dbl>
    ## 1    50 0.565      0.05

``` r

power.t.test(n=50, power=.8)$delta
```

    ## [1] 0.5659

## Targets other than power

The target can be any single number that the summarise function returns,
such as a standard error, a bias, or the width of a confidence interval.
Three things then need attention.

- **The family.** Predictions are based on a regression model for the
  results. The default `family = 'binomial'` suits results that are 0 or
  1 in each replication, such as significant or not. Use
  `family = 'gaussian'` for continuous results.
- **The direction.** The algorithm assumes that $`f(x)`$ increases
  between the first and the second value in `interval`. If $`f(x)`$
  decreases, as a standard error does when $`N`$ increases, then place
  the larger value first.
- **The summarise function.** The function is applied to all
  replications at once and also to each replication individually, where
  the individual results are used in the regression model. It must
  therefore also work with a single row, and that single value must be
  meaningful. If it is not, as for a standard deviation across
  replications, add `control = list(summarise.reg_data = TRUE)` to use
  only the results of the complete sets.

The following finds the sample size per group for which the 95%
confidence interval of the mean difference has an expected width of .5.

``` r

Analyse_width <- function(condition, dat, fixed_objects) {
    CI <- t.test(dat$group1, dat$group2, var.equal=TRUE)$conf.int
    c(width = CI[2] - CI[1])
}

Summarise_width <- function(condition, results, fixed_objects) {
    c(width = unname(colMeans(results)))
}

# larger N first, as the width decreases with N
Design3 <- createDesign(N = NA, d = .5)

set.seed(1)
solved3 <- SimSolve(design=Design3, b=.5, interval=c(300, 20),
                    generate=Generate, analyse=Analyse_width,
                    summarise=Summarise_width,
                    family='gaussian', verbose=FALSE)
solved3
```

    ## # A tibble: 1 × 2
    ##       N     d
    ##   <dbl> <dbl>
    ## 1  124.   0.5

## Common problems

**A warning that the interval is above or below the probable root.**
Before searching,
[`SimSolve()`](http://philchalmers.github.io/SimDesign/reference/SimSolve.md)
evaluates both ends of the interval, and warns if the target does not
appear to lie between them. The search continues, though will typically
end at one of the limits.

``` r

set.seed(1)
too_low <- SimSolve(design=Design[1,], b=.8, interval=c(10, 30),
                    generate=Generate, analyse=Analyse, summarise=Summarise,
                    verbose=FALSE)
```

    ## Warning: supplied interval range appears to be *below* the probable root.
    ## Resulting root estimates were [-0.540, -0.340]

``` r

too_low
```

    ## # A tibble: 1 × 3
    ##       N     d sig.level
    ##   <dbl> <dbl>     <dbl>
    ## 1    30   0.5      0.05

Use a wider interval, or swap the two values if the function decreases.
When rows need very different intervals, `interval` can also be a matrix
with one row per design row.

**The search is slow.** Add `parallel = TRUE` to distribute the
replications in each iteration, as in
[`runSimulation()`](http://philchalmers.github.io/SimDesign/reference/runSimulation.md).
This helps when a single replication is slow, and less so in quick
examples such as those above. A narrower `interval` also saves time,
though at the cost of potentially missing where the root initially is
(see above).

**The session was interrupted.** The rows that were completed are saved
in a temporary file, and running the same code again in the same working
directory continues from the next row. Use
[`SimClean()`](http://philchalmers.github.io/SimDesign/reference/SimClean.md)
to start over.

**Errors in the functions.** Before using
[`SimSolve()`](http://philchalmers.github.io/SimDesign/reference/SimSolve.md),
test the functions with
[`runSimulation()`](http://philchalmers.github.io/SimDesign/reference/runSimulation.md)
by replacing the `NA` with a plausible value.

## Further examples

`SimFunctions(SimSolve = TRUE)` creates a template for new problems, and
[`help(SimSolve)`](http://philchalmers.github.io/SimDesign/reference/SimSolve.md)
describes all inputs. The package website contains examples for further
models:
[*t*-tests](http://philchalmers.github.io/SimDesign/html/SimSolve_ttests.md),
[logistic
regression](http://philchalmers.github.io/SimDesign/html/SimSolve_logistic.md),
and
[mediation](http://philchalmers.github.io/SimDesign/html/SimSolve_mediation.md).

## References

Chalmers, R. P. (2024). Solving variables with Monte Carlo simulation
experiments: A stochastic root-solving approach. *Psychological
Methods*. <https://doi.org/10.1037/met0000689>

Chalmers, R. P. (2025). Spower: A general-purpose Monte Carlo simulation
power analysis program. *Behavior Research Methods,57* (12). doi:
10.3758/s13428-025-02787-z.
