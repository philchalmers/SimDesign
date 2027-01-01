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

To start, let’s find the sample size per group for which an independent
samples $`t`$-test has a power of .80, given standardized mean
differences of .5 and .8. To tell
[`SimSolve()`](http://philchalmers.github.io/SimDesign/reference/SimSolve.md)
which value it should solve, simply use an `NA` in the design (each row
must contain exactly one `NA`).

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

Next, define the usual three functions, and simply write these as though
`N` were already known.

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

All that’s left is to tell
[`SimSolve()`](http://philchalmers.github.io/SimDesign/reference/SimSolve.md)
what to aim for (`b`, the target) and where to look (`interval`,
containing the lowest and highest values to search between). Note that,
unlike
[`runSimulation()`](http://philchalmers.github.io/SimDesign/reference/runSimulation.md),
there is no `seed` argument, so use
[`set.seed()`](https://rdrr.io/r/base/Random.html) if you’d like the
search to be reproducible.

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

What you get back is the same design, but with the `NA`s filled in. The
values are not rounded, so you’ll want to round up to reach at least the
target power (recruiting a fraction of a participant tends to be
difficult).

``` r

ceiling(solved$N)
```

    ## [1] 65 26

### How precise is the answer?

Keep in mind that the solution is still only an estimate. To see how
good of an estimate it is,
[`summary()`](https://rdrr.io/r/base/summary.html) returns one element
per design row containing the interval for the solution (`predCI.root`),
the interval for the target quantity at this solution (`predCI.b`), and
how many iterations and replications were used to get there. The table
`tab` lists the sample sizes that were visited more often, along with
their estimated power.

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
    ## [1] 4.89s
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

Luckily, this particular problem has a known answer, so we can check how
well the search did.

``` r

c(power.t.test(delta=.5, power=.8)$n,
  power.t.test(delta=.8, power=.8)$n)
```

    ## [1] 63.77 25.52

Of course, if you already knew the answer then you wouldn’t need a
simulation in the first place. In the more realistic case where there is
nothing to compare against, a good habit is to check the solution with
an independent run of
[`runSimulation()`](http://philchalmers.github.io/SimDesign/reference/runSimulation.md).
The same functions can be reused as-is.

``` r

Check <- createDesign(N = ceiling(solved$N[1]), d = .5, sig.level = .05)
runSimulation(Check, replications=5000, generate=Generate, analyse=Analyse,
              summarise=Summarise, seed=4321, verbose=FALSE)
```

    ## # A tibble: 1 × 8
    ##       N     d sig.level power.p REPLICATIONS SIM_TIME  SEED COMPLETED           
    ##   <dbl> <dbl>     <dbl>   <dbl>        <dbl> <chr>    <dbl> <chr>               
    ## 1    65   0.5      0.05  0.7972         5000 0.89s     4321 Fri Jan  1 18:46:56…

### Following the search

It’s also worth having a look at how the search behaved. The default
plot shows where the algorithm believes the solution to be after the
final iteration, while `type = 'history'` shows the value that was tried
at each iteration. The second input selects which design row to plot.

``` r

plot(solved, 1, type='history')
```

![](SimSolve_files/figure-html/unnamed-chunk-8-1.png)

What you want to see here is the values settling around one area. If
they are still drifting at the end, or are hugging one end of the
`interval`, then don’t trust the solution. Similarly,
`type = 'iterations'` shows the estimates that were used to predict the
solution, where the dashed lines are the target and the solution. Note
that larger circles are the *less* precise ones, as they are based on
fewer replications.

``` r

plot(solved, 1, type='iterations')
```

![](SimSolve_files/figure-html/unnamed-chunk-9-1.png)

## Controlling the precision

By default, the search stops once the predicted solution hardly changes
between iterations. This is often good enough, but if you need a
specific level of precision then there are two alternatives:

- `predCI.tol` keeps going until the interval for the target is narrow
  enough. For instance, `predCI.tol = .01` continues until the interval
  for the power is within \[.795, .805\].
- `wait.time` stops after however long you are willing to wait per
  design row. For instance, `wait.time = "5"` searches for five minutes,
  and `wait.time = "1:00:00"` for one hour (longer waits give better
  accuracy).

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

If you didn’t use `wait.time` and
[`summary()`](https://rdrr.io/r/base/summary.html) reports that
`terminated_early` is `FALSE` then the search ran out of iterations
before the stopping rule was satisfied. In this case, try increasing
`maxiter` (default is 100).

## Solving for an effect size

Sample sizes aren’t special here; any numeric column in the design can
be solved. For example, in a sensitivity analysis the sample size is
fixed, and we’d like to know how large the effect must be to reach the
target power. The setup is the same as before, except that the `NA`
moves to a different column, the search interval changes, and
`integer = FALSE` is included because effect sizes are not whole
numbers.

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

The target doesn’t have to be power either. Any single number returned
by the summarise function will do, such as a standard error, a bias, or
the width of a confidence interval. However, there are three things to
watch out for:

- **The family.** The predictions come from a regression model fitted to
  the results. The default `family = 'binomial'` makes sense when each
  replication gives a 0 or 1 (e.g., significant or not), but for
  continuous results use `family = 'gaussian'` instead.
- **The direction.** The algorithm assumes that $`f(x)`$ increases
  between the first and the second value in `interval`. If $`f(x)`$
  decreases instead (e.g., standard errors get smaller as $`N`$ gets
  larger) then simply put the larger value first.
- **The summarise function.** This is the sneaky one. The function is
  applied to all replications at once, but also to each replication
  individually to obtain the data for the regression model. Hence, it
  has to work with a single row as well, and the value for this single
  row has to mean something. If it doesn’t (e.g., the standard deviation
  across replications, which needs more than one replication) then add
  `control = list(summarise.reg_data = TRUE)` so that only the results
  of the complete sets are used.

To demonstrate, let’s find the sample size per group for which the 95%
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
evaluates both ends of the interval, and complains if the target does
not appear to lie between them. The search will still continue, though
it will typically just get stuck at one of the limits.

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

The fix is to use a wider interval, or to swap the two values if the
function is decreasing. And if the rows in your design need very
different intervals, `interval` can also be a matrix with one row per
design row.

**The search is slow.** Add `parallel = TRUE` to distribute the
replications in each iteration, as in
[`runSimulation()`](http://philchalmers.github.io/SimDesign/reference/runSimulation.md).
This helps when a single replication is slow, though don’t expect much
from it in quick examples such as those above. A narrower `interval`
also saves time, though at the cost of potentially missing where the
root initially is (see above).

**The session was interrupted.** No need to panic: the rows that were
completed are saved in a temporary file, so running the same code again
in the same working directory will pick up from the next row. If you’d
rather start over, use
[`SimClean()`](http://philchalmers.github.io/SimDesign/reference/SimClean.md)
first.

**Errors in the functions.** Bugs are much easier to find without a
search running on top of them. So, before using
[`SimSolve()`](http://philchalmers.github.io/SimDesign/reference/SimSolve.md),
replace the `NA` with a plausible value and make sure that everything
works in
[`runSimulation()`](http://philchalmers.github.io/SimDesign/reference/runSimulation.md).

## Further examples

To get started with your own problem, `SimFunctions(SimSolve = TRUE)`
creates a suitable template, and
[`help(SimSolve)`](http://philchalmers.github.io/SimDesign/reference/SimSolve.md)
describes all of the inputs. The package website also contains a few
more examples:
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
