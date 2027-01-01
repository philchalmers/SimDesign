# From a plan to reported results

## Introduction

This vignette follows one small study all the way from its plan to the
table, figure, and text that report it, with particular attention given
to the uncertainty of the results. It’s easy to forget that a simulation
is itself an experiment with a finite number of replications. Hence, the
results are only estimates, and readers can only judge whether two
methods really differ if they know how precisely each was estimated.

The question is a familiar one seen through the basic introduction to
`SimDesign` basics: which two-samples $`t`$-test method keeps its Type I
error rate near $`\alpha = .05`$ when the group sizes and variances
differ?

## The plan

Before writing any code, write down the plan. This makes it much easier
to notice what’s missing while it is still cheap to add. The *ADEMP*
structure from Morris, White, and Crowther (2019) lists five elements,
each of which has a place in `SimDesign`.

| Element | In this study | In `SimDesign` |
|:---|:---|:---|
| Aims | Compare the Type I error rates of two tests |  |
| Data-generating mechanisms | Normal data with equal means; 2 total sample sizes, 3 variance patterns | [`createDesign()`](http://philchalmers.github.io/SimDesign/reference/createDesign.md), [`Generate()`](http://philchalmers.github.io/SimDesign/reference/Generate.md) |
| Estimands (or other targets) | The null hypothesis of equal means |  |
| Methods | Student’s and Welch’s $`t`$-test | [`Analyse()`](http://philchalmers.github.io/SimDesign/reference/Analyse.md) |
| Performance measures | Empirical detection rate at $`\alpha = .05`$, with 95% confidence intervals | [`Summarise()`](http://philchalmers.github.io/SimDesign/reference/Summarise.md), `boot_method` |

## The code

In the design below, the first group has a quarter of the sample. The
variable `sd_ratio` is the standard deviation of this smaller group
relative to the larger group.

``` r

library(SimDesign)

Design <- createDesign(N = c(40, 120),
                       sd_ratio = c(1/2, 1, 2))
Design
```

    ## # A tibble: 6 × 2
    ##       N sd_ratio
    ##   <dbl>    <dbl>
    ## 1    40      0.5
    ## 2   120      0.5
    ## 3    40      1  
    ## 4   120      1  
    ## 5    40      2  
    ## 6   120      2

``` r

Generate <- function(condition, fixed_objects) {
    Attach(condition)
    n1 <- N / 4
    dat <- list(group1 = rnorm(n1, sd=sd_ratio),
                group2 = rnorm(N - n1))
    dat
}

Analyse <- function(condition, dat, fixed_objects) {
    student <- t.test(dat$group1, dat$group2, var.equal=TRUE)$p.value
    welch <- t.test(dat$group1, dat$group2)$p.value
    ret <- nc(student, welch)
    ret
}

Summarise <- function(condition, results, fixed_objects) {
    ret <- EDR(results, alpha = .05)
    ret
}
```

## How many replications?

1000 is a nice round number, but that’s not a great reason to pick it.
Instead, the number of replications should follow from how precise the
answer needs to be. Say that we would only care about rates outside of
\[.04, .06\] in practice. In that case the confidence intervals should
be clearly narrower than this range; for instance, $`\pm .005`$.

To see how precise the results are for a given number of replications we
can use a small pilot run. Conveniently, the `boot_method` argument adds
bootstrap confidence intervals for everything that
[`Summarise()`](http://philchalmers.github.io/SimDesign/reference/Summarise.md)
returns, regardless of what the performance measure is.

``` r

pilot <- runSimulation(Design, replications = 200, seed = 1:6,
                       generate=Generate, analyse=Analyse, summarise=Summarise,
                       boot_method = 'percentile', verbose=FALSE)
pilot
```

    ## # A tibble: 6 × 12
    ##       N sd_ratio student welch BOOT_student_2.5 BOOT_student_97.5 BOOT_welch_2.5
    ##   <dbl>    <dbl>   <dbl> <dbl>            <dbl>             <dbl>          <dbl>
    ## 1    40      0.5   0.005 0.045            0              0.015125       0.02    
    ## 2   120      0.5   0     0.045            0              0              0.02    
    ## 3    40      1     0.06  0.05             0.03           0.095          0.024875
    ## 4   120      1     0.035 0.045            0.015          0.065          0.02    
    ## 5    40      2     0.17  0.05             0.12           0.225          0.025   
    ## 6   120      2     0.13  0.055            0.08           0.175          0.025   
    ## # ℹ 5 more variables: BOOT_welch_97.5 <dbl>, REPLICATIONS <dbl>,
    ## #   SIM_TIME <chr>, SEED <int>, COMPLETED <chr>

The columns starting with `BOOT_` contain the limits of the 95%
intervals. The widest interval in the pilot has a half-width of

``` r

half_width <- with(pilot, max(BOOT_student_97.5 - BOOT_student_2.5,
                              BOOT_welch_97.5 - BOOT_welch_2.5) / 2)
half_width
```

    ## [1] 0.0525

Unfortunately, the width only decreases with the square root of the
number of replications, so cutting it in half takes four times as many.
The number of replications needed for a half-width of .005 is therefore
approximately

``` r

200 * (half_width / .005)^2
```

    ## [1] 22050

This number is driven by the condition with the highest rate, whose
exact value is of little interest as it is quite far above .05. For
rates that are close to .05, however, the same calculation gives

``` r

near <- pilot[pilot$sd_ratio == 1, ]
half_width <- with(near, mean(c(BOOT_student_97.5 - BOOT_student_2.5,
                                BOOT_welch_97.5 - BOOT_welch_2.5)) / 2)
200 * (half_width / .005)^2
```

    ## [1] 6335

The pilot is also the time to look at `SIM_TIME`, which can be
multiplied to estimate approximately how long the final simulation will
take (though keep in mind that errors and warnings can still occur,
which will slow down the simulation).

## The final run

Based on the above, a study with 7500 or more replications per condition
would be suitable. However, to keep this vignette quick to build we’ll
settle for 2000, which gives intervals of approximately $`\pm .01`$.

``` r

res <- runSimulation(Design, replications = 2000, seed = 101:106,
                     generate=Generate, analyse=Analyse, summarise=Summarise,
                     boot_method = 'percentile', verbose=FALSE)
```

If your study takes hours rather than seconds then you’ll likely want a
few more arguments, such as the following.

``` r

res <- runSimulation(Design, replications = 7500, seed = 101:106,
                     generate=Generate, analyse=Analyse, summarise=Summarise,
                     boot_method = 'percentile',
                     parallel = TRUE,               # use all but one of the cores
                     filename = 'type1-study')      # save the final object as a file
```

The `seed` makes the study reproducible, and gives the same results no
matter how many cores are used. Note that the pilot and final runs
should use different seeds; otherwise, the first replications in the
final run are the same ones you already used to make decisions about the
study.

## Check before interpreting

It’s tempting to jump straight to the results, but first check whether
anything went wrong along the way. Errors cause the data to be drawn
again, which changes the data sets that the results describe (see the
vignettes *“Managing warning and error messages”* and *“Handling
non-convergence”*), so always inspect what was recorded.

``` r

SimErrors(res)
```

    ## # A tibble: 0 × 0

``` r

SimWarnings(res)
```

    ## # A tibble: 0 × 0

Nothing to worry about here. It also helps to look at the replications
themselves, for instance to spot any extreme values that an average
would happily hide from you.

``` r

results <- SimResults(res)
results
```

    ## # A tibble: 12,000 × 4
    ##        N sd_ratio student welch
    ##    <dbl>    <dbl>   <dbl> <dbl>
    ##  1    40      0.5   0.343 0.218
    ##  2    40      0.5   0.987 0.982
    ##  3    40      0.5   0.429 0.266
    ##  4    40      0.5   0.934 0.898
    ##  5    40      0.5   0.897 0.852
    ##  6    40      0.5   0.752 0.671
    ##  7    40      0.5   0.785 0.689
    ##  8    40      0.5   0.626 0.546
    ##  9    40      0.5   0.432 0.298
    ## 10    40      0.5   0.302 0.143
    ## # ℹ 11,990 more rows

## Reporting the results

### Table

First, let’s combine the estimates and their intervals so that there is
one row per condition and method, and then organize these into a table.

``` r

library(dplyr)
library(tidyr)

long <- bind_rows(
    student = with(res, data.frame(N, sd_ratio, rate=student,
                                   lower=BOOT_student_2.5, upper=BOOT_student_97.5)),
    welch = with(res, data.frame(N, sd_ratio, rate=welch,
                                 lower=BOOT_welch_2.5, upper=BOOT_welch_97.5)),
    .id = 'test')

long |>
    mutate(cell = sprintf('%.3f [%.3f, %.3f]', rate, lower, upper)) |>
    select(N, sd_ratio, test, cell) |>
    pivot_wider(names_from=test, values_from=cell) |>
    knitr::kable(col.names = c('N', 'SD ratio', "Student's t", "Welch's t"))
```

|   N | SD ratio | Student’s t            | Welch’s t              |
|----:|---------:|:-----------------------|:-----------------------|
|  40 |      0.5 | 0.006 \[0.003, 0.009\] | 0.056 \[0.046, 0.066\] |
| 120 |      0.5 | 0.004 \[0.002, 0.007\] | 0.041 \[0.033, 0.050\] |
|  40 |      1.0 | 0.043 \[0.034, 0.051\] | 0.044 \[0.035, 0.053\] |
| 120 |      1.0 | 0.051 \[0.042, 0.061\] | 0.052 \[0.043, 0.062\] |
|  40 |      2.0 | 0.145 \[0.131, 0.161\] | 0.052 \[0.043, 0.061\] |
| 120 |      2.0 | 0.167 \[0.150, 0.183\] | 0.051 \[0.041, 0.060\] |

### Figure

Tables are great for looking up exact values, but a figure will usually
show the pattern much faster. Just don’t forget to include the intervals
here as well.

``` r

library(ggplot2)

ggplot(long, aes(factor(sd_ratio), rate, colour=test)) +
    geom_hline(yintercept=.05, linetype='dashed') +
    geom_pointrange(aes(ymin=lower, ymax=upper), position=position_dodge(width=.4)) +
    facet_wrap(~N, labeller=label_both) +
    labs(x='SD of the smaller group relative to the larger group',
         y='Type I error rate (95% CI)', colour='Test')
```

![](Planning-reporting_files/figure-html/unnamed-chunk-12-1.png)

### Text

Finally, the text should contain enough detail for someone else to
repeat the study. For example:

> We simulated normally distributed data with equal means for total
> sample sizes of 40 and 120, where one group contained a quarter of the
> observations and its standard deviation was 0.5, 1, or 2 times that of
> the other group. Each of the six conditions had 2000 replications. No
> errors or warnings occurred. We estimated the Type I error rates at
> $`\alpha = .05`$, with 95% percentile bootstrap intervals (1000 draws)
> to express the Monte Carlo uncertainty. When the smaller group had the
> larger standard deviation, Student’s test rejected far too often (N =
> 40: 0.145, 95% CI \[0.131, 0.161\]), in contrast to Welch’s test
> (0.052, 95% CI \[0.043, 0.061\]). The simulation used version 2.29.2
> of the SimDesign package in R version 4.6.2 (2026-10-29).

If you forgot to write down which software versions were used, don’t
worry: this information is stored in the returned object, and can be
extracted later on.

``` r

summary(res)
```

## Changing the summary afterwards

Did a reviewer ask for a different performance measure? Because the
results of every replication are stored by default there is no need to
run the simulation again. For instance, the following uses
$`\alpha = .01`$ instead.

``` r

Summarise01 <- function(condition, results, fixed_objects) EDR(results, alpha = .01)

reSummarise(Summarise01, results=res, boot_method='percentile')
```

    ## # A tibble: 6 × 8
    ##       N sd_ratio student  welch BOOT_student_2.5 BOOT_student_97.5
    ##   <dbl>    <dbl>   <dbl>  <dbl>            <dbl>             <dbl>
    ## 1    40      0.5  0      0.0095           0                 0     
    ## 2   120      0.5  0      0.005            0                 0     
    ## 3    40      1    0.0085 0.01             0.0045            0.013 
    ## 4   120      1    0.0085 0.01             0.005             0.013 
    ## 5    40      2    0.0555 0.0075           0.0460            0.0655
    ## 6   120      2    0.065  0.0125           0.0545            0.077 
    ## # ℹ 2 more variables: BOOT_welch_2.5 <dbl>, BOOT_welch_97.5 <dbl>

## References

Morris, T. P., White, I. R., & Crowther, M. J. (2019). Using simulation
studies to evaluate statistical methods. *Statistics in Medicine,
38*(11), 2074-2102. <https://doi.org/10.1002/sim.8086>
