context('descript')

# ---------------------------------------------------------------------------
# Helpers: independent reference computations (base R + e1071) that descript()
# output is compared against. These are intentionally written without reusing
# descript() internals so that variable/group/row wiring is verified too.
# ---------------------------------------------------------------------------

fmtcars <- within(mtcars, {
    cyl <- factor(cyl)
    am <- factor(am, labels=c('automatic', 'manual'))
    vs <- factor(vs)
})

# quantitative variables left in fmtcars after dropping factors
qvars <- c('mpg', 'disp', 'hp', 'drat', 'wt', 'qsec', 'gear', 'carb')

# default statistics, excluding 'miss' (dropped when there are no NAs)
stat_names <- c('n', 'mean', 'trim', 'median', 'sd', 'IQR', 'skew', 'kurt', 'min', 'max')

ref_stats <- function(x)
    c(n = sum(!is.na(x)),
      mean = mean(x, na.rm=TRUE),
      trim = mean(x, trim=.1, na.rm=TRUE),
      median = median(x, na.rm=TRUE),
      sd = sd(x, na.rm=TRUE),
      IQR = IQR(x, na.rm=TRUE),
      skew = e1071::skewness(x, na.rm=TRUE),
      kurt = e1071::kurtosis(x, na.rm=TRUE),
      min = min(x, na.rm=TRUE),
      max = max(x, na.rm=TRUE))

# strip tibble/attributes/factors so that content can be compared directly
plain <- function(x){
    x <- lapply(as.list(x), function(v) if(is.factor(v)) as.character(v) else v)
    data.frame(x, stringsAsFactors=FALSE, check.names=FALSE)
}

# numeric statistics block only
stat_mat <- function(x, cols = stat_names) unname(as.matrix(plain(x)[, cols, drop=FALSE]))

# long reference table: one row per (non-empty group cell x variable), ordered
# by group (first key varying slowest, as in dplyr::group_by) then variable
ref_grouped <- function(df, vars, groups){
    df <- as.data.frame(df)
    keys <- unique(df[groups])
    keys <- keys[stats::complete.cases(keys), , drop=FALSE]
    keys <- keys[do.call(order, unname(as.list(keys))), , drop=FALSE]
    out <- vector('list', nrow(keys) * length(vars))
    k <- 1L
    for(i in seq_len(nrow(keys))){
        sel <- which(Reduce(`&`, lapply(groups, function(g) df[[g]] == keys[[g]][i])))
        for(v in vars){
            out[[k]] <- data.frame(keys[i, , drop=FALSE], VARIABLE=v,
                                   t(ref_stats(df[[v]][sel])))
            k <- k + 1L
        }
    }
    plain(do.call(rbind, out))
}

# canonical row order so differently organised outputs can be compared
canon <- function(x, groups, vars){
    x <- plain(x)
    ord <- do.call(order, c(unname(as.list(x[groups])), list(match(x$VARIABLE, vars))))
    x <- x[ord, , drop=FALSE]
    rownames(x) <- NULL
    x
}

# by_group = TRUE output -> long data.frame with the group keys attached
flatten_by_group <- function(x){
    grid <- expand.grid(dimnames(x), stringsAsFactors=FALSE)
    out <- lapply(seq_along(x), function(i)
        if(is.null(x[[i]])) NULL
        else data.frame(grid[i, , drop=FALSE], plain(x[[i]]), row.names=NULL))
    do.call(rbind, out)
}

# default (by VARIABLE) output -> long data.frame
flatten_by_variable <- function(x) do.call(rbind, lapply(unclass(x), plain))


# ---------------------------------------------------------------------------

test_that('descript ungrouped quantitative variables', {

    ret <- descript(mtcars)
    expect_s3_class(ret, 'tbl_df')
    expect_identical(colnames(ret), c('VARIABLE', stat_names))   # no 'miss' w/o NAs
    expect_true(is.factor(ret$VARIABLE))
    expect_identical(as.character(ret$VARIABLE), colnames(mtcars))   # original order
    ref <- t(sapply(mtcars, ref_stats))
    expect_equal(stat_mat(ret), unname(ref))
    expect_true(all(ret$n == nrow(mtcars)))

    # factor/character columns are omitted; result equals numeric-only subset
    chr <- fmtcars
    chr$chr <- as.character(chr$cyl)
    ret2 <- descript(chr)
    expect_identical(as.character(ret2$VARIABLE), qvars)
    expect_equal(plain(ret2), plain(descript(mtcars[qvars])))
    expect_equal(plain(descript(fmtcars)), plain(ret2))

    # pipe/selection helpers give the same rows as the full table
    full <- descript(fmtcars)
    ret <- fmtcars |> select(mpg, wt) |> descript()
    expect_equal(plain(ret), plain(full[full$VARIABLE %in% c('mpg', 'wt'), ]),
                 check.attributes=FALSE)
    ret <- fmtcars |> subset(mpg > 20) |> select(mpg, wt) |> descript()
    expect_equal(stat_mat(ret),
                 unname(t(sapply(fmtcars[fmtcars$mpg > 20, c('mpg', 'wt')], ref_stats))))

    # row order should not matter
    set.seed(1234)
    idx <- sample(nrow(fmtcars))
    expect_equal(plain(descript(fmtcars[idx, ])), plain(full))

    # post-extraction
    ret <- fmtcars |> descript() |> select(VARIABLE, n, mean)
    expect_identical(colnames(ret), c('VARIABLE', 'n', 'mean'))
    expect_equal(plain(ret), plain(full[c('VARIABLE', 'n', 'mean')]))
})

test_that('descript missing values', {
    dat <- mtcars
    dat[c(1, 5, 9), 'mpg'] <- NA
    dat[2, 'hp'] <- NA
    ret <- descript(dat)
    expect_identical(colnames(ret), c('VARIABLE', names(get_descriptFuns())))
    mpg <- ret[ret$VARIABLE == 'mpg', ]
    hp <- ret[ret$VARIABLE == 'hp', ]
    expect_equal(mpg$n, 29)
    expect_equal(mpg$miss, 3)
    expect_equal(hp$n, 31)
    expect_equal(hp$miss, 1)
    expect_equal(mpg$n + mpg$miss, nrow(dat))
    expect_equal(stat_mat(ret, stat_names),
                 unname(t(sapply(dat, ref_stats))))
    other <- ret$miss[!(ret$VARIABLE %in% c('mpg', 'hp'))]
    expect_true(all(is.na(other) | other == 0))

    # 'miss' retained on request, even when there is nothing missing
    ret <- descript(mtcars, drop.miss=FALSE)
    expect_true('miss' %in% colnames(ret))
    expect_true(all(is.na(ret$miss) | ret$miss == 0))
    expect_false('miss' %in% colnames(descript(mtcars)))

    # user-defined funs without 'miss' unaffected
    funs <- get_descriptFuns()[c('n', 'mean')]
    expect_identical(colnames(descript(dat, funs=funs)), c('VARIABLE', 'n', 'mean'))
})

test_that('descript vector input', {

    set.seed(1234)
    IQ <- round(rnorm(100, mean=100, sd=15))
    ret <- descript(IQ)
    expect_s3_class(ret, 'tbl_df')
    expect_equal(nrow(ret), 1L)
    expect_identical(as.character(ret$VARIABLE), 'IQ')
    expect_equal(unlist(ret[1, stat_names], use.names=FALSE), unname(ref_stats(IQ)))
    expect_equal(plain(IQ |> descript()), plain(ret))

    # label is the deparsed argument
    lst <- list(score = IQ)
    expect_identical(as.character(descript(lst$score)$VARIABLE), 'lst$score')

    # NAs
    ret <- descript(c(IQ, NA))
    expect_equal(ret$n, 100)
    expect_equal(ret$miss, 1)

    # one-column data.frame keeps its own name; matrices use column names
    expect_identical(as.character(descript(mtcars['mpg'])$VARIABLE), 'mpg')
    mat <- as.matrix(mtcars[1:3])
    expect_identical(as.character(descript(mat)$VARIABLE), colnames(mat))
    expect_equal(stat_mat(descript(mat)), unname(t(sapply(mtcars[1:3], ref_stats))))
})

test_that('descript custom funs', {

    library(SimDesign)

    funs <- get_descriptFuns()
    sfuns <- funs[c('n', 'mean', 'sd')]
    ret <- descript(fmtcars, funs=sfuns)
    expect_identical(colnames(ret), c('VARIABLE', 'n', 'mean', 'sd'))
    expect_equal(stat_mat(ret, c('n', 'mean', 'sd')),
                 unname(t(sapply(fmtcars[qvars], ref_stats)))[, c(1, 2, 5)])

    funs2 <- c(sfuns,
               trim_20 = \(x) mean(x, trim=.2, na.rm=TRUE),
               P_25 = \(x) quantile(x, .25, na.rm=TRUE),
               P_75 = \(x) quantile(x, .75, na.rm=TRUE))
    ret <- descript(fmtcars, funs=funs2)
    expect_identical(colnames(ret), c('VARIABLE', names(funs2)))
    expect_equal(ret$trim_20, unname(sapply(fmtcars[qvars], mean, trim=.2)))
    expect_equal(ret$P_25, unname(sapply(fmtcars[qvars], quantile, .25)))
    expect_equal(ret$P_75, unname(sapply(fmtcars[qvars], quantile, .75)))

    # single function
    ret <- descript(fmtcars, funs=funs['median'])
    expect_identical(colnames(ret), c('VARIABLE', 'median'))
    expect_equal(ret$median, unname(sapply(fmtcars[qvars], median)))

    # custom funs also respected when grouping
    ret <- fmtcars |> group_by(cyl) |> select(mpg) |> descript(funs=funs2)
    expect_identical(colnames(ret), c('cyl', 'VARIABLE', names(funs2)))
    expect_equal(ret$P_25, unname(sapply(split(fmtcars$mpg, fmtcars$cyl), quantile, .25)))
})

test_that('descript errors', {

    expect_error(descript(data.frame(VARIABLE=1:3, y=2:4)),
                 'df cannot contain the name VARIABLE')
    expect_error(descript(fmtcars[c('cyl', 'am')]),
                 'Quantitative variable subset failed')
    expect_error(descript(factor(c('a', 'b'))),
                 'Quantitative variable subset failed')
    expect_error(descript(mtcars, discrete=TRUE),
                 'There are no discrete variables')
})

test_that('descript discrete variables', {

    ret <- descript(fmtcars, discrete=TRUE)
    expect_true(inherits(ret, 'bybye'))
    expect_true(isTRUE(attr(ret, 'discrete')))
    expect_identical(names(ret), c('cyl', 'vs', 'am'))   # quantitative vars omitted
    expect_identical(dimnames(ret), list(VARIABLE = c('cyl', 'vs', 'am')))
    expect_identical(as.integer(dim(ret)), 3L)
    for(v in names(ret)){
        tab <- table(fmtcars[[v]])
        expect_identical(rownames(ret[[v]]), names(tab))
        expect_identical(ret[[v]]$count, as.integer(tab))
        expect_equal(ret[[v]]$proportion, as.numeric(prop.table(tab)))
        expect_equal(sum(ret[[v]]$proportion), 1)
        expect_equal(sum(ret[[v]]$count), nrow(fmtcars))
    }

    # character vectors are treated like factors
    chr <- fmtcars
    chr[] <- lapply(chr, function(x) if(is.factor(x)) as.character(x) else x)
    ret_chr <- descript(chr, discrete=TRUE)
    expect_identical(names(ret_chr), names(ret))
    for(v in names(ret))
        expect_equal(ret_chr[[v]], ret[[v]])

    # missing categories are tallied under <NA>
    f <- factor(c('a', 'b', 'a', NA))
    ret <- descript(f, discrete=TRUE)
    expect_identical(names(ret), 'f')
    expect_identical(rownames(ret$f), c('a', 'b', '<NA>'))
    expect_identical(ret$f$count, c(2L, 1L, 1L))
    expect_equal(ret$f$proportion, c(.5, .25, .25))

    # printing labels each block with its variable
    out <- capture.output(print(descript(fmtcars, discrete=TRUE)))
    expect_true(any(grepl('VARIABLE: cyl', out, fixed=TRUE)))
    expect_true(any(grepl('VARIABLE: am', out, fixed=TRUE)))
})

test_that('descript grouped, organised by VARIABLE', {

    # one grouping variable
    ret <- fmtcars |> group_by(cyl) |> descript()
    expect_true(inherits(ret, 'bybye'))
    expect_true(inherits(ret, 'by'))
    expect_identical(names(ret), qvars)   # group variable and factors excluded
    expect_identical(dimnames(ret), list(VARIABLE = qvars))
    for(v in qvars){
        expect_s3_class(ret[[v]], 'tbl_df')
        expect_identical(colnames(ret[[v]]), c('cyl', 'VARIABLE', stat_names))
        expect_identical(as.character(ret[[v]]$cyl), c('4', '6', '8'))
        expect_true(all(ret[[v]]$VARIABLE == v))
        expect_equal(sum(ret[[v]]$n), nrow(fmtcars))
        expect_equal(plain(ret[[v]]), ref_grouped(fmtcars, v, 'cyl'))
    }

    # two grouping variables; rows follow group_by() ordering (first key slowest)
    ret <- fmtcars |> group_by(cyl, am) |> select(mpg, wt) |> descript()
    expect_identical(names(ret), c('mpg', 'wt'))
    for(v in c('mpg', 'wt')){
        expect_identical(colnames(ret[[v]]), c('cyl', 'am', 'VARIABLE', stat_names))
        expect_equal(plain(ret[[v]]), ref_grouped(fmtcars, v, c('cyl', 'am')))
    }
    ret <- fmtcars |> group_by(am, cyl) |> select(mpg, wt) |> descript()
    for(v in c('mpg', 'wt'))
        expect_equal(plain(ret[[v]]), ref_grouped(fmtcars, v, c('am', 'cyl')))

    # arrange() reorganises afterwards
    ret <- fmtcars |> group_by(am, cyl) |> select(mpg) |> descript() |> arrange(cyl, am)
    expect_equal(plain(ret)[c('cyl', 'am')],
                 plain(ref_grouped(fmtcars, 'mpg', c('cyl', 'am')))[c('cyl', 'am')])
    expect_equal(stat_mat(ret), stat_mat(ref_grouped(fmtcars, 'mpg', c('cyl', 'am'))))

    # group combinations that are empty (cyl 8 x vs 1) are simply absent
    expect_equal(sum(with(fmtcars, table(cyl, vs)) == 0), 1L)
    ret <- fmtcars |> group_by(cyl, vs) |> select(mpg) |> descript()
    expect_equal(nrow(ret), 5L)
    expect_equal(plain(ret), ref_grouped(fmtcars, 'mpg', c('cyl', 'vs')))

    # numeric and character grouping variables
    ret <- mtcars |> group_by(gear) |> select(mpg) |> descript()
    expect_equal(plain(ret), ref_grouped(mtcars, 'mpg', 'gear'))
    chr <- fmtcars
    chr$cyl <- as.character(chr$cyl)
    ret <- chr |> group_by(cyl) |> select(mpg) |> descript()
    expect_equal(plain(ret), ref_grouped(fmtcars, 'mpg', 'cyl'))

    # row order should not matter
    set.seed(1234)
    idx <- sample(nrow(fmtcars))
    ret1 <- fmtcars |> group_by(cyl, am) |> select(mpg) |> descript()
    ret2 <- fmtcars[idx, ] |> group_by(cyl, am) |> select(mpg) |> descript()
    expect_equal(plain(ret1), plain(ret2))
})

test_that('descript single variable returns summarise()-like tibble', {

    one <- fmtcars |> group_by(cyl) |> select(mpg) |> descript()
    expect_s3_class(one, 'tbl_df')
    expect_false(inherits(one, 'bybye'))
    multi <- fmtcars |> group_by(cyl) |> descript()
    expect_equal(plain(one), plain(multi$mpg))

    one <- fmtcars |> group_by(cyl, am) |> select(mpg) |> descript()
    expect_s3_class(one, 'tbl_df')
    multi <- fmtcars |> group_by(cyl, am) |> descript()
    expect_equal(plain(one), plain(multi$mpg))
    expect_equal(plain(one), ref_grouped(fmtcars, 'mpg', c('cyl', 'am')))

    # ungrouped single variable: same as the corresponding row of the full table
    expect_equal(plain(fmtcars |> select(mpg) |> descript()),
                 plain(descript(fmtcars))[1, ], check.attributes=FALSE)
})

test_that('descript by_group and collapse are consistent with default output', {

    gb <- fmtcars |> group_by(cyl, am)
    groups <- c('cyl', 'am')
    ref <- canon(ref_grouped(fmtcars, qvars, groups), groups, qvars)

    byvar <- descript(gb)
    bygrp <- descript(gb, by_group=TRUE)
    coll <- descript(gb, collapse=TRUE)

    # by VARIABLE, by group, and collapsed all describe the same cells
    expect_equal(canon(flatten_by_variable(byvar), groups, qvars), ref)
    expect_equal(canon(flatten_by_group(bygrp), groups, qvars), ref)
    expect_equal(canon(coll, groups, qvars), ref)

    # by_group structure
    expect_true(inherits(bygrp, 'bybye'))
    expect_identical(names(dimnames(bygrp)), groups)
    expect_identical(dimnames(bygrp), list(cyl = c('4', '6', '8'),
                                           am = c('automatic', 'manual')))
    expect_identical(as.integer(dim(bygrp)), c(3L, 2L))
    for(i in seq_along(bygrp)){
        expect_identical(colnames(bygrp[[i]]), c('VARIABLE', stat_names))
        expect_identical(as.character(bygrp[[i]]$VARIABLE), qvars)
    }

    # collapse structure
    expect_s3_class(coll, 'tbl_df')
    expect_false(inherits(coll, 'bybye'))
    expect_identical(colnames(coll), c('cyl', 'am', 'VARIABLE', stat_names))
    expect_equal(nrow(coll), 6L * length(qvars))
    expect_equal(sum(coll$n[coll$VARIABLE == 'mpg']), nrow(fmtcars))

    # single grouping variable
    coll <- fmtcars |> group_by(cyl) |> descript(collapse=TRUE)
    expect_equal(canon(coll, 'cyl', qvars),
                 canon(ref_grouped(fmtcars, qvars, 'cyl'), 'cyl', qvars))
    # VARIABLE is a factor whose levels are alphabetical (not dataset order),
    # so arrange(VARIABLE) groups rows alphabetically; groups stay in order
    expect_identical(levels(coll$VARIABLE), sort(qvars))
    ord <- coll |> arrange(VARIABLE)
    expect_identical(as.character(ord$VARIABLE), rep(sort(qvars), each=3L))
    expect_identical(as.character(ord$cyl), rep(c('4', '6', '8'), times=length(qvars)))
    sel <- coll |> select(cyl, VARIABLE, n, mean)
    expect_identical(colnames(sel), c('cyl', 'VARIABLE', 'n', 'mean'))

    # by_group = TRUE (no collapse) with empty combinations (cyl 8 x vs 1)
    gb2 <- fmtcars |> group_by(cyl, vs)
    ref2 <- canon(ref_grouped(fmtcars, qvars, c('cyl', 'vs')), c('cyl', 'vs'), qvars)
    expect_equal(canon(flatten_by_group(descript(gb2, by_group=TRUE)), c('cyl', 'vs'), qvars), ref2)
    expect_equal(canon(flatten_by_variable(descript(gb2)), c('cyl', 'vs'), qvars), ref2)

    # ungrouped: collapse/by_group are no-ops
    expect_equal(plain(fmtcars |> descript(collapse=TRUE)), plain(descript(fmtcars)))
    expect_equal(plain(fmtcars |> descript(by_group=TRUE)), plain(descript(fmtcars)))
})

test_that('descript select() method on grouped output', {

    full <- fmtcars |> group_by(cyl) |> descript()
    ret <- full |> select(VARIABLE, n, mean)
    expect_true(inherits(ret, 'bybye'))
    expect_identical(names(ret), names(full))
    expect_identical(dimnames(ret), dimnames(full))
    for(v in names(full)){
        expect_identical(colnames(ret[[v]]), c('VARIABLE', 'n', 'mean'))
        expect_equal(ret[[v]]$mean, full[[v]]$mean)
    }

    ret <- fmtcars |> group_by(cyl) |> select(mpg) |> descript() |> select(VARIABLE, n, mean)
    expect_identical(colnames(ret), c('VARIABLE', 'n', 'mean'))
    expect_equal(ret$mean, full$mpg$mean)
})

test_that('descript missing values within groups', {

    dat <- fmtcars
    dat[c(1, 5, 9), 'mpg'] <- NA
    ret <- dat |> group_by(cyl) |> descript()
    ref <- ref_grouped(dat, qvars, 'cyl')
    for(v in qvars)
        expect_equal(stat_mat(ret[[v]]), stat_mat(ref[ref$VARIABLE == v, ]))
    # 'miss' is present in every cell's output once any value is missing
    expect_true(all(sapply(ret, function(x) 'miss' %in% colnames(x))))
    expect_equal(ret$mpg$miss + ret$mpg$n, as.numeric(table(dat$cyl)))
    expect_equal(sum(ret$mpg$miss), 3)

    # no missing values anywhere: 'miss' omitted in every cell
    ret <- fmtcars |> group_by(cyl) |> descript()
    expect_false(any(sapply(ret, function(x) 'miss' %in% colnames(x))))

    # rows with missing grouping values are excluded (unlike dplyr::summarise)
    g <- fmtcars
    g$cyl[c(2, 3)] <- NA
    ret <- g |> group_by(cyl) |> select(mpg) |> descript()
    expect_identical(as.character(ret$cyl), c('4', '6', '8'))
    expect_equal(sum(ret$n), nrow(g) - 2L)
    expect_equal(plain(ret), ref_grouped(g, 'mpg', 'cyl'))
})

test_that('descript discrete variables with groups', {

    ret <- fmtcars |> group_by(cyl) |> descript(discrete=TRUE)
    expect_true(inherits(ret, 'bybye'))
    expect_identical(names(ret), c('vs', 'am'))   # group variable excluded
    expect_identical(dimnames(ret), list(VARIABLE = c('vs', 'am')))
    for(v in names(ret)){
        expect_identical(names(ret[[v]]), c('COUNTS', 'PROPORTIONS'))
        counts <- table(fmtcars[[v]], fmtcars$cyl)
        expect_identical(as.vector(ret[[v]]$COUNTS), as.vector(counts))
        expect_identical(dimnames(ret[[v]]$COUNTS),
                         setNames(list(levels(fmtcars[[v]]), levels(fmtcars$cyl)), c(v, 'cyl')))
        expect_equal(sum(ret[[v]]$COUNTS), nrow(fmtcars))
        expect_equal(as.vector(ret[[v]]$PROPORTIONS), as.vector(round(prop.table(counts), 3)))
        expect_equal(sum(ret[[v]]$PROPORTIONS), 1, tolerance=.005)   # 3-decimal rounding
    }

    # margin: row (1) and column (2) proportions
    for(m in 1:2){
        ret <- fmtcars |> group_by(cyl) |> descript(discrete=TRUE, margin=m)
        for(v in names(ret)){
            counts <- table(fmtcars[[v]], fmtcars$cyl)
            expect_equal(as.vector(ret[[v]]$PROPORTIONS),
                         as.vector(round(prop.table(counts, m), 3)))
            expect_equal(as.vector(apply(ret[[v]]$PROPORTIONS, m, sum)),
                         rep(1, dim(counts)[m]), tolerance=.005)
        }
    }

    # two grouping variables -> 3-way tables
    ret <- fmtcars |> group_by(cyl, am) |> descript(discrete=TRUE)
    expect_identical(names(ret), 'vs')
    counts <- table(fmtcars$vs, fmtcars$cyl, fmtcars$am)
    expect_identical(as.vector(ret$vs$COUNTS), as.vector(counts))
    expect_identical(as.integer(dim(ret$vs$COUNTS)), c(2L, 3L, 2L))
    expect_equal(sum(ret$vs$COUNTS), nrow(fmtcars))

    # collapse is irrelevant to discrete output but should not change it
    expect_identical(fmtcars |> group_by(cyl) |> descript(discrete=TRUE, collapse=TRUE),
                     fmtcars |> group_by(cyl) |> descript(discrete=TRUE))
})


test_that('descript collapse with empty group cells', {

    skip('Known issue: collapse=TRUE fails when any by() cell is empty (sapply(out, nrow) returns a list when a cell is NULL)')

    library(SimDesign)

    # empty combination (cyl 8 x vs 1)
    groups <- c('cyl', 'vs')
    ret <- fmtcars |> group_by(cyl, vs) |> select(mpg, wt) |> descript(collapse=TRUE)
    ref <- ref_grouped(fmtcars, c('mpg', 'wt'), groups)
    expect_equal(canon(ret, groups, c('mpg', 'wt')), canon(ref, groups, c('mpg', 'wt')))

    # unused factor level
    u <- fmtcars
    u$cyl <- factor(u$cyl, levels=c('4', '6', '8', '10'))
    ret <- u |> group_by(cyl) |> descript(collapse=TRUE)
    expect_identical(sort(unique(as.character(ret$cyl))), c('4', '6', '8'))
    expect_equal(nrow(ret), 3L * length(qvars))
})

test_that('descript discrete with groups and character variables', {

    skip('Known issue: grouped discrete=TRUE only picks up factors, not character vectors (ungrouped discrete=TRUE includes both)')

    library(SimDesign)

    chr <- fmtcars
    chr$am <- as.character(chr$am)
    chr$vs <- as.character(chr$vs)
    ret <- chr |> group_by(cyl) |> descript(discrete=TRUE)
    ref <- fmtcars |> group_by(cyl) |> descript(discrete=TRUE)
    expect_identical(names(ret), names(ref))
    for(v in names(ref))
        expect_equal(as.vector(ret[[v]]$COUNTS), as.vector(ref[[v]]$COUNTS))
})

test_that('descript grouped discrete printing labels variables', {

    skip('Known issue: grouped discrete=TRUE output lacks the "discrete" attribute, so print.bybye() omits "VARIABLE: <name>" headers (ungrouped output has them)')

    library(SimDesign)

    out <- capture.output(print(fmtcars |> group_by(cyl) |> descript(discrete=TRUE)))
    expect_true(any(grepl('VARIABLE: vs', out, fixed=TRUE)))
    expect_true(any(grepl('VARIABLE: am', out, fixed=TRUE)))
})
