#' Compute univariate descriptive statistics
#'
#' Function returns univariate data summaries for each variable supplied. For presentation
#' purposes, discrete and continuous variables are treated separately, the former of which
#' reflects count/proportion information while the ladder are supplied to a (customizable) list
#' of univariate summary functions. As such, quantitative/continuous variable
#' information is kept distinct in the output, while discrete variables (e.g.,
#' \code{factors} and \code{character} vectors) are returned by using the
#' \code{discrete} argument. When applicable a \code{"VARIABLE"} column will be included in the
#' output to indicate which variable is being summarised on the respective row.
#'
#' The purpose of this function is to provide
#' a more pipe-friendly API for selecting and subsetting variables using the
#' \code{dplyr} syntax, where conditional statistics are evaluated
#' internally using the \code{\link{by}} function (when multiple variables are
#' to be summarised). As a special case,
#' if only a single variable is being summarised then the canonical output
#' from \code{dplyr::summarise} will be returned.
#'
#' \emph{Conditioning}: As the function is intended to support
#' pipe-friendly code specifications, conditioning/group subset
#' specifications are declared using \code{\link[dplyr]{group_by}}
#' and subsequently passed to \code{descript}.
#'
#' Finally, should more verbs be required for data manipulation the \code{dplyr}
#' package should be attached or indexed so that any missing verbs can be used
#' directly.
#'
#' @param df typically a \code{data.frame} or \code{tibble}-like structure
#'  containing the variables of interest, though \code{vector} objects
#'  can be supplied as well.
#'
#'  Note that \code{factor} and \code{character} vectors will be treated as
#'  discrete observations, and by default are omitted from the computation
#'  of the quantitative descriptive statistics specified in \code{funs}. However,
#'  setting \code{discrete = TRUE} will provide count-type information for these
#'  discrete variables, in which case arguments to \code{funs} are ignored
#'
#' @param collapse logical; should the result be returned as a list output
#'   structured using \code{\link{by}} or as a \code{tibble}?
#'   Default is \code{FALSE}
#'
#' @param funs functions to apply when \code{discrete = FALSE}. Can be modified
#'  by the user to include or exclude further functions, however each supplied
#'  function must return a scalar. Use \code{get_discreteFuns()} to return
#'  the full list of functions, which may then be augmented or subsetted
#'  based on the user's requirements. Default descriptive statistic returned are:
#'
#'  \describe{
#'   \item{\code{n}}{number of non-missing observations}
#'   \item{\code{miss}}{number of missing observations (dropped by default if no missing present)}
#'   \item{\code{mean}}{mean}
#'   \item{\code{trim}}{trimmed mean (10\%)}
#'   \item{\code{median}}{median}
#'   \item{\code{sd}}{standard deviation}
#'   \item{\code{IQR}}{interquartile range}
#'   \item{\code{skew}}{skewness (from \code{e1701})}
#'   \item{\code{kurt}}{kurtosis (from \code{e1071})}
#'   \item{\code{min}}{minimum}
#'   \item{\code{max}}{maximum}
#'  }
#'
#'  Note that by default the \code{na.rm} behavior is set to \code{TRUE}
#'  in each function call
#'
#' @param discrete logical; include summary statistics for \code{discrete}
#'  variables only? If \code{TRUE} then only count and proportion
#'  information for the discrete variables will be returned, and \code{by_group} will automatically
#'  be set to \code{TRUE}. For greater flexibility
#'  in creating cross-tabulated count/proportion information see \code{\link{xtabs}}
#'
#' @param margin matched argument passed to \code{\link{prop.table}} for marginal
#'  proportion output (1 = row, 2 = column, etc)
#'
#' @param by_group logical; when \code{group_by()} were used to define the conditioning levels,
#'   should the output from \code{by()} be organized by these group levels or by variable
#'   names? Only applicable when more than one variable is being described
#'
#' @param drop.miss logical; if no missing values in the dataset should the element
#'   \code{'miss'} be removed from the \code{fun} list?
#'
#' @importFrom e1071 skewness kurtosis
#'
#' @return a \code{tibble} with one row per variable (and group) and one column per summary function.
#'   When several variables are summarised by group, or when \code{discrete = TRUE}, a list-like object
#'   with one table per variable is returned instead, unless \code{collapse = TRUE}. \code{get_descriptFuns()}
#'   returns the default list of summary functions
#'
#' @export
#'
#' @seealso \code{\link[dplyr]{summarise}}, \code{\link[dplyr]{group_by}},
#'   \code{\link[dplyr]{select}}, \code{\link{xtabs}}
#'
#' @examples
#'
#' data(mtcars)
#'
#' if(FALSE){
#'   # run the following to see behavior with NA values in dataset
#'   mtcars[sample(1:nrow(mtcars), 3), 'cyl'] <- NA
#'   mtcars[sample(1:nrow(mtcars), 5), 'mpg'] <- NA
#' }
#'
#' fmtcars <- within(mtcars, {
#' 	cyl <- factor(cyl)
#' 	am <- factor(am, labels=c('automatic', 'manual'))
#' 	vs <- factor(vs)
#' })
#'
#' # with and without factor variables
#' mtcars |> descript()
#' fmtcars |> descript()               # factors/discrete vars omitted
#' fmtcars |> descript(discrete=TRUE)  # discrete variables only
#'
#' # usual pipe chaining
#' fmtcars |> select(mpg, wt) |> descript()
#' fmtcars |> subset(mpg > 20) |> select(mpg, wt) |> descript()
#'
#' # conditioning with group_by(), printing across each variable
#' fmtcars |> group_by(cyl) |> descript()
#' fmtcars |> group_by(cyl, am) |> descript()
#' fmtcars |> group_by(cyl, am) |> select(mpg, wt) |> descript()
#'
#' # arrange() can be used to organize results after
#' fmtcars |> group_by(cyl, am) |> select(mpg) |> descript()
#' fmtcars |> group_by(am, cyl) |> select(mpg) |> descript() |> arrange(cyl, am)
#'
#' # same, but formatting output by group instead of VARIABLE
#' fmtcars |> group_by(cyl) |> descript(by_group=TRUE)
#'
#' # discrete variables also work with group_by()
#' fmtcars |> descript(discrete=TRUE)
#' fmtcars |> group_by(cyl) |> descript(discrete=TRUE)
#' fmtcars |> group_by(am) |> descript(discrete=TRUE)
#' fmtcars |> group_by(cyl, am) |> descript(discrete=TRUE)
#'
#' # express proportions as row (1) or column (2) marginals (or higher)
#' fmtcars |> group_by(cyl) |> descript(discrete=TRUE, margin = 1)
#' fmtcars |> group_by(cyl) |> descript(discrete=TRUE, margin = 2)
#'
#' # with single variables, typical dplyr::summarise() output returned
#' fmtcars |> select(mpg) |> descript()
#' fmtcars |> group_by(cyl) |> select(mpg) |> descript()
#' fmtcars |> group_by(cyl, am) |> select(mpg) |> descript()
#'
#' # if you want a tibble from the list of information instead
#' fmtcars |> group_by(cyl) |> descript(collapse=TRUE)
#' fmtcars |> group_by(cyl) |> descript(collapse=TRUE) |> arrange(VARIABLE)
#' fmtcars |> group_by(am, cyl) |> select(mpg, wt) |> descript(collapse=TRUE)
#' fmtcars |> group_by(am, cyl) |> select(mpg, wt) |>
#'   descript(collapse=TRUE) |> arrange(VARIABLE)
#'
#' # post-extraction (if you don't mind doing the extra computations
#' #   and extracting afterword)
#' fmtcars |> descript() |> select(VARIABLE, n, mean)
#' fmtcars |> select(mpg) |> descript() |> select(VARIABLE, n, mean)
#' fmtcars |> group_by(cyl) |> select(mpg) |> descript() |>
#'   select(VARIABLE, n, mean)
#' fmtcars |> group_by(cyl, am) |> descript() |> select(VARIABLE, n, mean)
#' fmtcars |> group_by(cyl) |> descript(collapse=TRUE) |>
#'   select(cyl, VARIABLE, n, mean)
#'
#' # only compute a subset of summary statistics
#' funs <- get_descriptFuns()
#' sfuns <- funs[c('n', 'mean', 'sd')] # subset
#' fmtcars |> descript(funs=sfuns) # only n, miss, mean, and sd
#'
#' # add a new functions (20% trimmed mean, and 25/75th quantile for IQR)
#' funs2 <- c(sfuns,
#'            trim_20 = \(x) mean(x, trim=.2, na.rm=TRUE),
#'            P_25= \(x) quantile(x, .25, na.rm=TRUE),
#'            P_75= \(x) quantile(x, .75, na.rm=TRUE))
#' fmtcars |> descript(funs=funs2)
#'
#' # function works on vectors as well
#' IQ <- rnorm(100, mean=100, sd=15) |> round()
#' descript(IQ)
#'
descript <- function(df, funs=get_descriptFuns(), margin = NULL,
                     by_group=FALSE, discrete=FALSE, collapse=FALSE,
                     drop.miss = TRUE)
{
    discrete.fun <- function(x){
        tab <- table(x, useNA = "ifany")
        ret <- data.frame(count=as.integer(tab),
                          proportion=as.numeric(prop.table(tab)))
        nms <- names(tab)
        nms[is.na(nms)] <- '<NA>'
        rownames(ret) <- factor(nms)
        ret
    }

    objname <- NULL
    if(!is.data.frame(suppressMessages(df))){
        objname <- deparse(substitute(df))
        df <- as.data.frame(df)
        if(ncol(df) == 1)
            colnames(df) <- objname
    }

    if(drop.miss){
        pick <- colnames(df)
        if(length(dplyr::group_keys(df)))
            pick <- pick[!(pick %in% colnames(dplyr::group_keys(df)))]
        if(!any(is.na(df[,pick, drop=FALSE])) && !is.null(funs$miss))
            funs$miss <- NULL
    }

    if(any(colnames(df) == 'VARIABLE'))
        stop('df cannot contain the name VARIABLE', call.=FALSE)

    if(collapse || discrete) by_group <- TRUE

    if(length(dplyr::group_keys(df)) && discrete){
        groupkeys <- na.omit(dplyr::group_keys(df))
        gnames <- colnames(groupkeys)
        vars <- colnames(df)
        vars <- vars[!(vars %in% colnames(groupkeys)) & sapply(df, \(x) is.factor(x) || is.character(x))]
        ret <- lapply(vars, \(x){
            form <- sprintf("~ %s + %s", x, paste0(gnames, collapse='+'))
            xtab <- xtabs(as.formula(form), data = df)
            list(COUNTS=xtab, PROPORTIONS=round(prop.table(xtab, margin=margin),3))
        })
        attr(ret, 'dim') <- length(vars)
        attr(ret, 'dimnames') <- list(VARIABLE=vars)
        attr(ret, 'discrete') <- TRUE
        class(ret) <- c('bybye', 'by')
        return(ret)

    }

    if(length(dplyr::group_keys(df)) && !by_group){
        groupkeys <- na.omit(dplyr::group_keys(df))
        vars <- colnames(df)
        vars <- vars[!(vars %in% colnames(groupkeys)) & !sapply(df, is.factor) &
                         !sapply(df, is.character)]
        if(length(vars) > 1){
            ret <- vector('list', length(vars))
            names(ret) <- vars
            for(i in 1:length(vars)){
                df0 <- df[c(colnames(groupkeys), vars[i])]
                ret[[i]] <- descript(df0, funs=funs, discrete=discrete,
                                     by_group=TRUE, drop.miss=FALSE)
            }
            attr(ret, 'dim') <- length(vars)
            attr(ret, 'dimnames') <- list(VARIABLE=vars)
            class(ret) <- c('bybye', 'by')
            return(ret)
        }
    }

    if(length(dplyr::group_keys(df))){
        groupkeys <- na.omit(dplyr::group_keys(df))
        indices <- colnames(groupkeys)
        group <- as.list(df[indices])
        df <- dplyr::ungroup(df)
        pick <- setdiff(colnames(df), names(group))
        df <- df[ ,pick,drop=FALSE]
        out <- suppressWarnings(by(df, group, descript, funs=funs,
                                   discrete=discrete, simplify=FALSE, drop.miss=FALSE))
        class(out) <- c('bybye', class(out))
        first <- Find(Negate(is.null), out)  # first non-empty cell
        if(!discrete && !is.null(first) && nrow(first) == 1){
            ord <- do.call(order, rev(unname(as.list(groupkeys))))  # by() cell order
            res <- do.call(rbind, out)
            out <- dplyr::bind_cols(groupkeys, res[order(ord), , drop=FALSE])
        }
        if(collapse){
            nms <- expand.grid(attr(out, 'dimnames'))
            each <- vapply(out, function(x) if(is.null(x)) 0L else nrow(x), integer(1L))
            nms <- nms[rep(1:nrow(nms), times=each), , drop=FALSE]
            tmp <- lapply(out, dplyr::as_tibble)
            tmp2 <- as.data.frame(bind_rows(tmp, .id='id'))
            tmp2$id <- NULL
            out <- dplyr::as_tibble(data.frame(nms, tmp2))
        }
        if(by_group)
            attr(out, 'discrete') <- TRUE
        return(out)
    }

    dfnms <- colnames(df)
    pick <- !sapply(df, \(x) is(x, 'factor') || is(x, 'character'))
    if(discrete){
        if(all(pick))
            stop('There are no discrete variables in the dataset provided', call.=FALSE)
        df <- df[ ,!pick, drop=FALSE]
        funs <- discrete.fun
    } else {
        if(!any(pick))
            stop('Quantitative variable subset failed', call.=FALSE)
        if(sum(pick) < ncol(df)){
            df <- df[ ,pick, drop=FALSE]
        }
    }
    nmsout <- names(funs)
    retfull <- vector('list', ncol(df))
    for(j in 1:ncol(df)){
        if(is.list(funs)){
            out <- vector('list', length(funs))
            for(i in 1:length(funs))
                out[[i]] <- sapply(df[,j, drop=FALSE], funs[[i]])
            ret <- if(!discrete) do.call(c, out) else out
        } else {
            ret <- lapply(df[,j, drop=FALSE], funs)
        }
        if(!discrete)
            names(ret) <- nmsout
        else ret <- ret[[1]]
        retfull[[j]] <- ret
    }
    if(!discrete){
        retfull <- do.call(rbind, retfull)
        ret <- data.frame(VARIABLE=factor(colnames(df)), retfull) |> dplyr::as_tibble()
    } else {
        ret <- retfull
        names(ret) <- colnames(df)
        class(ret) <- 'bybye'
        attr(ret, 'dim') <- length(ret)
        attr(ret, 'discrete') <- TRUE
        attr(ret, 'dimnames') <- list(VARIABLE = colnames(df))
    }
    ret
}

#' @export
#' @rdname descript
get_descriptFuns <- function(){
    list(n        = function(x) sum(!is.na(x)),
         miss     = function(x) ifelse(any(is.na(x)), sum(is.na(x)), NA),
         mean     = function(x) mean(x, na.rm=TRUE),
         trim     = function(x) mean(x, trim=.1, na.rm=TRUE),
         median   = function(x) median(x, na.rm=TRUE),
         sd       = function(x) sd(x, na.rm=TRUE),
         IQR      = function(x) IQR(x, na.rm=TRUE),
         skew     = function(x) e1071::skewness(x, na.rm=TRUE),
         kurt     = function(x) e1071::kurtosis(x, na.rm=TRUE),
         min      = function(x) min(x, na.rm=TRUE),
         max      = function(x) max(x, na.rm=TRUE))
}

#' @export
print.bybye <- function (x, ..., vsep)
{
    # copied and modified from base::print.by
    d <- dim(x)
    dn <- dimnames(x)
    dnn <- names(dn)
    is_discrete <- !is.null(attr(x, 'discrete'))
    if (missing(vsep))
        vsep <- paste0('\n', strrep("-", 0.75 * getOption("width")), '\n')
    lapply(X = seq_along(x), FUN = function(i, x, vsep, ...) {
        if (i != 1L && !is.null(vsep))
            cat(vsep, "\n")
        if(is_discrete){
            ii <- i - 1L
            for (j in seq_along(dn)) {
                iii <- ii%%d[j] + 1L
                ii <- ii%/%d[j]
                cat(dnn[j], ": ", dn[[j]][iii], "\n\n", sep = "")
            }
        }
        print(x[[i]], ...)
    }, x, vsep, ...)
    invisible(x)
}

#' @export
select.bybye <- function(.data, ...){
    out <- lapply(.data, function(.d) dplyr::select(.d, ...))
    .data[] <- out
    .data
}

#' @export
#' @importFrom dplyr select
dplyr::select

#' @export
#' @importFrom dplyr group_by
dplyr::group_by

#' @export
#' @importFrom dplyr arrange
dplyr::arrange
