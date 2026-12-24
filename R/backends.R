# Ways of running the replications of one design row.
#
# run_replications() picks the backend. Each backend evaluates FUN(X[[i]], ...) for every
# element of X and returns the results as a list in the order of X. The arguments of FUN
# are prepared once, in Analysis(), and reach every backend unchanged through the dots.

run_replications <- function(X, FUN, ..., .cl = NULL, .useFuture = FALSE, .progress = FALSE)
{
    if(.useFuture) backend_future(X, FUN, ...)
    else if(is.null(.cl)) backend_serial(X, FUN, ..., .progress=.progress)
    else backend_cluster(X, FUN, ..., .cl=.cl, .progress=.progress)
}

backend_serial <- function(X, FUN, ..., .progress)
{
    if(.progress) pbapply::pblapply(X, FUN, ...)
    else lapply(X, FUN, ...)
}

backend_cluster <- function(X, FUN, ..., .cl, .progress)
{
    if(.progress) pbapply::pblapply(X, FUN, ..., cl=.cl)
    else parallel::parLapply(.cl, X, FUN, ...)
}

backend_future <- function(X, FUN, ...)
{
    p <- progressr::progressor(along = X)
    future.apply::future_lapply(X, with_function_lists(FUN), ..., p=p, future.seed=TRUE)
}

# When generate/analyse are supplied as lists the corresponding function lists are stashed
# in the package-internal .SIMDENV (see runSimulation()) and read back by
# combined_Generate()/combined_Analyses(). The cluster path exports them to the workers via
# clusterExport(), but future workers start from a freshly loaded package whose .SIMDENV is
# empty. Carry the lists along with each future and restore them into the worker's .SIMDENV
# before the replication runs, so the lookup succeeds regardless of the chosen future plan.
with_function_lists <- function(FUN)
{
    GENERATE_FUNCTIONS <- .SIMDENV$GENERATE_FUNCTIONS
    ANALYSE_FUNCTIONS <- .SIMDENV$ANALYSE_FUNCTIONS
    TRY_ALL_ANALYSE <- .SIMDENV$TRY_ALL_ANALYSE
    if(is.null(GENERATE_FUNCTIONS) && is.null(ANALYSE_FUNCTIONS)) return(FUN)
    force(FUN)
    function(...){
        SIMDENV <- utils::getFromNamespace('.SIMDENV', 'SimDesign')
        if(!is.null(GENERATE_FUNCTIONS))
            SIMDENV$GENERATE_FUNCTIONS <- GENERATE_FUNCTIONS
        if(!is.null(ANALYSE_FUNCTIONS)){
            SIMDENV$ANALYSE_FUNCTIONS <- ANALYSE_FUNCTIONS
            SIMDENV$TRY_ALL_ANALYSE <- TRY_ALL_ANALYSE
        }
        FUN(...)
    }
}

# Seed the process(es) that will run the replications: this session when cl is NULL
# (serial and future), otherwise every worker in the cluster
set_backend_seed <- function(seed, cl = NULL)
{
    if(is.null(cl)) set_seed(seed)
    else if(is.list(seed)) clusterSetRNGSubStream(cl=cl, seed=seed)
    else parallel::clusterSetRNGStream(cl=cl, seed)
    invisible(NULL)
}
