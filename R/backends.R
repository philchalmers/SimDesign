# Ways of running the replications of one design row.
#
# run_replications() picks the backend. Each backend evaluates FUN(X[[i]], ...) for every
# element of X and returns the results as a list in the order of X. The arguments of FUN
# are prepared once, in Analysis(), and reach every backend unchanged through the dots.
#
# Each element of X is a list with a replication index and the .Random.seed to start that
# replication from (see row_streams()), and the backends leave the random numbers alone. With
# control = list(replication_streams = FALSE), or without a seed, X holds only the indices.

# With .load_balance the workers receive the replications in many small chunks, taking a new
# chunk whenever they finish one (this is not possible on a cluster from
# mirai::make_cluster(), see balanced_daemons()). This requires replications that bring their own random numbers
run_replications <- function(X, FUN, ..., .cl = NULL, .useFuture = FALSE, .progress = FALSE,
                             .load_balance = FALSE)
{
    .load_balance <- .load_balance && is.list(X)
    if(.useFuture) backend_future(X, FUN, ..., .load_balance=.load_balance)
    else if(is.null(.cl)) backend_serial(X, FUN, ..., .progress=.progress)
    else if(is(.cl, 'SimDesign_daemons'))
        backend_daemons(X, FUN, ..., .cl=.cl, .progress=.progress)
    else if(.load_balance && !is(.cl, 'miraiCluster')) backend_balanced(X, FUN, ..., .cl=.cl, .progress=.progress)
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

# For clusters made by the parallel package
backend_balanced <- function(X, FUN, ..., .cl, .progress)
{
    chunks <- split_chunks(X, length(.cl) * chunks_per_worker(...))
    if(.progress){
        pb <- pbapply::startpb(0, length(X))
        on.exit(pbapply::closepb(pb), add = TRUE)
        # a chunk is only sent once a worker is free, so all but length(.cl) of the chunks
        # before it are complete
        done <- cumsum(lengths(chunks))
        chunks <- structure(chunks, class='SimDesign_chunks', on_send=function(i)
            if(i > length(.cl)) pbapply::setpb(pb, done[i - length(.cl)]))
    }
    ret <- parallel::clusterApplyLB(.cl, chunks, run_chunk, FUN, ..., .run=new_run_id())
    if(.progress) pbapply::setpb(pb, length(X))
    join_chunks(ret)
}

# For the mirai daemons made by balanced_daemons()
backend_daemons <- function(X, FUN, ..., .cl, .progress)
{
    run <- new_run_id()
    chunks <- split_chunks(X, length(.cl) * 25)
    # the inputs are sent once to every daemon, after which a chunk is only its random streams
    on_every_daemon(.cl, set_run_inputs, inputs=list(FUN, ...), run=run)
    on.exit(on_every_daemon(.cl, set_run_inputs, inputs=NULL, run=NULL), add = TRUE)
    if(.progress){
        pb <- pbapply::startpb(0, length(X))
        on.exit(pbapply::closepb(pb), add = TRUE)
        done <- cumsum(lengths(chunks))
    }
    tasks <- lapply(chunks, \(chunk) mirai::mirai(.fun(.chunk, .run), .compute=attr(.cl, 'profile'),
        .args=list(.fun=run_chunk_stored, .chunk=chunk, .run=run)))
    ret <- vector('list', length(tasks))
    for(i in seq_along(tasks)){
        value <- mirai::call_mirai(tasks[[i]])$data
        if(mirai::is_error_value(value))
            stop('a worker failed with: ', as.character(value), call.=FALSE)
        ret[i] <- list(value)
        if(.progress) pbapply::setpb(pb, done[i])
    }
    join_chunks(ret)
}

split_chunks <- function(X, n)
    lapply(parallel::splitIndices(length(X), min(length(X), n)), \(i) X[i])

join_chunks <- function(ret)
{
    failed <- Find(\(x) is(x, 'SimDesign_chunk_error'), ret)
    if(!is.null(failed)) stop(failed$message, call.=FALSE)
    do.call(c, ret)
}

new_run_id <- function()
{
    .SIMDENV$run_count <- c(.SIMDENV$run_count, 0)[1L] + 1
    paste(Sys.getpid(), as.numeric(Sys.time()), .SIMDENV$run_count)
}

# Evaluated on the workers. A worker that had an error skips its remaining chunks of this run,
# as the design row is terminated anyway. The chunks are handed out in order, so the first
# error among the chunks is the one that a serial run would stop at
run_chunk <- function(chunk, FUN, ..., .run)
{
    if(identical(.SIMDENV$failed_run, .run)) return(NULL)
    tryCatch(lapply(chunk, FUN, ...), error=function(e){
        .SIMDENV$failed_run <- .run
        structure(list(message=conditionMessage(e)), class='SimDesign_chunk_error')
    })
}

set_run_inputs <- function(inputs, run)
{
    .SIMDENV$run_inputs <- inputs
    .SIMDENV$run_inputs_id <- run
    invisible(NULL)
}

run_chunk_stored <- function(chunk, run)
{
    stopifnot(identical(.SIMDENV$run_inputs_id, run))
    do.call(run_chunk, c(list(chunk), .SIMDENV$run_inputs, list(.run=run)), quote=TRUE)
}

# The inputs in the dots are sent along with every chunk, so use fewer chunks when these are
# large (e.g., because of fixed_objects)
chunks_per_worker <- function(..., most = 10, least = 2)
{
    MB <- as.numeric(utils::object.size(list(...))) / 1024^2
    max(least, floor(most / max(1, MB)))
}

# clusterApplyLB() extracts element i when it sends it to a worker
#' @exportS3Method "[[" SimDesign_chunks
`[[.SimDesign_chunks` <- function(x, i)
{
    attr(x, 'on_send')(i)
    unclass(x)[[i]]
}

#### mirai daemons
#
# The nodes of mirai::make_cluster() are not tied to a process: whatever node a chunk is sent
# to, the processes receive the chunks in turn, also when they are still busy. Daemons with a
# dispatcher do balance the load, but are not a cluster that the parallel package can use, so
# the few operations required are defined here

# names used in the expressions that are sent to the daemons
utils::globalVariables(c('.fun', '.chunk', '.run', '.inputs'))

balanced_daemons <- function(ncores)
{
    profile <- paste('SimDesign', new_run_id())
    mirai::daemons(ncores, dispatcher=TRUE, cleanup=FALSE, .compute=profile)
    structure(seq_len(ncores), profile=profile, class='SimDesign_daemons')
}

stop_daemons <- function(cl) mirai::daemons(0L, .compute=attr(cl, 'profile'))

on_every_daemon <- function(cl, fun, ...)
{
    tasks <- mirai::everywhere(do.call(.fun, .inputs, quote=TRUE),
                               .args=list(.fun=fun, .inputs=list(...)),
                               .min=length(cl), .compute=attr(cl, 'profile'))
    for(task in tasks){
        value <- mirai::call_mirai(task)$data
        if(mirai::is_error_value(value))
            stop('a worker failed with: ', as.character(value), call.=FALSE)
    }
    invisible(NULL)
}

assign_globals <- function(objects) list2env(objects, envir=globalenv())

# parallel::clusterExport(), also for daemons
export_to_workers <- function(cl, names, envir)
{
    if(!length(names)) return(invisible(NULL))
    if(is(cl, 'SimDesign_daemons'))
        on_every_daemon(cl, assign_globals, objects=mget(names, envir=envir, inherits=TRUE))
    else parallel::clusterExport(cl=cl, names, envir=envir)
    invisible(NULL)
}

backend_future <- function(X, FUN, ..., .load_balance)
{
    p <- progressr::progressor(along = X)
    future.apply::future_lapply(X, with_function_lists(FUN), ..., p=p,
                                future.seed=if(is.list(X)) NULL else TRUE,
                                future.scheduling=if(.load_balance) chunks_per_worker(..., most=25) else 1)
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

# The random streams of one design row. The row's L'Ecuyer-CMRG stream is cut into
# sub-streams: the first is for prepare(), the next ones for replications 1, 2, ..., and the
# last for summarise() and the bootstrap. Replication r gets the same sub-stream however many
# replications there are, so adding replications keeps the earlier ones.
row_streams <- function(seed, replications)
{
    if(!is.list(seed)) seed <- genSeeds(iseed=seed)
    state <- prepare <- seed[[1L]]
    if(length(state) != 7L)
        stop('seed must contain integers or come from genSeeds(). To use other .Random.seed ',
             'states set control = list(replication_streams = FALSE)', call.=FALSE)
    streams <- vector('list', replications)
    for(r in seq_len(replications))
        streams[[r]] <- state <- parallel::nextRNGSubStream(state)
    list(prepare=prepare, replications=streams,
         summarise=parallel::nextRNGSubStream(state))
}

# Remember the session's RNG kind and state; the returned function puts them back
capture_RNG <- function()
{
    kind <- RNGkind()
    state <- get0('.Random.seed', envir=globalenv(), inherits=FALSE)
    function(){
        RNGkind(kind[1L], kind[2L], kind[3L])
        if(is.null(state)) rm('.Random.seed', envir=globalenv())
        else assign('.Random.seed', state, envir=globalenv())
        invisible(NULL)
    }
}
