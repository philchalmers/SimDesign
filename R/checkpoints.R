# Saving progress within a design row (save_details$checkpoint).
#
# The replications of a row are evaluated in blocks, and each block is saved in a file next to
# the temporary file. When resuming, only the replications that are not in these files are
# evaluated. As every replication has its own random stream (see row_streams()) this gives the
# results of an uninterrupted run, whatever the size of the blocks was.

checkpoint_filename <- function(files, row, reps = '')
    paste0(tmp_rowfile(files$tmpfilename, row), '-reps-', reps)

checkpoint_files <- function(files, row)
{
    fs <- dir(files$out_rootdir)
    stem <- checkpoint_filename(files, row)
    fs <- fs[startsWith(fs, stem)]
    # (without files that were being written)
    file.path(files$out_rootdir, fs[grepl('^[0-9]+-[0-9]+$', substring(fs, nchar(stem) + 1L))])
}

remove_checkpoints <- function(files, row)
    invisible(file.remove(checkpoint_files(files, row)))

# Save under another name first, so that being killed while saving never leaves half a file
save_atomic <- function(object, file, save = qs2::qs_save)
{
    tmp <- paste0(file, '.tmp')
    save(object, tmp)
    file.rename(tmp, file)
}

# run_replications(X, ...) in blocks of checkpoint$size replications. X holds the index and the
# random stream of each replication
run_checkpointed <- function(X, ..., .progress = FALSE, .useFuture = FALSE, checkpoint = NULL,
                             condition)
{
    if(is.null(checkpoint))
        return(run_replications(X, ..., condition=condition, .progress=.progress,
                                .useFuture=.useFuture))
    saved <- read_checkpoints(X, checkpoint=checkpoint, condition=condition)
    results <- saved$results
    todo <- which(!saved$done)
    # one progress bar for the row, that is updated after each block
    if(.progress && !.useFuture){
        pb <- pbapply::startpb(0, length(X))
        on.exit(pbapply::closepb(pb), add = TRUE)
        pbapply::setpb(pb, sum(saved$done))
    }
    for(block in split(todo, ceiling(seq_along(todo) / checkpoint$size))){
        time0 <- proc.time()[3L]
        ret <- run_replications(X[block], ..., condition=condition, .useFuture=.useFuture)
        results[block] <- ret
        # NULL or timed_out when max_time was reached
        done <- !vapply(ret, \(x) is.null(x) || is(x, 'timed_out'), logical(1L))
        if(any(done)){
            reps <- block[done]
            save_atomic(list(reps=reps, seeds=lapply(X[reps], `[[`, 'seed'),
                             condition=as.list(condition), code=checkpoint$code, results=ret[done],
                             time=unname(proc.time()[3L] - time0)),
                        file.path(checkpoint$files$out_rootdir,
                                  checkpoint_filename(checkpoint$files, checkpoint$row,
                                                      reps=paste0(min(reps), '-', max(reps)))))
        }
        if(.progress && !.useFuture) pbapply::setpb(pb, sum(saved$done) + match(max(block), todo))
        if(!all(done)) break
    }
    attr(results, 'saved_time') <- saved$time
    results
}

# The replications of X that were saved by an earlier run with the same seed and condition
read_checkpoints <- function(X, checkpoint, condition)
{
    results <- vector('list', length(X))
    done <- logical(length(X))
    time <- 0
    differs <- FALSE
    changed <- NULL
    for(file in checkpoint_files(checkpoint$files, checkpoint$row)){
        saved <- qs2::qs_read(file)
        pick <- saved$reps <= length(X)
        if(!identical(saved$condition, as.list(condition)) ||
           !identical(saved$seeds[pick], lapply(X[saved$reps[pick]], `[[`, 'seed'))){
            differs <- TRUE
            file.remove(file)
            next
        }
        if(!is.null(saved$code))
            changed <- union(changed, names(saved$code)[!mapply(identical, saved$code,
                                                                checkpoint$code[names(saved$code)])])
        results[saved$reps[pick]] <- saved$results[pick]
        done[saved$reps[pick]] <- TRUE
        time <- time + saved$time
    }
    if(differs)
        warning(sprintf(paste0('Replications saved for design row %i were not used, because the ',
                               'seed or the design has changed'), checkpoint$row), call.=FALSE)
    if(length(changed))
        warning(sprintf(paste0('The replications saved for design row %i were created with a different %s ',
                               'function, and were not evaluated again. Use SimClean() first to ',
                               'evaluate all of them with the same function'),
                        checkpoint$row, paste0(changed, collapse=' and ')), call.=FALSE)
    if(any(done) && checkpoint$verbose)
        message(sprintf('\nResuming design row %i with %i of %i replications completed',
                        checkpoint$row, sum(done), length(X)))
    list(results=results, done=done, time=time)
}

# Use the seeds of the run that is resumed (stored) for the rows that the runs have in common
resumed_seed <- function(seed, stored, rows = seq_along(seed))
{
    if(is.null(stored) || is.null(seed) || is.list(seed) != is.list(stored)) return(seed)
    common <- rows[rows <= min(length(seed), length(stored))]
    seed[common] <- stored[common]
    seed
}
