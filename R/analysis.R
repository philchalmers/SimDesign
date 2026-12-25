Analysis <- function(Functions, condition, condition.row, replications, fixed_objects, prepare = NULL,
                     load_seed_prepare = NULL, cl, MPI, seed, save,
                     save_results, save_results_out_rootdir, save_results_dirname, max_errors,
                     boot_method, boot_draws, CI, logging,
                     save_seeds, save_seeds_dirname, load_seed, checkpoint = NULL,
                     export_funs, summarise_asis, warnings_as_errors, progress, store_results,
                     allow_na, allow_nan, use_try, stop_on_fatal, store_warning_seeds,
                     include_replication_index, packages, useFuture, multirow,
                     allow_gen_errors, max_time.start, max_time, max_RAM, store_Random.seeds, useGenerate,
                     useAnalyseHandler, save_results_filename = NULL, arrayID = NULL,
                     replication_streams = TRUE, load_balance = FALSE)
{
    # This defines the work-flow for the Monte Carlo simulation given the condition (row in Design)
    #  and number of replications desired

    # from proc.time() to the system clock, which the workers share (see mainsim_maxtime())
    max_time.start <- as.numeric(Sys.time()) - unname(proc.time()[3L] - max_time.start)

    # One random stream per replication, so that results do not depend on where each
    # replication is evaluated. The session's own RNG state is put back on exit
    streams <- NULL
    if(replication_streams && !is.null(seed)){
        restore_RNG <- capture_RNG()
        on.exit(restore_RNG(), add = TRUE)
        streams <- row_streams(seed, replications)
        .GlobalEnv$.Random.seed <- streams$prepare
    }

    # Call prepare function once per condition if provided
    prepare_Random.seed <- NULL
    if(!is.null(prepare)) {
        # Restore seed if debugging prepare
        if(!is.null(load_seed_prepare))
            .GlobalEnv$.Random.seed <- load_seed_prepare

        # Capture seed state before prepare (similar to mainsim line 296)
        prepare_Random.seed <- .GlobalEnv$.Random.seed

        # Save seed to disk if requested
        if(save_seeds){
            filename <- paste0(save_seeds_dirname, '/design-row-', condition$ID, '/prepare-seed')
            dir.create(dirname(file.path(save_results_out_rootdir, filename)),
                       showWarnings = FALSE, recursive = TRUE)
            write(prepare_Random.seed, file.path(save_results_out_rootdir, filename), sep = ' ')
        }

        prep_result <- try(prepare(condition=condition, fixed_objects=fixed_objects), silent=TRUE)

        if(is(prep_result, 'try-error')){
            msg <- sprintf('prepare() failed for condition %i with error: %s',
                           condition$ID,
                           conditionMessage(attr(prep_result, 'condition')))
            if(stop_on_fatal) stop(msg, call.=FALSE)
            # treat as a fatal termination of this row, keeping the seed so
            # that it can be replayed with load_seed_prepare
            ret <- c(FATAL_TERMINATION=msg)
            attr(ret, 'prepare_error_seed') <- prepare_Random.seed
            if(progress)
                message('\nWARNING: Condition terminated because prepare() failed; ',
                        'using NA placeholders. \n\t ', msg)
            return(ret)
        }
        fixed_objects <- prep_result
    }

    # Configure pbapply for non-interactive mode (e.g., SLURM cluster logs)
    if(progress && !interactive()) {
        old_pboptions <- pbapply::pboptions(type = "txt", char = "=", style = 3)
        on.exit(pbapply::pboptions(old_pboptions), add = TRUE)
    }

    if(MPI && !useFuture && !is.null(cl))
        stop('MPI structure no longer supported. Please use the parallel = \"future" approach',
             call. = FALSE)
    reps <- 1L:replications
    if(!is.null(streams))
        reps <- Map(\(index, seed) list(index=index, seed=seed), reps, streams$replications)
    else if(!is.null(seed))
        set_backend_seed(seed, cl=if(useFuture) NULL else cl)
    results <- try(run_checkpointed(reps, checkpoint=checkpoint,
                                    FUN=if(is.finite(max_time)) mainsim_maxtime else mainsim,
                                    condition=condition, condition.row=condition.row,
                                    generate=Functions$generate, analyse=Functions$analyse,
                                    fixed_objects=fixed_objects, load_seed=load_seed,
                                    max_errors=max_errors, save=save, logging=logging,
                                    save_results_out_rootdir=save_results_out_rootdir,
                                    save_seeds=save_seeds, save_seeds_dirname=save_seeds_dirname,
                                    store_Random.seeds=store_Random.seeds,
                                    store_warning_seeds=store_warning_seeds,
                                    warnings_as_errors=warnings_as_errors,
                                    include_replication_index=include_replication_index,
                                    useGenerate=useGenerate, useAnalyseHandler=useAnalyseHandler,
                                    allow_na=allow_na, allow_nan=allow_nan, use_try=use_try,
                                    allow_gen_errors=allow_gen_errors,
                                    max_time.start=max_time.start, max_time=max_time,
                                    .cl=cl, .useFuture=useFuture, .progress=progress,
                                    .load_balance=load_balance),
                   silent=TRUE)
    saved_time <- attr(results, 'saved_time')
    attr(results, 'saved_time') <- NULL
    replication_index <- seq_along(results)
    if(is.finite(max_time)){
        # replications interrupted part way by R.utils::withTimeout() return NULL
        not_timed_out <- vapply(results, \(x) !is.null(x) && !is(x, 'timed_out'),
                                logical(1L))
        if(!all(not_timed_out)){
            warning(sprintf('max_time exceeded; %i replications not evaluated for Design row %i',
                            length(not_timed_out) - sum(not_timed_out), condition.row),
                    call.=FALSE )
            results <- results[not_timed_out]
            replication_index <- which(not_timed_out)
            if(!length(results))
                return(structure(NA, class='SimDesign_row_timed_out'))
        }
    }
    if(is(results, 'try-error')){
        # deal with fatal errors
        if(stop_on_fatal){
            stop(as.character(results))
        } else {
            out <- gsub('\\n', '', as.character(results))
            splt <- strsplit(out, "Last error message was:   ")[[1L]]
            if(splt[1L] == "Error : Invalid object returned from Analyse()")
                stop("Analyse() must return a numeric vector, list, or data.frame", call.=FALSE)
            # errors other than max_errors have no 'Last error message' part
            ret <- c(FATAL_TERMINATION=if(length(splt) > 1L) splt[2L]
                     else sub('^Error[^:]*: *', '', out))
            if(progress)
                message(c('\nWARNING: Condition terminated because of consecutive errors;',
                          ' using NA placeholders. \n\t Last error message was: '),
                        unname(ret))
            return(ret)
        }
    }
    ID <- ifelse(multirow, paste0('-', condition$ID), "")
    if(summarise_asis || store_results){
        tabled_results <- toTabledResults(results)
        if(summarise_asis) return(tabled_results)
    }

    if(store_Random.seeds){
        stored_Random.seeds <- do.call(rbind,
                                       lapply(results, function(x) attr(x, 'current_Random.seed')))
    }
    try_errors <- do.call(c, lapply(results, function(x) attr(x, 'try_errors')))
    try_error_seeds <- do.call(rbind, lapply(results, function(x) attr(x, 'try_error_seeds')))
    try_errors <- if(length(try_errors)){
        table(try_errors[!is.na(try_errors)])
    } else table(try_errors)
    string <- 'Error in analyse\\(dat = simlist, condition = condition, fixed_objects = fixed_objects) : \\n  '
    names(try_errors) <-
        gsub(string, replacement = 'Error : ', names(try_errors))
    warnings <- do.call(c, lapply(results, function(x) attr(x, 'warnings')))
    warnings <- if(length(warnings)){
        table(warnings[!is.na(warnings)])
    } else table(warnings)
    warning_message_seeds <- do.call(rbind, lapply(results, function(x) attr(x, 'warning_message_seeds')))
    for(i in seq_len(length(results)))
        attr(results[[i]], 'try_errors') <- attr(results[[i]], 'warnings') <-
        attr(results[[i]], 'try_error_seeds') <- attr(results[[i]], 'warning_message_seeds') <- NULL
    generate_analyse_times <-
        do.call(rbind, lapply(results, function(x) attr(x, 'generate_analyse_time')))
    colnames(generate_analyse_times) <- c('generate', 'analyse')

    #collect meta simulation statistics (bias, RMSE, type I errors, etc)
    obs_reps <- length(results)
    results <- stackResults(results)
    if(save_results){
        tmp <- ifelse(is.null(save_results_filename), 'results-row', save_results_filename)
        tmpfilename <- paste0(save_results_dirname,
                              sprintf('/%s', tmp), ID)
        tmpcondition <- condition
        tmpcondition$ID <- NULL
        qs2::qd_save(list(condition=tmpcondition, results=results, errors=try_errors,
                     error_seeds=try_error_seeds,
                     warnings=warnings, warning_seeds=warning_message_seeds),
                file.path(save_results_out_rootdir, tmpfilename))
    }
    # summarise() and the bootstrap start from the same state on every backend
    if(!is.null(streams)) .GlobalEnv$.Random.seed <- streams$summarise
    sim_results <- try(Functions$summarise(results=results,
                           condition=condition, fixed_objects=fixed_objects), TRUE)
    if(!use_try){
        if(is(sim_results, 'try-error')){
            on.exit(myundebug(Functions$summarise), add = TRUE)
            debug(Functions$summarise)
            try(Functions$summarise(results=results,
                                condition=condition, fixed_objects=fixed_objects), TRUE)
            myundebug(Functions$summarise)
        }
    }
    sim_results <- sim_results_check(sim_results)
    summarise_list <- attr(sim_results, 'summarise_list')
    ret <- c(sim_results, 'REPLICATIONS'=obs_reps,
             'ERROR: '=clip_names(try_errors),
             'WARNING: '=clip_names(warnings))
    if(boot_method != 'none'){
        # could parallelize, but likely not worth the overhead
        # TODO test whether this works with Summarise() list outputs
        CIs <- SimBoot(results, summarise=Functions$summarise,
                       condition=condition, fixed_objects=fixed_objects,
                       boot_method=boot_method,
                       boot_draws=boot_draws, CI=CI)
        ret <- c(ret, CIs)
    }
    attr(ret, 'error_seeds') <- try_error_seeds
    attr(ret, 'warning_seeds') <- warning_message_seeds
    attr(ret, 'summarise_list') <- summarise_list

    if(store_results){
        attr(ret, 'full_results') <- tabled_results
        if(include_replication_index)
            attr(ret, 'replication_index') <- replication_index
    }
    if(store_Random.seeds){
        attr(ret, 'stored_Random.seeds') <- stored_Random.seeds
        # Store prepare seed information
        if(!is.null(prepare)) {
            attr(ret, 'prepare_Random.seed') <- prepare_Random.seed
        }
    }
    attr(ret, 'generate_analyse_times') <- generate_analyse_times
    attr(ret, 'saved_time') <- saved_time
    ret
}
