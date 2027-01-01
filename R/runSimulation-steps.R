# The steps of runSimulation(), in the order in which it uses them: input checks, cluster
# set-up, resuming, the loop over the design rows, and assembly of the returned object.
#
# Anything that needs on.exit() (clusters, RNGkind(), debug()) or missing() stays in
# runSimulation() itself, as does locating the calling environments.

#### input checks

# Check the names in the control and save_details lists and fill in the defaults that depend
# on other inputs
check_control <- function(control, save_details, replications, verbose)
{
    if(length(control)){
        stopifnot("Argument(s) to control list invalid"=
                      all(names(control) %in% valid_control.list()))
    }
    if(length(save_details)){
        stopifnot("Argument(s) to save_details list invalid"=
                      all(names(save_details) %in% valid_save_details.list()))
        size <- save_details$checkpoint
        stopifnot("save_details$checkpoint must be a single number of replications"=
                      is.null(size) || (is.numeric(size) && length(size) == 1L &&
                                            !is.na(size) && size >= 1))
        if(!is.null(size) && isFALSE(control$replication_streams))
            stop('save_details$checkpoint requires control$replication_streams = TRUE', call.=FALSE)
    }
    if(is.null(control$use_mirai)) control$use_mirai <- TRUE
    if(!requireNamespace("mirai", quietly = TRUE)) control$use_mirai <- FALSE
    if(is.null(control$global_fun_level)) control$global_fun_level <- 2
    if(is.null(control$useAnalyseHandler)) control$useAnalyseHandler <- TRUE
    if(is.null(control$logging)) control$logging <- "none"
    if(is.null(control$replication_streams)) control$replication_streams <- TRUE
    stopifnot("control$replication_streams must be TRUE or FALSE"=
                  isTRUE(control$replication_streams) || isFALSE(control$replication_streams))
    stopifnot("control$load_balance must be TRUE or FALSE"=
                  is.null(control$load_balance) || isTRUE(control$load_balance) ||
                  isFALSE(control$load_balance))
    if(all(replications < 3L)){
        if(verbose)
            message('save, stop_on_fatal, and print_RAM flags disabled for testing purposes')
        control$print_RAM <- FALSE
        if(is.null(control$stop_on_fatal))
            control$stop_on_fatal <- TRUE
    }
    if(!verbose) control$print_RAM <- FALSE
    control
}

# Values of the control list elements, using the documented default where one is absent
control_flags <- function(control)
{
    value <- function(name, default)
        ifelse(is.null(control[[name]]), default, control[[name]])
    if(!is.null(control$include_replication_index) &&
       !is.null(control$include_reps))
        stop('Please only use one replication index flag', call.=FALSE)
    if(!is.null(control$include_reps))
        control$include_replication_index <- control$include_reps
    list(save_seeds = value('save_seeds', FALSE),
         store_Random.seeds = value('store_Random.seeds', FALSE),
         store_warning_seeds = value('store_warning_seeds', FALSE),
         warnings_as_errors = value('warnings_as_errors', FALSE),
         allow_na = value('allow_na', FALSE),
         allow_nan = value('allow_nan', FALSE),
         print_RAM = value('print_RAM', TRUE),
         stop_on_fatal = value('stop_on_fatal', FALSE),
         max_time = sbatch_time2sec(value('max_time', Inf)),
         max_RAM = sbatch_RAM2bytes(value('max_RAM', Inf)),
         type = if(is.null(control$type))
             ifelse(.Platform$OS.type == 'windows', 'PSOCK', 'FORK') else control$type,
         include_replication_index = value('include_replication_index', FALSE))
}

# generate/analyse supplied as a list. Returns either the one function that debug asks for
# (single), or all of the functions compiled (all)
check_function_list <- function(funs, name, debug)
{
    if(debug %in% c('all', name))
        stop(sprintf('debug input not supported when %s is a list', name), call.=FALSE)
    if(any(debug == names(funs)))
        return(list(single=funs[[which(debug == names(funs))]], debug=name))
    for(i in 1L:length(funs))
        funs[[i]] <- compiler::cmpfun(funs[[i]])
    list(all=funs, debug=debug)
}

check_user_functions <- function(Functions, prepare)
{
    if(!is.null(prepare)){
        if(!is.function(prepare))
            stop('prepare must be a function', call. = FALSE)
        if(!all(c('condition', 'fixed_objects') %in% names(formals(prepare))))
            stop('Function arguments for prepare are not correct. Must include: condition, fixed_objects', call. = FALSE)
    }
    for(i in names(Functions)){
        truefms <- switch(i,
                          generate  = c('condition', 'fixed_objects'),
                          analyse = c('dat', 'condition', 'fixed_objects'),
                          summarise = c('results', 'condition', 'fixed_objects'))
        if(!all(truefms %in% names(formals(Functions[[i]]))))
            stop(paste0('Function arguments for ', i, ' are not correct.'), call. = FALSE)
    }
    invisible(NULL)
}

# Where the files go, given the save_details input
file_locations <- function(save_details, filename)
{
    files <- save_details[c('compname', 'safe', 'out_rootdir', 'tmpfilename',
                            'save_results_dirname', 'save_results_filename',
                            'save_seeds_dirname', 'checkpoint')]
    names(files) <- c('compname', 'safe', 'out_rootdir', 'tmpfilename',
                      'save_results_dirname', 'save_results_filename', 'save_seeds_dirname',
                      'checkpoint')
    if(is.null(files$compname)) files$compname <- Sys.info()['nodename']
    if(is.null(files$safe)) files$safe <- TRUE
    if(is.null(files$out_rootdir)) files$out_rootdir <- '.'
    else dir.create(files$out_rootdir, showWarnings=FALSE)
    if(is.null(files$tmpfilename))
        files$tmpfilename <- paste0('SIMDESIGN-TEMPFILE_', files$compname)
    if(is.null(files$save_results_dirname))
        files$save_results_dirname <-
            if(!is.null(filename)) paste0(filename, '-results_', files$compname)
            else paste0('SimDesign-results_', files$compname)
    if(is.null(files$save_seeds_dirname))
        files$save_seeds_dirname <-
            if(!is.null(filename)) paste0(filename, '-seeds_', files$compname)
            else paste0('SimDesign-seeds_', files$compname)
    if(!is.null(filename)) files$filename <- gsub('\\.rds', '', filename)
    files
}

# load_seed inputs: a .Random.seed state, the name of a file with one, or a tibble column
# from SimExtract(). Padding added by pad_seeds() is removed
read_seed <- function(seed)
{
    if(is.character(seed))
        seed <- as.integer(scan(seed, sep = ' ', quiet = TRUE))
    if(is(seed, 'tbl'))
        seed <- as.integer(as.data.frame(seed)[,1])
    unpad_seed(seed)
}

# The length of .Random.seed depends on the generator, which differs between design rows run
# in this session (e.g., via not_parallel) and rows run on a cluster. To store the seeds as
# columns of one table the shorter ones are padded with NAs
pad_seeds <- function(seeds)
{
    len <- max(0L, unlist(lapply(seeds, nrow)))
    lapply(seeds, function(x){
        if(is.null(x) || !ncol(x) || nrow(x) == len) return(x)
        x <- as.matrix(x)
        rbind(x, matrix(NA_integer_, len - nrow(x), ncol(x)))
    })
}

# (only L'Ecuyer-CMRG states, of length 7, are ever padded. A longer state may contain a
# genuine NA)
unpad_seed <- function(seed)
{
    if(is.integer(seed) && length(seed) > 7L && all(is.na(seed[-(1L:7L)]))) seed[1L:7L]
    else seed
}

# Whether the package is part of base R. Stored because reading the package description is
# slow relative to the short simulations that SimSolve() evaluates in each iteration
is_base_package <- function(package)
{
    if(is.null(.SIMDENV$is_base_package)) .SIMDENV$is_base_package <- list()
    if(is.null(.SIMDENV$is_base_package[[package]]))
        .SIMDENV$is_base_package[[package]] <-
            identical(utils::packageDescription(package, fields = 'Priority'), 'base')
    .SIMDENV$is_base_package[[package]]
}

# The requested packages plus those attached in this session
needed_packages <- function(packages)
{
    packages <- unique(c(packages, 'SimDesign'))
    otherPkgs <- .packages()
    otherPkgs <- otherPkgs[!vapply(otherPkgs, is_base_package, logical(1L))]
    if(all(otherPkgs != 'future'))
        packages <- unique(c(packages, otherPkgs))
    has_pkg_logical <- grepl("=|>|<", packages)
    if(any(has_pkg_logical))
        packages[has_pkg_logical] <- CheckPackages(packages[has_pkg_logical])
    packages
}

# Check the design (and the inputs that are checked along with it) and add the ID and
# REPLICATION columns that are used internally
check_design <- function(design, replications, debug, analyse_list, include_replication_index)
{
    if(is(design, 'tbl') || is(design, 'tbl_df'))
        design <- as.data.frame(design)
    if(!is(design, 'data.frame'))
        stop('design must be a data.frame or tibble object', call. = FALSE)
    if(any(replications < 1L))
        stop('number of replications must be greater than or equal to 1', call. = FALSE)
    if(!(debug %in% c('none', 'analyse', 'generate', 'summarise', 'all', 'error')))
        stop('debug input is not valid', call. = FALSE)
    if(analyse_list && debug == 'analyse')
        stop(c('debug = \"analyse" not supported when functions are a list. Please place a browser()',
             " in the respective function location that you are trying to debug"), call.=FALSE)
    if(any(names(design) == 'REPLICATION')){
        stop("REPLICATION is a reserved keyword in the design object. Please use another name",
             call.=FALSE)
    } else if(include_replication_index){
        design <- data.frame(REPLICATION=integer(nrow(design)), design)
    }
    if(!any(names(design) == 'ID')){
        design <- data.frame(ID=1L:nrow(design), design)
    } else stopifnot(length(unique(design$ID)) == nrow(design))
    design
}

find_globals <- function(funs)
{
    funs <- Filter(Negate(is.null), funs)
    unique(unlist(lapply(funs, function(fun)
        codetools::findGlobals(fun, merge=FALSE)[['variables']])))
}

#### cluster set-up

# Make the function lists available to the workers (see combined_Generate() and
# combined_Analyses())
export_function_lists <- function(cl, GENERATE_FUNCTIONS, ANALYSE_FUNCTIONS,
                                  TRY_ALL_ANALYSE, prepare)
{
    if(!is.null(GENERATE_FUNCTIONS))
        export_to_workers(cl, "GENERATE_FUNCTIONS", envir=environment())
    export_to_workers(cl, "ANALYSE_FUNCTIONS", envir=environment())
    export_to_workers(cl, "TRY_ALL_ANALYSE", envir=environment())
    if(!is.null(prepare))
        export_to_workers(cl, "prepare", envir=environment())
    invisible(NULL)
}

# Load the packages on the workers and report versions that differ between them
check_worker_packages <- function(packages, cl, parallel, useFuture)
{
    tmp <- packages[packages != 'SimDesign']
    if(!length(tmp)) tmp <- 'stats'
    if(is(cl, 'SimDesign_daemons')){
        # on this machine, and so with the package versions of this session
        on_every_daemon(cl, load_packages, packages=packages)
        return(invisible(NULL))
    }
    if(!useFuture){
        if(parallel){
            parallel::parSapply(cl, 1L:(length(cl)*2),
                                function(ind, packages) load_packages(packages),
                                packages=packages)
        }
    } else {
        future.apply::future_lapply(1L:(future::nbrOfWorkers()*2),
                                    function(ind, packages) load_packages(packages),
                                    packages=packages)
    }
    for(i in 1L:length(tmp)){
        packs <- if(useFuture){
            try(future.apply::future_lapply(rep(tmp[i], each=future::nbrOfWorkers()*2),
                                        get_packages))
            } else if(parallel){
            try(table(parallel::parSapply(cl, rep(tmp[i], each=length(cl)*2),
                                          get_packages)))
        }
        if(tmp[i] == 'stats') next
        if(length(packs) > 1L)
            message(sprintf('Warning message:\nVersions of %s differ across clusters: %s',
                            tmp[i], paste0(names(packs), collapse = ', ')))
    }
    invisible(NULL)
}

#### resuming and output directories

# Read the temporary file of an interrupted simulation. Returns the completed rows, the row
# to start from, and the file locations with the directories that simulation was using
resume_rows <- function(design, files, resume.row, verbose, new_seed, code, replications)
{
    tempfile <- file.path(files$out_rootdir, files$tmpfilename)
    if(verbose && is.na(resume.row))
        message(sprintf(c('Resuming simulation from %s file. ',
                          '\nIf not intended, use SimClean() prior to calling runSimulation()'),
                        tempfile))

    Result_list <- SimRead(tempfile)
    # re-attach the stored replication results kept in per-row files
    for(j in seq_along(Result_list)){
        rowfile <- file.path(files$out_rootdir, tmp_rowfile(files$tmpfilename, j))
        if(!is.null(Result_list[[j]]) && file.exists(rowfile))
            attr(Result_list[[j]], 'full_results') <- qs2::qd_read(rowfile)
    }
    SimDesign_names <- attr(Result_list, 'SimDesign_names')
    seed <- attr(Result_list, 'seed')
    if(unname(SimDesign_names['design_names']) !=
       paste0(colnames(design), collapse=';'))
        stop('design names are not the same upon resuming simulation.', call.=FALSE)
    if(nrow(design) != length(Result_list)){
        if(nrow(design) < length(Result_list))
            Result_list <- Result_list[1L:nrow(design)]
        else if(nrow(design) > length(Result_list)){
            tmp_new <- vector('list', nrow(design))
            names(tmp_new) <- 1L:nrow(design)
            tmp_new[1L:length(Result_list)] <- Result_list
            Result_list <- tmp_new
        }
        # dropped when changing the number of rows
        attr(Result_list, 'SimDesign_names') <- SimDesign_names
    }
    pick_tmp <- min(c(which(sapply(Result_list, is.null)), nrow(design)))
    if(pick_tmp > 1)                 # TODO 2nd test can throw false positives
        if(any(colnames(Result_list[[pick_tmp - 1]]) == 'FATAL_TERMINATION' |
               grepl('reached elapsed time limit', colnames(Result_list[[pick_tmp - 1]]))))
            pick_tmp <- pick_tmp - 1

    start <- ifelse(is.na(resume.row), pick_tmp, resume.row)
    check_completed_rows(Result_list[seq_len(start - 1L)], design=design, seed=new_seed, code=code,
                         replications=replications, tempfile=tempfile)

    strip_root <- function(x){
        root <- paste0(files$out_rootdir, '/')
        x <- unname(x)
        if(startsWith(x, root)) substring(x, nchar(root) + 1L) else x
    }
    files$save_results_dirname <- strip_root(SimDesign_names['save_results_dirname'])
    files$save_seeds_dirname <- strip_root(SimDesign_names['save_seeds_dirname'])
    list(Result_list=Result_list, files=files, seed=seed,
         start=start)
}

# The functions as text, to compare them between R sessions. Ignores comments and formatting
function_code <- function(fun)
{
    if(is.null(fun)) return(NULL)
    if(is.list(fun)) return(lapply(fun, function_code))
    deparse(as.list(fun), control=c('keepNA', 'keepInteger', 'digits17'))
}

# Stored with every completed row
row_inputs <- function(i, design, seed, code, replications)
    list(condition=as.list(design[i, , drop=FALSE]), seed=seed[i], code=code,
         replications=replications[i])

# Compare the completed rows of an interrupted simulation with the current inputs
check_completed_rows <- function(Result_list, design, seed, code, replications, tempfile)
{
    changed <- lapply(seq_along(Result_list), function(i){
        old <- attr(Result_list[[i]], 'inputs')
        if(is.null(old)) return(NULL)   # not completed, or from an earlier version
        new <- row_inputs(i, design=design, seed=seed, code=code, replications=replications)
        same <- \(x, y) isTRUE(all.equal(x, y, tolerance=0, check.attributes=FALSE))
        c(if(!same(old$condition, new$condition)) 'design',
          if(!is.null(seed) && !same(old$seed, new$seed)) 'seed',
          if(!same(old$replications, new$replications)) 'replications',
          names(code)[!mapply(identical, old$code[names(code)], code)])
    })
    rows <- \(what) paste0(which(vapply(changed, \(x) what %in% x, logical(1L))), collapse=',')
    if('design' %in% unlist(changed))
        stop(sprintf(paste0('The design has changed for row(s) %s, which were already completed in the ',
                            'simulation to resume (%s).\nUse the original design, or SimClean() to ',
                            'start a new simulation'), rows('design'), tempfile), call.=FALSE)
    for(what in unique(unlist(changed)))
        warning(sprintf('Design row(s) %s were completed earlier with a different %s%s, and were not evaluated again',
                        rows(what), what,
                        if(what %in% names(code)) ' function' else if(what == 'replications') ' input' else ''),
                call.=FALSE)
    invisible(NULL)
}

# Append a number to dirname until it does not exist yet
unused_dirname <- function(dirname, out_rootdir, verbose)
{
    tmp <- dirname
    count <- 1L
    while(dir.exists(file.path(out_rootdir, dirname))) {
        dirname <- paste0(tmp, '_', count)
        count <- count + 1L
    }
    if(tmp != dirname && verbose)
        message(sprintf('%s already exists; using %s directory instead',
                        file.path(out_rootdir, tmp),
                        file.path(out_rootdir, dirname)))
    dirname
}

setup_results_dir <- function(files, resuming, start, verbose)
{
    if(!resuming) {
        if(files$safe && is.null(files$save_results_filename))
            files$save_results_dirname <- unused_dirname(files$save_results_dirname,
                                                         files$out_rootdir, verbose=verbose)
        dir.create(file.path(files$out_rootdir, files$save_results_dirname), showWarnings=FALSE)
    }
    if(is.null(files$save_results_filename) &&
       !(length(dir(file.path(files$out_rootdir, files$save_results_dirname))) %in%
         c(start - 1L, start)))
        stop('save_results_dirname not starting from correct location according to tempfile',
             call.=FALSE)
    files
}

setup_seeds_dir <- function(files, resuming, verbose)
{
    if(!resuming) {
        if(files$safe)
            files$save_seeds_dirname <- unused_dirname(files$save_seeds_dirname,
                                                       files$out_rootdir, verbose=verbose)
        dir.create(file.path(files$out_rootdir, files$save_seeds_dirname))
    }
    files
}

#### loop over the design rows

# Evaluate the rows of the design in turn. analyse_row(i, condition) evaluates row
# i. Returns Result_list with these rows filled in and, when max_time or max_RAM ended the
# loop early, which rows to keep. A row from SimSolve() is returned as the SimSolve element
run_rows <- function(analyse_row, design, rows, Result_list, replications, summarise,
                     fixed_objects, was_tibble, summarise_asis, SimSolveRun, store_results,
                     code, seed, save, save_seeds, files, print_RAM, max_RAM, max_time, TIME0,
                     notification, notifier, verbose, progress)
{
    memory_used <- character(nrow(design)+1L)
    if(print_RAM)
        memory_used[1L] <- RAM_used()
    if(is.finite(max_RAM)){
        tmp <- RAM_used(format = FALSE)
        max_RAM <- max_RAM - tmp
        if(max_RAM < 0)
            stop(sprintf('max_RAM must be higher than %s. Please increase', RAM_used()), call.=FALSE)
    }
    resume_note <- if(save) ' Call runSimulation() again with the same inputs to resume.' else ''
    terminated_early <- row_timed_out <- FALSE
    raw_info <- list() # for the notifications when there is no summarise()
    stored_time <- 0
    for(i in rows){
        time0 <- proc.time()[3L]
        condition <- if(was_tibble) dplyr::as_tibble(design[i,]) else design[i,]
        if(!summarise_asis) stored_time <- row_times(Result_list)
        if(verbose)
            print_progress(i, nrow(design), stored_time=stored_time,
                           replications=replications[i],
                           RAM=memory_used[i], progress=progress, condition=condition)
        if(save_seeds)
            dir.create(file.path(files$out_rootdir,
                                 paste0(files$save_seeds_dirname, '/design-row-', i)),
                       showWarnings = FALSE)
        result <- analyse_row(i, condition=condition)
        if(is(result, 'SimDesign_row_timed_out')){
            terminated_early <- row_timed_out <- TRUE
            break
        }
        if(summarise_asis){
            issues <- attr(result, 'issues')
            attr(result, 'issues') <- NULL
            Result_list[[i]] <- result
            time1 <- proc.time()[3L]
            stored_time <- stored_time + (time1 - time0)
            raw_info[[length(raw_info) + 1L]] <-
                data.frame(as.list(c(SIM_TIME=unname(time1 - time0), issues)),
                           check.names=FALSE)
        } else {
            if(SimSolveRun)
                return(list(SimSolve=SimSolve_value(result, condition=condition,
                                                    replications=replications[i],
                                                    summarise=summarise,
                                                    fixed_objects=fixed_objects)))
            Result_list[[i]] <- as_result_row(result, design_row=design[i, ],
                                              store_results=store_results)
            Result_list[[i]]$COMPLETED <- date()
            time1 <- proc.time()[3L]
            Result_list[[i]]$SIM_TIME <- time1 - time0 + sum(attr(result, 'saved_time'))
            if(save){
                attr(Result_list[[i]], 'inputs') <-
                    row_inputs(i, design=design, seed=seed, code=code, replications=replications)
                save_tempfile(Result_list, row=i, files=files)
                remove_checkpoints(files, row=i)
            }
        }

        if(notification == "condition") {
            notify_single_or_list(
                notifier = notifier,
                event = "condition",
                event_data = list(
                    condition = design[i, ],
                    result = if(summarise_asis) raw_info[[length(raw_info)]]
                        else Result_list[[i]],
                    total = nrow(design)
                )
            )
        }

        if(print_RAM)
            memory_used[i+1L] <- RAM_used()
        if(nrow(design) > 1L && i < nrow(design)){
            exceeded <- if((time1 - TIME0) > max_time) 'max_time'
                else if(is.finite(max_RAM) && RAM_used(format = FALSE) > max_RAM) 'max_RAM'
                else NULL
            if(!is.null(exceeded)){
                warning(sprintf('%s exceeded; returning the %i completed design row(s) of %i.%s',
                                exceeded, i, nrow(design), resume_note), call.=FALSE)
                terminated_early <- TRUE
                break
            }
        }
    }
    keep <- seq_len(nrow(design))
    if(terminated_early){
        # rows that started but could not evaluate any replication are dropped
        if(row_timed_out){
            Result_list[i] <- list(NULL)
            i <- i - 1L
            warning(sprintf('max_time exceeded; returning the %i completed design row(s) of %i.%s',
                            i, nrow(design), resume_note), call.=FALSE)
            if(i == 0L)
                stop('max_time exceeded before any replication was evaluated', call.=FALSE)
        }
        keep <- seq_len(i)
        Result_list <- Result_list[keep]
    }
    list(Result_list=Result_list, memory_used=memory_used[keep + 1L],
         terminated_early=terminated_early, keep=keep, raw_info=raw_info)
}

# Number of errors and warnings with each message, from the results of the replications
count_issues <- function(results)
{
    count <- function(what, label){
        msgs <- unlist(lapply(results, attr, which=what, exact=TRUE))
        msgs <- table(msgs[!is.na(msgs)])
        if(!length(msgs)) return(NULL)
        setNames(as.integer(msgs), strtrim(paste0(label, ':  ', names(msgs)), width=150L))
    }
    c(count('try_errors', 'ERROR'), count('warnings', 'WARNING'))
}

# The information about the complete simulation that notifications use, given the
# execution time, errors and warnings of each row
notification_totals <- function(raw_info)
{
    info <- as.data.frame(dplyr::bind_rows(raw_info))
    ret <- info[ , 'SIM_TIME', drop=FALSE]
    for(what in c('ERROR', 'WARNING')){
        msgs <- info[ , startsWith(names(info), paste0(what, ':')), drop=FALSE]
        if(!ncol(msgs)) next
        ret[[paste0(what, 'S')]] <- rowSums(msgs, na.rm=TRUE)
        attr(ret, paste0(what, '_msg')) <- msgs
    }
    ret
}

# One row of the final table, with the seeds, times, etc, from Analysis() as attributes
as_result_row <- function(result, design_row, store_results)
{
    ret <- data.frame(design_row, as.list(result), check.names=FALSE)
    if(store_results)
        attr(ret, 'full_results') <- attr(result, 'full_results')
    attr(ret, 'Random.seeds') <- attr(result, 'stored_Random.seeds')
    for(name in c('error_seeds', 'warning_seeds', 'summarise_list', 'prepare_Random.seed',
                  'prepare_error_seed', 'generate_analyse_times', 'replication_index'))
        attr(ret, name) <- attr(result, name)
    ret
}

# What SimSolve() needs from a row: the estimate, and summarise() per replication
SimSolve_value <- function(result, condition, replications, summarise, fixed_objects)
{
    full_results <- attr(result, 'full_results')
    summary_results <- sapply(1L:replications, function(i){
        summarise(condition=condition,
                  results=if(!is.data.frame(full_results) &&
                             is.list(full_results)) full_results[i]
                          else full_results[i, , drop=FALSE],
                  fixed_objects=fixed_objects)
    })
    list(value=result[1L], summary_results=summary_results)
}

# Update the temporary file. The replication results of each row go in a file of their own
save_tempfile <- function(Result_list, row, files)
{
    full_results <- attr(Result_list[[row]], 'full_results')
    if(!is.null(full_results))
        save_atomic(full_results,
                    file.path(files$out_rootdir, tmp_rowfile(files$tmpfilename, row)),
                    save=qs2::qd_save)
    for(j in seq_along(Result_list))
        if(!is.null(Result_list[[j]]))
            attr(Result_list[[j]], 'full_results') <- NULL
    save_atomic(Result_list, file.path(files$out_rootdir, files$tmpfilename), save=qs2::qd_save)
}

# A temporary file without any rows, so that a run can be resumed before its first row is done
start_tempfile <- function(Result_list, files)
{
    remove_tempfiles(files)
    save_atomic(Result_list, file.path(files$out_rootdir, files$tmpfilename), save=qs2::qd_save)
}

remove_tempfiles <- function(files)
{
    tempfile <- file.path(files$out_rootdir, files$tmpfilename)
    if(file.exists(tempfile)) file.remove(tempfile)
    # by name rather than by row, as the design may have had more rows before resuming
    rowfiles <- dir(files$out_rootdir)
    rowfiles <- rowfiles[startsWith(rowfiles, tmp_rowfile(files$tmpfilename, ''))]
    if(length(rowfiles)) file.remove(file.path(files$out_rootdir, rowfiles))
    invisible(NULL)
}

row_times <- function(Result_list)
    do.call(c, lapply(Result_list, function(x) x$SIM_TIME))

#### final assembly

# Output when summarise is not supplied: the replication results themselves
assemble_raw_results <- function(Result_list, design)
{
    design$ID <- design$REPLICATION <- NULL
    if(is(Result_list[[1L]], 'data.frame') || is(Result_list[[1L]], 'matrix')){
        nms <- c(colnames(design), colnames(Result_list[[1L]]))
        for(i in seq_len(length(Result_list)))
            Result_list[[i]] <- as.data.frame(cbind(design[i,], Result_list[[i]],
                                                    row.names = NULL))
        ret <- quiet(dplyr::bind_rows(Result_list))
        colnames(ret) <- nms
        if(any(nms == "dummy_run"))
            ret <- ret[ ,nms != "dummy_run", drop=FALSE]
        return(dplyr::as_tibble(ret))
    }
    nms <- colnames(design)
    nms2 <- matrix(character(0L), nrow(design), ncol(design))
    for(i in 1L:ncol(design))
        nms2[,i] <- paste0(nms[i], '=', design[,i], if(i < ncol(design)) '; ')
    nms2 <- apply(nms2, 1L, paste0, collapse='')
    names(Result_list) <- nms2
    if(is.list(Result_list[[1L]][[1L]]))
        for(i in seq_len(length(Result_list)))
            attr(Result_list[[i]][[1L]], 'stored_Random.seeds') <-
            attr(Result_list[[i]][[1L]], 'try_errors') <-
            attr(Result_list[[i]][[1L]], 'try_error_seeds') <-
            attr(Result_list[[i]][[1L]], 'warning_seeds') <-
            attr(Result_list[[i]][[1L]], 'summarise_list') <- NULL
    if(nrow(design) == 1L) Result_list <- Result_list[[1L]]
    Result_list
}

# The replication results of all rows, as one tibble when they are rectangular
assemble_stored_results <- function(Result_list, design)
{
    ret <- lapply(Result_list, \(x) attr(x, 'full_results'))
    # fatally terminated rows have no stored results
    first_stored <- Find(Negate(is.null), ret)
    if(is(first_stored, 'data.frame') || is(first_stored, 'matrix')){
        for(i in seq_len(length(ret))){
            if(is.null(ret[[i]])) next
            ret[[i]] <- cbind(design[i,], ret[[i]], row.names=NULL)
            # the design only holds a placeholder for the index of the replication
            index <- attr(Result_list[[i]], 'replication_index')
            if(!is.null(index)) ret[[i]]$REPLICATION <- index
        }
        ret <- dplyr::bind_rows(ret)
        ret$ID <- NULL
        ret <- dplyr::as_tibble(ret)
    }
    ret
}

collect_seeds <- function(Result_list, store_Random.seeds)
{
    from_rows <- function(name) lapply(unname(Result_list), function(x) attr(x, name))
    # one column per error/warning, labelled by design row and message
    as_columns <- function(name){
        seeds <- from_rows(name)
        seeds <- lapply(seq_along(seeds), function(x){
            ret <- seeds[[x]]
            if(length(ret) == 0L || nrow(ret) == 0L) return(NULL)
            rownames(ret) <- paste0("Design_row_", x, '.', 1L:nrow(ret), ": ",
                                    rownames(ret))
            t(ret)
        })
        data.frame(do.call(cbind, pad_seeds(seeds)))
    }
    prepare_error <- Filter(Negate(is.null), from_rows('prepare_error_seed'))
    list(stored_Random.seeds = if(store_Random.seeds) from_rows('Random.seeds'),
         error = as_columns('error_seeds'),
         warning = as_columns('warning_seeds'),
         prepare = from_rows('prepare_Random.seed'),
         prepare_error = if(length(prepare_error)) prepare_error)
}

# The table that is printed: design, summarise() output, bootstrap CIs, then the rest
assemble_table <- function(Result_list, design, replications, seed, memory_used, stop_on_fatal)
{
    summarise_list <- lapply(unname(Result_list), function(x) attr(x, "summarise_list"))
    Final <- dplyr::bind_rows(Result_list)
    FATAL_TERMINATION <- NA
    if(!stop_on_fatal && any(colnames(Final) == 'FATAL_TERMINATION')){
        warning('One or more design rows were fatally terminated. Please inspect/debug row(s): ',
                paste(which(!is.na(Final$FATAL_TERMINATION)), collapse=','), call.=FALSE)
        FATAL_TERMINATION <- Final$FATAL_TERMINATION
    }
    SIM_TIME <- Final$SIM_TIME
    COMPLETED <- Final$COMPLETED
    if(!is.null(Final$REPLICATIONS)) replications <- Final$REPLICATIONS
    Final$SIM_TIME <- Final$ID <- Final$COMPLETED <-
        Final$REPLICATIONS <- Final$REPLICATION <- Final$FATAL_TERMINATION <- NULL
    SUMMARISE <- if(any(!sapply(summarise_list, is.null))){
        summarise_list
    } else rep(NA, nrow(Final))
    Final <- data.frame(Final, FATAL_TERMINATION,
                        REPLICATIONS=replications, SIM_TIME=SIM_TIME,
                        RAM_USED=memory_used,
                        COMPLETED, check.names=FALSE, stringsAsFactors=FALSE)
    if(!all(is.na(SUMMARISE))) Final$SUMMARISE <- SUMMARISE
    if(all(is.na(Final$FATAL_TERMINATION))) Final$FATAL_TERMINATION <- NULL
    if(is.null(Final$SEED)) Final$SEED <- NA
    if(!is.null(seed) && !is.list(seed)) Final$SEED <- seed
    dn <- colnames(design)
    dn <- dn[!(dn %in% c('ID', 'REPLICATION'))]
    ten <- colnames(Final)[grepl('ERROR:', colnames(Final))]
    wen <- colnames(Final)[grepl('WARNING:', colnames(Final))]
    ERROR_msg <- Final[ ,ten, drop=FALSE]
    WARNING_msg <- Final[ ,wen, drop=FALSE]
    colnames(ERROR_msg) <- gsub("ERROR: ." , "ERROR:  ", colnames(ERROR_msg))
    colnames(WARNING_msg) <- gsub("WARNING: ." , "WARNING:  ", colnames(WARNING_msg))
    ERRORS <- as.integer(rowSums(ERROR_msg, na.rm = TRUE))
    WARNINGS <- as.integer(rowSums(WARNING_msg, na.rm = TRUE))
    en <- c('REPLICATIONS', 'SIM_TIME', 'RAM_USED', 'SEED', 'COMPLETED')
    bsen <- colnames(Final)[grepl('BOOT_', colnames(Final))]
    sn <- colnames(Final)[!(colnames(Final) %in% c(dn, en, ten, wen, bsen))]
    Final <- data.frame(Final[ ,c(dn, sn, bsen, en)], ERRORS, WARNINGS,
                                         check.names = FALSE)
    if(is.list(seed)){
        Final$SEED <- NULL
        en <- en[-4L]
    }
    if(all(memory_used == "")) Final$RAM_USED <- NULL
    if(all(ERRORS == 0)) Final$ERRORS <- NULL
    if(all(WARNINGS == 0)) Final$WARNINGS <- NULL
    Final <- dplyr::as_tibble(Final)
    attr(Final, 'design_names') <-
        list(design=dn, sim=sn, bootCI=bsen, extra=en, errors='ERRORS', warnings="WARNINGS")
    attr(Final, "ERROR_msg") <- dplyr::as_tibble(collect_unique(ERROR_msg))
    attr(Final, "WARNING_msg") <- dplyr::as_tibble(collect_unique(WARNING_msg))
    Final
}

package_versions <- function(packages)
{
    if(length(packages) <= 1L) return(NULL)
    pack <- packages[packages != 'SimDesign']
    versions <- character(length(pack))
    for(i in 1L:length(pack))
        versions[i] <- as.character(packageVersion(pack[i]))
    data.frame(packages=pack, versions=versions)
}
