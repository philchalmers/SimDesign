#' Run a Monte Carlo simulation given conditions and simulation functions
#'
#' This function runs a Monte Carlo simulation study given a set of predefined simulation functions,
#' design conditions, and number of replications. Results can be saved as temporary files in case of
#' interruptions and may be restored by re-running \code{runSimulation}, provided that the respective temp
#' file can be found in the working directory. \code{runSimulation} supports parallel
#' and cluster computing (with the \code{\link[parallel]{parallel}} and
#' \code{\link[future]{future}} packages; see also
#' \code{\link{runArraySimulation}} for submitting array jobs to HPC clusters),
#' global and local debugging, error handling (including fail-safe
#' stopping when functions fail too often, even across nodes), provides bootstrap estimates of the
#' sampling variability (optional), and automatic tracking of error and warning messages
#' with their associated \code{.Random.seed} states.
#' For convenience, all functions available in the R work-space are exported across all nodes
#' so that they are more easily accessible (however, other R objects are not, and therefore
#' must be passed to the \code{fixed_objects} input to become available across nodes).
#'
#' For an in-depth tutorial of the package please refer to Chalmers and Adkins (2020;
#' \doi{10.20982/tqmp.16.4.p248}).
#' For an earlier didactic presentation of the package refer to Sigal and Chalmers
#' (2016; \doi{10.1080/10691898.2016.1246953}). Finally, see the associated
#' wiki on Github (\url{https://github.com/philchalmers/SimDesign/wiki})
#' for tutorial material, examples, and applications of \code{SimDesign} to real-world
#' simulation experiments, as well as the various vignette files associated with the package.
#'
#' The strategy for organizing the Monte Carlo simulation work-flow is to
#'
#' \describe{
#'    \item{1)}{Define a suitable \code{Design} object (a \code{tibble} or \code{data.frame})
#'       containing fixed conditional
#'       information about the Monte Carlo simulations. Each row of this \code{design} object pertains
#'       to a unique set of simulation conditions to study, while each column the simulation factor under
#'       investigation (e.g., sample size,
#'       distribution types, etc). This is often expedited by using the
#'       \code{\link{createDesign}} function, and if necessary the argument \code{subset}
#'       can be used to remove redundant or non-applicable rows}
#'    \item{2)}{Define the three step functions to generate the data (\code{\link{Generate}}; see also
#'       \url{https://CRAN.R-project.org/view=Distributions} for a list of distributions in R),
#'       analyse the generated data by computing the respective parameter estimates, detection rates,
#'       etc (\code{\link{Analyse}}), and finally summarise the results across the total
#'       number of replications (\code{\link{Summarise}}).
#'    }
#'    \item{3)}{Pass the \code{design} object and three defined R functions to \code{runSimulation},
#'       and declare the number of replications to perform with the \code{replications} input.
#'       This function will return a suitable
#'       \code{tibble} object with the complete simulation results and execution details}
#'    \item{4)}{Analyze the output from \code{runSimulation}, possibly using ANOVA techniques
#'      (\code{\link{SimAnova}}) and generating suitable plots and tables}
#' }
#'
#' Expressing the above more succinctly, the functions to be called have the following form,
#' with the exact functional arguments listed:
#'
#' \describe{
#'   \item{\code{Design <- createDesign(...)}}{}
#'   \item{\code{Generate <- function(condition, fixed_objects) \{...\} }}{}
#'   \item{\code{Analyse <- function(condition, dat, fixed_objects) \{...\} }}{}
#'   \item{\code{Summarise <- function(condition, results, fixed_objects) \{...\} }}{}
#'   \item{\code{res <- runSimulation(design=Design, replications, generate=Generate,
#'         analyse=Analyse, summarise=Summarise)}}{}
#' }
#'
#' The \code{condition} object above represents a single row from the \code{design} object, indicating
#' a unique Monte Carlo simulation condition. The \code{condition} object also contains two
#' additional elements to help track the simulation's state: an \code{ID} variable, indicating
#' the respective row number in the \code{design} object, and a \code{REPLICATION} element
#' indicating the replication iteration number (an integer value between 1 and \code{replication}).
#' This setup allows users to easily locate the \code{r}th replication (e.g., \code{REPLICATION == 500})
#' within the \code{j}th row in the simulation design (e.g., \code{ID == 2}). The
#' \code{REPLICATION} input is also useful when temporarily saving files to the hard-drive
#' when calling external command line utilities (see examples on the wiki).
#'
#' For a template-based version of the work-flow, which is often useful when initially
#' defining a simulation, use the \code{\link{SimFunctions}} function. This
#' function will write a template simulation
#' to one/two files so that modifying the required functions and objects can begin immediately.
#' This means that users can focus on their Monte Carlo simulation details right away rather
#' than worrying about the repetitive administrative code-work required to organize the simulation's
#' execution flow.
#'
#' Finally, examples, presentation files, and tutorials can be found on the package wiki located at
#' \url{https://github.com/philchalmers/SimDesign/wiki}.
#'
#' @section Saving data, results, seeds, and the simulation state:
#'
#' To conserve RAM, temporary objects (such as data generated across conditions and replications)
#' are discarded; however, these can be saved to the hard-disk by passing the appropriate flags.
#' For longer simulations it is recommended to use the \code{save_results} flag to write the
#' analysis results to the hard-drive.
#'
#' The use of the \code{store_seeds} or the \code{save_seeds} options
#' can be evoked to save R's \code{.Random.seed}
#' state to allow for complete reproducibility of each replication within each condition. These
#' individual \code{.Random.seed} terms can then be read in with the
#' \code{load_seed} input to reproduce the exact simulation state at any given replication.
#' Most often though, saving the complete list of seeds is unnecessary as problematic seeds are
#' automatically stored in the final simulation object to allow for easier replicability
#' of potentially problematic errors (which incidentally can be extracted
#' from \code{SimErrors(res, seeds=TRUE)} and passed to the \code{load_seed} argument). Finally,
#' providing a vector of \code{seeds} is also possible to ensure
#' that each simulation condition is macro reproducible under the single/multi-core method selected.
#'
#' Finally, when the Monte Carlo simulation is complete
#' it is recommended to write the results to a hard-drive for safe keeping, particularly with the
#' \code{filename} argument provided (for reasons that are more obvious in the parallel computation
#' descriptions below). Using the \code{filename} argument supplied is safer than using, for instance,
#' \code{\link{saveRDS}} directly because files will never accidentally be overwritten,
#' and instead a new file name will be created when a conflict arises; this type of implementation safety
#' is prevalent in many locations in the package to help avoid unrecoverable (yet surprisingly
#' common) mistakes during the process of designing and executing Monte Carlo simulations.
#'
#' @section Resuming temporary results:
#'
#' In the event of a computer crash, power outage, etc, if \code{save = TRUE} was used (the default)
#' then the original code used to execute \code{runSimulation()} need only be re-run to resume
#' the simulation. The saved temp file will be read into the function automatically, and the
#' simulation will continue at the condition where it left off before the simulation
#' state was terminated. If users wish to remove this temporary
#' simulation state entirely so as to start anew then simply pass \code{SimClean(temp = TRUE)}
#' in the R console to remove any previously saved temporary objects.
#'
#' The inputs should otherwise be the same as in the original run. The function stops if the \code{design} rows
#' that were already completed now contain different conditions, and gives a warning when these rows
#' were evaluated with a different \code{seed}, number of \code{replications}, or different code in the
#' user-defined functions (e.g., after fixing a problem in a later condition). Note that only the
#' functions supplied to \code{runSimulation()} are compared, and not other functions that
#' they call or the contents of \code{fixed_objects}.
#'
#' @section A note on parallel computing:
#'
#' When running simulations in parallel (either with \code{parallel = TRUE}
#' or when using the \code{\link[future]{future}} approach with a \code{plan()} other than sequential)
#' R objects defined in the global environment will generally \emph{not} be visible across nodes.
#' Hence, you may see errors such as \code{Error: object 'something' not found} if you try to use
#' an object that is defined in the work space but is not passed to \code{runSimulation}.
#' To avoid this type of error, simply pass additional objects to the
#' \code{fixed_objects} input (usually it's convenient to supply a named list of these objects).
#' Fortunately, however, \emph{custom functions defined in the global environment are exported across
#' nodes automatically}. This makes it convenient when writing code because custom functions will
#' always be available across nodes if they are visible in the R work space. As well, note the
#' \code{packages} input to declare packages which must be loaded via \code{library()} in order to make
#' specific non-standard R functions available across nodes.
#'
#' @param design a \code{tibble} or \code{data.frame} object containing the Monte Carlo simulation
#'   conditions to be studied, where each row represents a unique condition and each column a factor
#'   to be varied. See \code{\link{createDesign}} for the standard approach
#'   to create this simulation design object
#'
#'   As an augmentation of the input, the original \code{design} object can be passed to
#'   \code{\link{expandDesign}} to systemically repeat the rows of each simulation condition,
#'   allowing smaller numbers of \code{replications} to be supplied per condition. After this
#'   distributed job is complete the function \code{\link{SimCollect}} can be used to recombine
#'   the results to a form commensurate with the original \code{design} object
#'
#' @param generate user-defined data and parameter generating function (or named list of functions).
#'   See \code{\link{Generate}} for details. Note that this argument may be omitted by the
#'   user if they wish to generate the data with the \code{analyse} step, but for real-world
#'   simulations this is generally not recommended. If multiple generate functions are provided
#'   as a list then the list of generate functions are executed in order until the first valid
#'   generate function is executed, where the subsequent generation functions are then ignored
#'   (see \code{\link{GenerateIf}} to only apply data generation for specific conditions).
#'
#' @param analyse user-defined analysis function (or named list of functions)
#'   that acts on the data generated from
#'   \code{\link{Generate}} (or, if \code{generate} was omitted, can be used to generate and
#'   analyse the simulated data). See \code{\link{Analyse}} for details
#'
#' @param summarise optional (but strongly recommended) user-defined summary function
#'   from \code{\link{Summarise}} to be used to compute meta-statistical summary
#'   information after all the replications have completed within
#'   each \code{design} condition. Return of this function, in order
#'   of increasing complexity, should be: a named numeric vector or \code{data.frame}
#'   with one row, a \code{matrix} or \code{data.frame} with more than one row, and,
#'   failing these more atomic types, a named \code{list}. When a \code{list} is returned
#'   the final simulation object will contain a column \code{SUMMARISE} containing the
#'   summary results for each respective condition
#'
#'   Note that unlike the Generate and Analyse
#'   steps, the Summarise portion is not as important to perfectly organize
#'   as the results can be summarised later on by using the built-in
#'   \code{\link{reSummarise}} function (provided either
#'   \code{store_results = TRUE} or \code{save_results = TRUE} were included).
#'
#'   Omitting this function will return a tibble with the \code{Design}
#'   and associated results information for all
#'   \code{nrow(Design) * replications} evaluations if the results from each
#'   \code{Analyse()} call was a one-dimensional vector.
#'   For more general objects returned by \code{Analyse()}
#'   (such as \code{list}s), a \code{list}
#'   containing the results returned from \code{\link{Analyse}}.
#'   This is generally only recommended for didactic purposes because the results
#'   will leave out a large amount of
#'   information (e.g., try-errors, warning messages, saving files, etc), can
#'   witness memory related issues if the Analyse function returns larger objects,
#'   and generally is not as flexible internally. However, it may be useful
#'   when replications are expensive and ANOVA-based decompositions involving
#'   the within-condition replication information are of interest, though
#'   of course this can be circumvented by using \code{store_results = TRUE} or
#'   \code{save_results = TRUE} with or without a supplied \code{summarise}
#'   definition.
#'
#'   Finally, there are keywords that should not be returned from this
#'   function, since they will cause a conflict with the aggregated simulation
#'   objects. These are currently those listed in capital letters (e.g.,
#'   \code{ERRORS}, \code{WARNINGS}, \code{REPLICATIONS}, etc), all of which can
#'   be avoided if the returned objects are not entirely capitalized
#'   (e.g., \code{Errors}, \code{errors}, \code{ErRoRs}, ..., will all avoid
#'   conflicts)
#'
#' @param replications number of independent replications to perform per
#'   condition (i.e., each row in \code{design}). Can be a single number, which
#'   will be used for each design condition, or an integer vector with length
#'   equal to \code{nrow(design)}. All inputs must be greater than 0, though setting
#'   to less than 3 (for initial testing purpose) will disable the \code{save}
#'   and \code{control$stop_on_fatal} flags
#'
#' @param prepare (optional) a function that executes once per simulation condition
#'   (i.e., once per row in \code{design}) to load or prepare condition-specific objects
#'   into \code{fixed_objects} before replications are run. This function should accept
#'   \code{condition} and \code{fixed_objects} as arguments and return the modified
#'   \code{fixed_objects}.
#'
#'   The primary use case is to load pre-computed objects from disk that were
#'   generated offline:
#'
#'   \code{prepare <- function(condition, fixed_objects) \{}
#'
#'   \code{  # Create filename from design parameters}
#'
#'   \code{  fname <- paste0('prepare/N', condition$N, '_SD', condition$SD, '.rds')}
#'
#'   \code{  fixed_objects$expensive_stuff <- readRDS(fname)}
#'
#'   \code{  fixed_objects}
#'
#'   \code{\}}
#'
#'   This approach allows you to: (1) pre-generate expensive condition-specific objects
#'   prior to running the simulation, (2) save them as individual
#'   RDS files, and (3) load them efficiently during the simulation. This is preferable to
#'   generating objects within \code{prepare()} itself because it allows you to inspect the
#'   objects, ensures reproducibility, and separates object generation from the simulation workflow.
#'
#'   Note: Objects added to \code{fixed_objects} in \code{prepare()} are not stored
#'   by \code{runSimulation()} to conserve memory, as they are typically large. You should
#'   maintain your own records of these objects outside the simulation.
#'
#'   RNG Warning: If you generate objects within \code{prepare()} using random number
#'   generation (e.g., \code{rnorm()}, \code{runif()}), reproducibility requires explicit RNG
#'   state management via \code{store_Random.seeds=TRUE} and \code{load_seed_prepare}. Pre-computing
#'   and saving objects as RDS files is the recommended approach for reproducible simulations.
#'
#'
#'   The function signature should be:
#'   \code{prepare <- function(condition, fixed_objects) \{ ... return(fixed_objects) \}}
#'
#'   Default is \code{NULL}, in which case no preparation step is performed
#'
#' @param fixed_objects (optional) an object (usually a named \code{list})
#'   containing additional user-defined objects
#'   that should remain fixed across conditions. This is useful when including
#'   large vectors/matrices of population parameters, fixed data information
#'   that should be used across all conditions and replications (e.g., including a
#'   common design matrix for linear regression models), or simply control
#'   constant global elements (e.g., a constant for sample size)
#'
#' @param parallel logical; use parallel processing from the \code{parallel}
#'   package over each unique condition? This distributes the independent \code{replications}
#'   across the defined nodes, and is repeated for each row condition in the \code{design}
#'   input.
#'
#'   Alternatively, if the \code{\link[future]{future}} package approach is desired then passing
#'   \code{parallel = 'future'} to \code{runSimulation()} will use the defined
#'   \code{\link[future]{plan}} for execution. This allows for greater flexibility when
#'   specifying the general computing plan (e.g., \code{plan(multisession)}) for parallel computing
#'   on the same machine, \code{plan(future.batchtools::batchtools_torque)} or
#'   \code{plan(future.batchtools::batchtools_slurm)} for common MPI/Slurm schedulers, etc).
#'   However, it is the responsibility of the user to use \code{plan(sequential)} to reset the
#'   computing plan when the jobs are completed
#'
#' @param not_parallel integer vector indicating which rows in the \code{design}
#'   object should not be run in parallel. This is useful when some version of
#'   \code{parallel} is used, however the overhead that tags along with parallel processing
#'   results in higher processing times than simply running the simulation with one core.
#'
#' @param cl cluster object defined by \code{\link[parallel]{makeCluster}} used to run code in parallel
#'   (ignored if using the \code{\link[future]{future}} package approach).
#'   If \code{NULL} and \code{parallel = TRUE}, a local cluster object will be defined which
#'   selects the maximum number cores available
#'   and will be stopped when the simulation is complete. Note that supplying a \code{cl}
#'   object will automatically set the \code{parallel} argument to \code{TRUE}. Define and supply this
#'   cluster object yourself whenever you have multiple nodes and can link them together manually
#'
#'   If the \code{future} package has
#'   been attached prior to executing \code{runSimulation()} then the associated
#'   \code{plan()} will be followed instead
#'
#' @param packages a character vector of external packages to be used during the simulation (e.g.,
#'   \code{c('MASS', 'extraDistr', 'simsem')}), though if a logical operator is detected will be passed to
#'   \code{\link{CheckPackages}} as well to ensure that the strong  package version dependencies are
#'   verified before executing the code (e.g., \code{c('MASS >= 7.3.65', 'extraDistr == 1.10.0.4')}).
#'
#'   Use this input when running code in
#'   parallel to use non-standard functions from additional packages. Note that any previously attached
#'   packages explicitly loaded via \code{\link{library}} or \code{\link{require}}
#'   will be automatically added to this list, provided that they are visible
#'   in the \code{otherPkgs} element
#'   from \code{\link[utils]{sessionInfo}}. Alternatively, functions can be called
#'   explicitly without attaching the package with the \code{::} operator
#'   (e.g., \code{extraDistr::rgumbel()})
#'
#' @param beep logical; call the \code{beepr} package when the simulation is completed?
#'   Requires this package to be installed
#'
#' @param sound \code{sound} argument passed to \code{beepr::beep()}
#'
#' @param notification an optional character vector input that can be used to send
#'   notifications with information about execution time and recorded errors and warnings.
#'   Pass one of the following supported options:
#'   \code{'none'} (default; send no notification), \code{'condition'} to send a notification
#'   after each condition has completed, or \code{'complete'} to send a notification only
#'   when the simulation has finished.
#'   When notification is set to \code{'condition'} or \code{'complete'}, the \code{notifier}
#'   argument must be supplied with a valid notifier object (or a list of notifier objects).
#'
#' @param check.globals logical; should the functions be inspected for potential global variable usage?
#'   Using global object definitions will raise issues with parallel processing, and therefore
#'   any global object to be use in the simulation should either be defined within the code
#'   itself of included in the \code{fixed_objects} input. Setting this value to \code{TRUE} will
#'   return a character vector of potentially problematic objects/functions that appear global, the
#'   latter of which can be ignored. Careful inspection of this list may prove useful in tracking down
#'   object export issues
#'
#'
#' @param notifier A notifier object (or a list of notifier objects, allowing for multiple
#'   notification methods) required when \code{notification} is not set to \code{"none"}.
#'   See \code{listAvailableNotifiers} for a list of available notifiers and how to use them.
#'
#'   Example usage:
#'
#'   \code{telegram_notifier <- new_TelegramNotifier(bot_token = "123456:ABC-xyz", chat_id = "987654321")}
#'
#'   \code{runSimulation(..., notification = "condition", notifier = telegram_notifier)}
#'
#'   Using multiple notifiers:
#'
#'   \code{pushbullet_notifier <- new_PushbulletNotifier()}
#'
#'   \code{runSimulation(..., notification = "complete", notifier = list(telegram_notifier, pushbullet_notifier))}
#'
#'   See the \code{R/notifications.R} file for reference on implementing a custom notifier.
#'
#' @param save_results logical; save the results returned from \code{\link{Analyse}} to external
#'   \code{.rds} files located in the defined \code{save_results_dirname} directory/folder?
#'   Use this if you would like to keep track of the individual parameters returned from
#'   the \code{analysis} function.
#'   Each saved object will contain a list of three elements containing the
#'   condition (row from \code{design}),
#'   results (as a \code{list} or \code{matrix}), and try-errors.
#'   See \code{\link{SimResults}} and \code{\link{SimRead}}
#'   for an example of how to read these \code{.rds} files back into R
#'   after the simulation is complete. Default is \code{FALSE}.
#'
#'   WARNING: saving results to your hard-drive can fill up space very quickly for
#'   larger simulations. Be sure to
#'   test this option using a smaller number of replications before the full Monte
#'   Carlo simulation is performed.
#'   See also \code{\link{reSummarise}} for applying summarise functions from saved
#'   simulation results
#'
#' @param load_seed used to replicate an exact simulation state, which is
#' primarily useful for debugging purposes.
#'   Input can be a character object indicating which file to load from when the
#'   \code{.Random.seed}s have
#'   be saved (after a call with \code{save_seeds = TRUE}), or an integer vector
#'   indicating the actual
#'   \code{.Random.seed} values (e.g., extracted after using \code{store_seeds}).
#'   E.g., \code{load_seed = 'design-row-2/seed-1'}
#'   will load the first seed in the second row of the \code{design} input, or
#'   explicitly passing the
#'   elements from \code{.Random.seed} (see \code{\link{SimExtract}}
#'   or \code{\link{SimErrors}} to extract  the seeds associated explicitly
#'   with errors during the simulation, where each column represents a unique seed).
#'   If the input is a character vector then it is important NOT
#'   to modify the \code{design} input object, otherwise the path may not point
#'   to the correct saved location, while
#'   if the input is an integer vector (or single column \code{tbl} object)
#'   then it WILL be important to modify the \code{design} input in order to load this
#'   exact seed for the corresponding design row. Default is \code{NULL}
#'
#' @param load_seed_prepare similar to \code{load_seed}, but specifically for
#'   debugging the \code{prepare} function. Used to replicate the exact RNG state
#'   when prepare is called for a given condition. Accepts the same input formats
#'   as \code{load_seed}: a character string path (e.g., \code{'design-row-2/prepare-seed'}),
#'   an integer vector containing the \code{.Random.seed} state, or a tibble/data.frame
#'   with seed values. This is particularly useful when prepare encounters an error
#'   and you need to reproduce the exact state. The prepare error seed can be
#'   extracted using \code{SimExtract(res, 'prepare_error_seed')}. Default is \code{NULL}
#'
#' @param filename (optional) the name of the \code{.rds} file to save the final
#' simulation results to. If the extension
#'   \code{.rds} is not included in the file name (e.g. \code{"mysimulation"}
#'   versus \code{"mysimulation.rds"}) then the
#'   \code{.rds} extension will be automatically added to the file name to ensure
#'    the file extension is correct.
#'
#'   Note that if the same file name already exists in the working
#'   directly at the time of saving then a new
#'   file will be generated instead and a warning will be thrown. This helps to
#'   avoid accidentally overwriting
#'   existing files. Default is \code{NULL}, indicating no file will be saved by default
#'
#' @param control a list for extra information flags for controlling less
#'   commonly used features. These include
#'
#'   \describe{
#'
#'     \item{\code{use_mirai}}{logical (default is \code{TRUE}); when defining the \code{cl}
#'       object internally, should the cluster object be built using \code{mirai} or \code{parallel}?
#'       Set this to \code{FALSE} for parallel behavior prior to \code{SimDesign} version 2.25. Note that
#'       if \code{mirai} is not available then the \code{parallel} package will be used by default instead}
#'
#'     \item{\code{stop_on_fatal}}{logical (default is \code{FALSE}); should the simulation be
#'       terminated immediately when
#'       the maximum number of consecutive errors (\code{max_errors}) is reached? If \code{FALSE},
#'       the simulation will continue as though errors did not occur, however a column
#'       \code{FATAL_TERMINATION} will be included in the resulting object indicating the final
#'       error message observed, and \code{NA} placeholders will be placed in all other row-elements.
#'       Default is \code{FALSE}, though is automatically set to \code{TRUE} when \code{replications < 3}
#'       for the purpose of debugging}
#'
#'      \item{\code{warnings_as_errors}}{logical (default is \code{FALSE});
#'      treat warning messages as error messages during the simulation? Default is FALSE,
#'      therefore warnings are only collected and not used to restart the data generation step,
#'      and the seeds associated with
#'      the warning message conditions are not stored within the final simulation object.
#'
#'      Note that this argument is generally intended for debugging/early planning
#'      stages when designing a simulation experiment. If specific warnings are known to
#'      be problematic and should be treated as errors then please use
#'      \code{\link{manageWarnings}} instead}
#'
#'      \item{\code{logging}}{a character vector indicating whether the execution times for the
#'        generate and analyse functions should be logged. Values can be \code{'store'} to store the times
#'        (and later extract using \code{\link{SimExtract}}) or \code{'verbose'} to both store and
#'        print the times via \code{\link{cat}}
#'        for \code{stdout} piping (useful on cluster computing)
#'      }
#'
#'      \item{\code{save_seeds}}{
#'      logical; save the \code{.Random.seed} states prior to performing
#'      each replication into
#'      plain text files located in the defined \code{save_seeds_dirname} directory/folder?
#'      Use this if you would like to keep track of every simulation state within each
#'      replication and design
#'      condition. This can be used to completely replicate any cell in the simulation if need be.
#'      As well, see the \code{load_seed} input
#'      to load a given \code{.Random.seed} to exactly replicate the generated data and
#'      analysis state (mostly useful
#'      for debugging). When \code{TRUE}, temporary files will also be saved
#'      to the working directory (in the same way as when \code{save = TRUE}).
#'      Additionally, if a \code{prepare} function is provided, the RNG state before
#'      \code{prepare()} execution is saved to \code{'design-row-X/prepare-seed'}.
#'      Default is \code{FALSE}
#'
#'      Note, however, that this option is not typically necessary or recommended since
#'      the \code{.Random.seed} states for simulation
#'      replications that throw errors during the execution are automatically stored
#'      within the final simulation
#'      object, and can be extracted and investigated using \code{\link{SimExtract}}.
#'      Hence, this option is only of
#'      interest when \emph{all} of the replications must be reproducible (which occurs very rarely),
#'      otherwise the defaults to \code{runSimulation} should be sufficient}
#'
#'      \item{\code{store_Random.seeds}}{logical; store the
#'       complete \code{.Random.seed} states
#'       for each simulation replicate? Default is \code{FALSE} as this can
#'       take up a great deal of unnecessary RAM (see related \code{save_seeds}),
#'       however this may be useful
#'       when used with \code{\link{runArraySimulation}}. To extract use
#'       \code{SimExtract(..., what = 'stored_Random.seeds')}. Additionally,
#'       if a \code{prepare} function is provided, the RNG state before \code{prepare()}
#'       execution is stored and can be extracted with
#'       \code{SimExtract(..., what = 'prepare_seeds')}}
#'
#'      \item{\code{store_warning_seeds}}{logical (default is \code{FALSE});
#'       in addition to storing the \code{.Random.seed} states whenever error messages
#'       are raised, also store the \code{.Random.seed} states when warnings are raised? This is
#'       disabled by default
#'       since warnings are generally less problematic than errors, and because many more
#'       warnings messages may be raised
#'       throughout the simulation (potentially causing RAM related issues when constructing
#'       the final simulation object as
#'       any given simulation replicate could generate numerous warnings, and storing the seeds
#'       states could add up quickly).
#'
#'       Set this to \code{TRUE} when replicating warning messages is important, however be aware
#'       that too many warnings messages raised during the simulation implementation could cause
#'       RAM related issues.}
#'
#'      \item{\code{load_balance}}{logical; send the replications to the cores in small chunks, where
#'       a core receives its next chunk whenever it has finished one? This keeps all cores
#'       busy when some replications take longer than others, and
#'       does not affect the results, as each replication has its own random number stream (see
#'       \code{replication_streams}, without which the replications are not balanced).
#'
#'       Default is \code{TRUE} when using a cluster and \code{FALSE} when
#'       \code{parallel = 'future'}, because some \code{future} plans have a high
#'       cost per chunk (e.g., submitting a job to a scheduler). Has no effect when \code{cl} was
#'       created by \code{mirai::make_cluster()}, which hands out its work in
#'       turn; use \code{parallel = TRUE} without \code{cl} instead}
#'
#'      \item{\code{replication_streams}}{logical (default is \code{TRUE}); give every
#'       replication its own L'Ecuyer-CMRG random number stream, derived from the \code{seed} of
#'       the respective \code{design} row? When \code{TRUE} the same \code{seed} gives the same results whether the replications are
#'       evaluated on a single core, on any number of cores (including with
#'       \code{load_balance}), with \code{parallel = 'future'},
#'       or by \code{\link{runArraySimulation}} with
#'       \code{seed = genSeeds(design, iseed = iseed)}. The random numbers used in the
#'       \code{prepare} and \code{summarise} functions, and in the bootstrap, are covered as well.
#'
#'       When \code{FALSE} the streams belong to the cores instead, so the same \code{seed} gives
#'       different results when, for example, the number of cores changes. This was the behaviour
#'       up to version 2.29, and is only required to reproduce
#'       results from these versions (with the same number of cores).
#'
#'       Note that when \code{TRUE} results may still depend on where they were computed if the
#'       functions supplied use other sources of randomness (e.g., external software), or if
#'       computers differ in their numerical libraries}
#'
#'      \item{\code{include_replication_index} or
#'        \code{include_reps}}{logical (default is \code{FALSE});
#'        should a REPLICATION element be added to
#'        the \code{condition} object when performing the simulation to track which specific
#'        replication experiment is being evaluated? This is useful when, for instance, attempting
#'        to run external software programs (e.g., Mplus) that require saving temporary data sets
#'        to the hard-drive (see the Wiki for examples)}
#'
#'      \item{\code{try_all_analyse}}{logical; when \code{analyse} is a list, should every generated
#'        data set be analyzed by each function definition in the \code{analyse} list?
#'        Default is \code{TRUE}.
#'
#'        Note that this \code{TRUE} default can be computationally demanding when some analysis
#'        functions require more computational resources than others, and the data should be
#'        discarded early as an invalid candidate (e.g., estimating a model via maximum-likelihood
#'        in on analyze component, while estimating a model using MCMC estimation on another). Hence,
#'        the main benefit of using \code{FALSE} instead is that the data set may be rejected earlier,
#'        where easier/faster to estimate \code{analyse} definitions should be placed earlier in the list
#'        as the functions are evaluated in sequence
#'        (e.g., \code{Analyse = list(MLE=MLE_definition, MCMC=MCMC_definition)}) }
#'
#'      \item{\code{allow_na}}{logical (default is \code{FALSE}); should \code{NA}s be allowed in the
#'       analyse step as a valid result from the simulation analysis?}
#'
#'      \item{\code{allow_nan}}{logical (default is \code{FALSE}); should \code{NaN}s be allowed in the
#'        analyse step as a valid result from the simulation analysis?}
#'
#'      \item{\code{type}}{default type of cluster to create for the \code{cl} object if not supplied.
#'        For Windows OS this defaults to \code{"PSOCK"}, otherwise \code{"SOCK"} is selected
#'        (suitable for Linux and Mac OSX). This is ignored if the user specifies their own \code{cl} object}
#'
#'      \item{\code{print_RAM}}{logical (default is \code{TRUE}); print the amount of RAM
#'        used throughout the simulation? Set to \code{FALSE} if unnecessary or if the call to
#'        \code{\link{gc}} is unnecessarily time consuming}
#'
#'      \item{\code{global_fun_level}}{determines how many levels to search until global environment
#'        frame is located. Default is 2, though for \code{\link{runArraySimulation}} this is set to 3.
#'        Use 3 or more whenever \code{runSimulation} is used within the context of another function}
#'
#'      \item{\code{max_time}}{
#'        Similar to \code{\link{runArraySimulation}}, specifies the (approximate) maximum
#'        time that the simulation is allowed to be executed. Default sets no time limit.
#'        See \code{\link{timeFormater}} for the input specifications; otherwise, can be
#'        specified as a \code{numeric} input reflecting the maximum time in seconds.
#'
#'        Note that when \code{parallel = TRUE} the \code{max_time} can only be checked on
#'        a per condition basis.
#'      }
#'
#'      \item{\code{max_RAM}}{
#'        Similar to \code{\link{runArraySimulation}}, specifies the (approximate) maximum
#'        RAM that the simulation is allowed to occupy. However, unlike the implementation
#'        in \code{runArraySimulation} is evaluated on a per condition basis,
#'        where \code{max_RAM} is only evaluated after every row in the
#'        \code{design} object has been completed (hence, is notably more approximate as it
#'        has the potential to overshoot by a wider margin). Default sets no RAM limit.
#'        See \code{\link{runArraySimulation}} for the input specifications.
#'      }
#'
#'    }
#'
#' @param save_details a list pertaining to information regarding how and where files should be saved
#'   when the \code{save} or \code{save_results} flags are triggered.
#'
#'   \describe{
#'
#'     \item{\code{safe}}{logical; trigger whether safe-saving should be performed. When \code{TRUE} files
#'       will never be overwritten accidentally, and where appropriate the program will either stop or generate
#'       new files with unique names. Default is \code{TRUE}}
#'
#'     \item{\code{compname}}{name of the computer running the simulation. Normally this doesn't need
#'       to be modified, but in the event that a manual node breaks down while running a simulation the
#'       results from the temp files may be resumed on another computer by changing the name of the
#'       node to match the broken computer. Default is the result of evaluating
#'       \code{unname(Sys.info()['nodename'])}}
#'
#'     \item{\code{out_rootdir}}{root directory to save all files to. Default uses the
#'        current working directory}
#'
#'     \item{\code{save_results_dirname}}{a string indicating the name of the folder to save
#'       result objects to when \code{save_results = TRUE}. If a directory/folder does not exist
#'       in the current working directory then a unique one will be created automatically. Default is
#'       \code{'SimDesign-results_'} with the associated \code{compname} appended if no
#'       \code{filename} is defined, otherwise the filename is used to replace 'SimDesign'
#'       in the string. See \code{\link{SimRead}} to read in the individual files}
#'
#'     \item{\code{save_results_filename}}{a string indicating the name file to store, where the
#'       \code{Design} row ID will be appended to ensure uniqueness across rows. Specifying
#'       this input will disable any checking for the uniqueness of the file folder, thereby
#'       allowing independent \code{runSimulation} calls to write to the same
#'       \code{save_results_dirname}. Useful when the files should all be stored in the same
#'       working directory, however the rows of \code{Design} are evaluated in isolation (e.g.,
#'       for HPC structures that allow asynchronous file storage).
#'       WARNING: the uniqueness of the file names are not checked using
#'       this approach, therefore please ensure that each generated name will be unique a priori,
#'       such as naming the file based on the supplied row condition information.
#'       See \code{\link{SimRead}} to read in the individual files}
#'
#'     \item{\code{save_seeds_dirname}}{a string indicating the name of the folder to save
#'       \code{.Random.seed} objects to when \code{save_seeds = TRUE}. If a directory/folder
#'       does not exist
#'       in the current working directory then one will be created automatically. Default is
#'       \code{'SimDesign-seeds_'} with the associated \code{compname} appended if no
#'       \code{filename} is defined, otherwise the filename is used to replace 'SimDesign'
#'       in the string}
#'
#'       \item{\code{tmpfilename}}{string indicating the temporary file name to save
#'         provisional information to using the \code{qs2} format.
#'         If not specified the following will be used:
#'         \code{paste0('SIMDESIGN-TEMPFILE_', compname)}}
#'
#'     \item{\code{checkpoint}}{number of replications after which to save the progress
#'       \emph{within} a \code{design} row (e.g., \code{save_details = list(checkpoint = 500)}).
#'       If the simulation is interrupted then running the same code again continues after the last
#'       replication that was saved, and returns the same results as a
#'       simulation that was not interrupted, also when the number of cores has changed.
#'       By default progress is only saved after each complete row.
#'
#'       The cores wait for each other before every save, so for efficiency
#'       choose a number that is many times the number of cores, and that takes minutes rather than seconds
#'       to evaluate. Requires \code{save = TRUE} and a \code{summarise} function. When jobs may
#'       be resumed on another computer (e.g., another node of an HPC cluster) set \code{compname} as well,
#'       as the temporary files are otherwise named after the computer. Also
#'       supported by \code{\link{runArraySimulation}}, which names these files after the array ID}
#'
#'   }
#'
#' @param max_errors the simulation will terminate when more than this number of consecutive
#' errors are thrown in any
#'   given condition, causing the simulation to continue to the next unique \code{design} condition.
#'   This is included to avoid getting stuck in infinite re-draws, and to indicate that
#'   something fatally problematic
#'   is going wrong in the generate-analyse phases. Default is 50
#'
#' @param ncores number of cores to be used in parallel execution (ignored if using the
#'   \code{\link[future]{future}} package approach). Default uses all available minus 1
#'   or \code{replications}, whichever is smaller
#'
#' @param save logical; save the temporary simulation state to the hard-drive using
#'   \code{qs2::qd_save()}? This is useful
#'   for simulations which require an extended amount of time, though for shorter simulations
#'   can be disabled to slightly improve computational efficiency. When \code{TRUE},
#'   which is the default when evaluating \code{replications > 2}, a temp file
#'   will be created in the working directory which allows the simulation state to be saved
#'   and recovered (in case of power outages, crashes, etc). As well, triggering this flag will
#'   save any fatal \code{.Random.seed} states when conditions unexpectedly crash (where each seed
#'   is stored row-wise in an external .rds file), which provides a much easier mechanism
#'   to debug issues (see \code{load_seed} for details). Upon completion, this temp file will
#'   be removed.
#'
#'   To recover your simulation at the last known location (having patched the issues in the
#'   previous execution code) simply re-run the code you used to
#'   initially define the simulation and the external file will automatically be detected and read-in.
#'   Default is \code{TRUE} when \code{replications > 10} and \code{FALSE} otherwise.
#'   See also \code{\link{SimRead}} to read and inspect the stored files
#'
#' @param resume logical; if a temporary \code{SimDesign} file is detected should
#'   the simulation resume from this location? Keeping this \code{TRUE} is generally recommended,
#'   however this should be disabled if using \code{runSimulation} within \code{runSimulation} to avoid
#'   reading improper save states. Alternatively, if an integer is supplied then the simulation
#'   will continue at the associated row location in \code{design} (e.g., \code{resume=10}).
#'   This is useful to overwrite a previously evaluate element in the temporary files that was detected
#'   to contain fatal errors that require re-evaluation without discarding the originally valid rows
#'   in the simulation
#'
#' @param debug a string indicating where to initiate a \code{browser()} call for editing
#'   and debugging, and pairs particularly well with the \code{load_seed} argument for precise debugging.
#'   General options are \code{'none'} (default; no debugging), \code{'error'}, which
#'   starts the debugger
#'   when any error in the code is detected in one of three generate-analyse-summarise functions,
#'   and \code{'all'}, which debugs all the user defined functions regardless of
#'    whether an error was thrown
#'   or not. Specific options include: \code{'generate'}
#'   to debug the data simulation function, \code{'analyse'} to debug the computational function, and
#'   \code{'summarise'} to debug the aggregation function.
#'
#'   If the \code{Analyse} argument is supplied as a named list of functions then it is also possible
#'   to debug the specific function of interest by passing the name of the respective function in the list.
#'   For instance, if \code{analyse = list(A1=Analyse.A1, A2=Analyse.A2)} then passing
#'   \code{debug = 'A1'} will debug only the first function in this list, and all remaining analysis
#'   functions will be ignored.
#'
#'   For debugging specific rows in the \code{Design} input (e.g.,
#'   when a number of initial rows successfully complete but the \code{k}th
#'   row fails) the row number can be appended to the standard
#'   \code{debug} input using a \code{'-'} separator.
#'   For instance, debugging whenever an error is raised
#'   in the second row of \code{Design} can be declared via \code{debug = 'error-2'}.
#'
#'   Finally, users may place \code{\link{browser}} calls within the respective functions for
#'   debugging at specific lines, which is useful when debugging based on conditional evaluations (e.g.,
#'   \code{if(this == 'problem') browser()}). Note that parallel computation flags
#'   will automatically be disabled when a \code{browser()} is detected or when a debugging
#'    argument other than
#'   \code{'none'} is supplied
#'
#' @param seed a vector or list of integers to be used for reproducibility.
#'   The length of the vector must be equal the number of rows in \code{design}.
#'   Each replication uses its own random number stream derived from these seeds, and
#'   therefore the same \code{seed} gives the same results regardless of how the replications are
#'   distributed (e.g., on a single core or on any number of cores; see
#'   \code{replication_streams} in the \code{control} list, which can also be used to
#'   reproduce results from versions up to 2.29).
#'
#'   If a list is provided then these
#'   numbers must have been generated from \code{\link{genSeeds}}. The list approach
#'   ensures random number generation independence across conditions and replications,
#'   while the vector input ensures independence within the replications per conditions
#'   but not necessarily across conditions. Default randomly generates seeds within the
#'   range 1 to 2147483647 for each condition via \code{\link{genSeeds}}
#'
#' @param progress logical; display a progress bar (using the \code{pbapply} package)
#'   for each simulation condition? In interactive sessions, shows a timer-based
#'   progress bar. In non-interactive sessions (e.g., HPC cluster jobs), displays
#'   text-based progress updates that are visible in log files.
#'   This is useful when simulations conditions take a long time to run (see also the
#'   \code{notification} argument). Default is \code{TRUE}
#'
#' @param boot_method method for performing non-parametric bootstrap confidence intervals
#'  for the respective meta-statistics computed by the \code{Summarise} function.
#'  Can be \code{'basic'} for the empirical bootstrap CI, \code{'percentile'}
#'  for percentile CIs, \code{'norm'} for normal approximations CIs, or \code{'studentized'}
#'  for Studentized CIs (should only be used for simulations with lower replications due to its
#'  computational intensity). Alternatively, CIs can be constructed using the argument \code{'CLT'},
#'  which computes the intervals according to the large-sample standard error
#'  approximation \eqn{SD(results)/\sqrt{R}}. Default is \code{'none'}, which performs no CI computations
#'
#' @param boot_draws number of non-parametric bootstrap draws to sample for the \code{summarise}
#'   function after the generate-analyse replications are collected. Default is 1000
#'
#' @param CI bootstrap confidence interval level (default is 95\%)
#'
#' @param store_results logical; store the complete tables of simulation results
#'   in the returned object? This is \code{TRUE} default, though if RAM anticipated to
#'   be an issue see \code{save_results} instead. Note that if the \code{Design}
#'   object is omitted from the call to \code{runSimulation()}, or the number of rows in \code{Design}
#'   is exactly 1, then this argument is automatically set to \code{TRUE} as RAM storage is no
#'   longer an issue.
#'
#'   To extract these results
#'   pass the returned object to either \code{\link{SimResults}} or \code{\link{SimExtract}} with
#'   \code{what = 'results'}, which will return a named list
#'   of all the simulation results for each condition if \code{nrow(Design) > 1}; otherwise, if
#'   \code{nrow(Design) == 1} or \code{Design} was missing the \code{results} object will be stored as-is
#'
#' @param verbose logical; print messages to the R console? Set to \code{TRUE} in interactive mode.
#'    On HPC clusters this is automatically set to \code{TRUE} so that progress can be tracked
#'    in locally stored files (e.g., in SLURM, the \code{.out} files), however can be set to \code{FALSE}
#'    to override default behavior
#'
#' @return a \code{tibble} from the \code{dplyr} package (also of class \code{'SimDesign'})
#'   with the original \code{design} conditions in the left-most columns,
#'   simulation results in the middle columns, and additional information in the right-most columns (see below).
#'
#' The right-most column information for each condition are:
#' \code{REPLICATIONS} to indicate the number of Monte Carlo replications,
#' \code{SIM_TIME} to indicate how long (in seconds) it took to complete
#' all the Monte Carlo replications for each respective design condition,
#' \code{RAM_USED} amount of RAM that was in use at the time of completing
#'   each simulation condition,
#' \code{COMPLETED} to indicate the date in which the given simulation condition completed,
#' \code{SEED} for the integer values in the \code{seed} argument (if applicable; not
#' relevant when L'Ecuyer-CMRG method used), and, if applicable,
#' \code{ERRORS} and \code{WARNINGS} which contain counts for the number of error or warning
#' messages that were caught (if no errors/warnings were observed these columns will be omitted).
#' Note that to extract the specific error and warnings messages see
#' \code{\link{SimErrors}} and \code{\link{SimWarnings}}. Finally,
#' if \code{boot_method} was a valid input other than 'none' then the final right-most
#' columns will contain the labels
#' \code{BOOT_} followed by the name of the associated meta-statistic defined in \code{summarise()} and
#' and bootstrapped confidence interval location for the meta-statistics.
#'
#' @aliases runSimulation
#'
#' @seealso \code{\link{SimFunctions}}, \code{\link{createDesign}},
#'   \code{\link{Generate}}, \code{\link{Analyse}}, \code{\link{Summarise}},
#'   \code{\link{SimErrors}}, \code{\link{SimWarnings}}, \code{\link{SimExtract}},
#'   \code{\link{reSummarise}}, \code{\link{SimClean}}, \code{\link{SimAnova}}, \code{\link{SimResults}},
#'   \code{\link{SimCollect}}, \code{\link{SimRead}}, \code{\link{Attach}}, \code{\link{AnalyseIf}},
#'   \code{\link{SimShiny}}, \code{\link{manageWarnings}}, \code{\link{runArraySimulation}}
#'
#' @export runSimulation
#'
#' @author Phil Chalmers \email{rphilip.chalmers@@gmail.com}
#'
#' @references
#'
#' Chalmers, R. P., & Adkins, M. C.  (2020). Writing Effective and Reliable Monte Carlo Simulations
#' with the SimDesign Package. \code{The Quantitative Methods for Psychology, 16}(4), 248-280.
#' \doi{10.20982/tqmp.16.4.p248}
#'
#' Sigal, M. J., & Chalmers, R. P. (2016). Play it again: Teaching statistics with Monte
#' Carlo simulation. \code{Journal of Statistics Education, 24}(3), 136-156.
#' \doi{10.1080/10691898.2016.1246953}
#'
#' @examples
#'
#' #-------------------------------------------------------------------------------
#' # Example 1: Sampling distribution of mean
#'
#' # This example demonstrate some of the simpler uses of SimDesign,
#' # particularly for classroom settings. The only factor varied in this simulation
#' # is sample size.
#'
#' # skeleton functions to be saved and edited
#' SimFunctions()
#'
#' #### Step 1 --- Define your conditions under study and create design data.frame
#'
#' Design <- createDesign(N = c(10, 20, 30))
#'
#'
#' #~~~~~~~~~~~~~~~~~~~~~~~~
#' #### Step 2 --- Define generate, analyse, and summarise functions
#'
#' # help(Generate)
#' Generate <- function(condition, fixed_objects) {
#'     dat <- with(condition, rnorm(N, 10, 5)) # distributed N(10, 5)
#'     dat
#' }
#'
#' # help(Analyse)
#' Analyse <- function(condition, dat, fixed_objects) {
#'     ret <- c(mean=mean(dat)) # mean of the sample data vector
#'     ret
#' }
#'
#' # help(Summarise)
#' Summarise <- function(condition, results, fixed_objects) {
#'     # mean and SD summary of the sample means
#'     ret <- c(mu=mean(results$mean), SE=sd(results$mean))
#'     ret
#' }
#'
#'
#' #~~~~~~~~~~~~~~~~~~~~~~~~
#' #### Step 3 --- Collect results by looping over the rows in design
#'
#' # run the simulation in testing mode (replications = 2)
#' Final <- runSimulation(design=Design, replications=2,
#'                        generate=Generate, analyse=Analyse, summarise=Summarise)
#' Final
#' (results <- SimResults(Final))
#' results |> group_by(N) |> descript()
#'
#' # reproduce exact simulation
#' Final_rep <- runSimulation(design=Design, replications=2, seed=Final$SEED,
#'                        generate=Generate, analyse=Analyse, summarise=Summarise)
#' Final_rep
#' (results <- SimResults(Final_rep))
#' results |> group_by(N) |> descript()
#'
#' \dontrun{
#' # run with more standard number of replications
#' Final <- runSimulation(design=Design, replications=1000,
#'                        generate=Generate, analyse=Analyse, summarise=Summarise)
#' Final
#' (results <- SimResults(Final))
#' results |> group_by(N) |> descript()
#'
#' #~~~~~~~~~~~~~~~~~~~~~~~~
#' #### Extras
#' # compare SEs estimates to the true SEs from the formula sigma/sqrt(N)
#' 5 / sqrt(Design$N)
#'
#' # To store the results from the analyse function either
#' #   a) omit a definition of summarise() to return all results,
#' #   b) use store_results = TRUE (default) to store results internally and later
#' #      extract with SimResults(), or
#' #   c) pass save_results = TRUE to runSimulation() and read the results in with SimResults()
#' #
#' #   Note that method c) should be adopted for larger simulations, particularly
#' #   if RAM storage could be an issue and error/warning message information is important.
#'
#' # a) approach
#' res <- runSimulation(design=Design, replications=100,
#'                      generate=Generate, analyse=Analyse)
#' res
#'
#' # b) approach (store_results = TRUE by default)
#' res <- runSimulation(design=Design, replications=100,
#'                      generate=Generate, analyse=Analyse, summarise=Summarise)
#' res
#' SimResults(res)
#'
#' # c) approach
#' Final <- runSimulation(design=Design, replications=100, save_results=TRUE,
#'                        generate=Generate, analyse=Analyse, summarise=Summarise)
#'
#' # read-in all conditions (can be memory heavy)
#' res <- SimResults(Final)
#' res
#' head(res[[1]]$results)
#'
#' # just first condition
#' SimResults(Final, which=1)
#'
#' # obtain empirical bootstrapped CIs during an initial run
#' # the simulation was completed (necessarily requires save_results = TRUE)
#' res <- runSimulation(design=Design, replications=1000, boot_method = 'basic',
#'                      generate=Generate, analyse=Analyse, summarise=Summarise)
#' res
#'
#' # alternative bootstrapped CIs that uses saved results via reSummarise().
#' # Default directory save to:
#' dirname <- paste0('SimDesign-results_', unname(Sys.info()['nodename']), "/")
#' res <- reSummarise(summarise=Summarise, dir=dirname, boot_method = 'basic')
#' res
#'
#' # remove the saved results from the hard-drive if you no longer want them
#' SimClean(results = TRUE)
#'
#' }
#'
#'
#' #-------------------------------------------------------------------------------
#' # Example 2: t-test and Welch test when varying sample size, group sizes, and SDs
#'
#' # skeleton functions to be saved and edited
#' SimFunctions()
#'
#' \dontrun{
#' # in real-world simulations it's often better/easier to save
#' # these functions directly to your hard-drive with
#' SimFunctions('my-simulation')
#' }
#'
#' #### Step 1 --- Define your conditions under study and create design data.frame
#'
#' Design <- createDesign(sample_size = c(30, 60, 90, 120),
#'                        group_size_ratio = c(1, 4, 8),
#'                        standard_deviation_ratio = c(.5, 1, 2))
#' Design
#'
#' #~~~~~~~~~~~~~~~~~~~~~~~~
#' #### Step 2 --- Define generate, analyse, and summarise functions
#'
#' Generate <- function(condition, fixed_objects) {
#'     N <- condition$sample_size      # could use Attach() to make objects available
#'     grs <- condition$group_size_ratio
#'     sd <- condition$standard_deviation_ratio
#'     if(grs < 1){
#'         N2 <- N / (1/grs + 1)
#'         N1 <- N - N2
#'     } else {
#'         N1 <- N / (grs + 1)
#'         N2 <- N - N1
#'     }
#'     group1 <- rnorm(N1)
#'     group2 <- rnorm(N2, sd=sd)
#'     dat <- data.frame(group = c(rep('g1', N1), rep('g2', N2)), DV = c(group1, group2))
#'     dat
#' }
#'
#' Analyse <- function(condition, dat, fixed_objects) {
#'     welch <- t.test(DV ~ group, dat)$p.value
#'     independent <- t.test(DV ~ group, dat, var.equal=TRUE)$p.value
#'
#'     # In this function the p values for the t-tests are returned,
#'     #  and make sure to name each element, for future reference
#'     ret <- nc(welch, independent)
#'     ret
#' }
#'
#' Summarise <- function(condition, results, fixed_objects) {
#'     #find results of interest here (e.g., alpha < .1, .05, .01)
#'     ret <- EDR(results, alpha = .05)
#'     ret
#' }
#'
#'
#' #~~~~~~~~~~~~~~~~~~~~~~~~
#' #### Step 3 --- Collect results by looping over the rows in design
#'
#' # first, test to see if it works
#' res <- runSimulation(design=Design, replications=2,
#'                      generate=Generate, analyse=Analyse, summarise=Summarise)
#' res
#'
#' \dontrun{
#' # complete run with 1000 replications per condition
#' res <- runSimulation(design=Design, replications=1000, parallel=TRUE,
#'                      generate=Generate, analyse=Analyse, summarise=Summarise)
#' res
#' View(res)
#'
#' ## save final results to a file upon completion, and play a beep when done
#' runSimulation(design=Design, replications=1000, parallel=TRUE, filename = 'mysim',
#'               generate=Generate, analyse=Analyse, summarise=Summarise, beep=TRUE)
#'
#' ## same as above, but send a notification via Pushbullet upon completion
#' library(RPushbullet) # read-in default JSON file
#' pushbullet_notifier <- new_PushbulletNotifier(verbose_issues = TRUE)
#' runSimulation(design=Design, replications=1000, parallel=TRUE, filename = 'mysim',
#'               generate=Generate, analyse=Analyse, summarise=Summarise,
#'               notification = 'complete', notifier = pushbullet_notifier)
#'
#' ## Submit as RStudio job (requires job package and active RStudio session)
#' job::job({
#'   res <- runSimulation(design=Design, replications=100,
#'                        generate=Generate, analyse=Analyse, summarise=Summarise)
#' }, title='t-test simulation')
#' res  # object res returned to console when completed
#'
#' ## Debug the generate function. See ?browser for help on debugging
#' ##   Type help to see available commands (e.g., n, c, where, ...),
#' ##   ls() to see what has been defined, and type Q to quit the debugger
#' runSimulation(design=Design, replications=1000,
#'               generate=Generate, analyse=Analyse, summarise=Summarise,
#'               parallel=TRUE, debug='generate')
#'
#' ## Alternatively, place a browser() within the desired function line to
#' ##   jump to a specific location
#' Summarise <- function(condition, results, fixed_objects) {
#'     #find results of interest here (e.g., alpha < .1, .05, .01)
#'     browser()
#'     ret <- EDR(results[,nms], alpha = .05)
#'     ret
#' }
#'
#' ## The following debugs the analyse function for the
#' ## second row of the Design input
#' runSimulation(design=Design, replications=1000,
#'               generate=Generate, analyse=Analyse, summarise=Summarise,
#'               parallel=TRUE, debug='analyse-2')
#'
#' }
#'
#'
#' ####################################
#'
#' \dontrun{
#' ## Network linked via ssh (two way ssh key-paired connection must be
#' ## possible between master and slave nodes)
#' ##
#' ## Define IP addresses, including primary IP
#' primary <- '192.168.2.20'
#' IPs <- list(
#'     list(host=primary, user='phil', ncore=8),
#'     list(host='192.168.2.17', user='phil', ncore=8)
#' )
#' spec <- lapply(IPs, function(IP)
#'                    rep(list(list(host=IP$host, user=IP$user)), IP$ncore))
#' spec <- unlist(spec, recursive=FALSE)
#'
#' cl <- parallel::makeCluster(type='PSOCK', master=primary, spec=spec)
#' res <- runSimulation(design=Design, replications=1000, parallel = TRUE,
#'                      generate=Generate, analyse=Analyse, summarise=Summarise, cl=cl)
#'
#'
#' ## Using parallel='future' to allow the future framework to be used instead
#' library(future) # future structure to be used internally
#' plan(multisession) # specify different plan (default is sequential)
#'
#' res <- runSimulation(design=Design, replications=100, parallel='future',
#'                      generate=Generate, analyse=Analyse, summarise=Summarise)
#' head(res)
#'
#' # The progressr package is used for progress reporting with futures. To redefine
#' #  use progressr::handlers() (see below)
#' library(progressr)
#' with_progress(res <- runSimulation(design=Design, replications=100, parallel='future',
#'                      generate=Generate, analyse=Analyse, summarise=Summarise))
#' head(res)
#'
#' # re-define progressr's bar (below requires cli)
#' handlers(handler_pbcol(
#'    adjust = 1.0,
#'    complete = function(s) cli::bg_red(cli::col_black(s)),
#'    incomplete = function(s) cli::bg_cyan(cli::col_black(s))
#' ))
#'
#' with_progress(res <- runSimulation(design=Design, replications=100, parallel='future',
#'                      generate=Generate, analyse=Analyse, summarise=Summarise))
#'
#' # reset future computing plan when complete (good practice)
#' plan(sequential)
#'
#' }
#'
#' ####################################
#'
#' ###### Post-analysis: Analyze the results via functions like lm() or SimAnova(), and create
#' ###### tables(dplyr) or plots (ggplot2) to help visualize the results.
#' ###### This is where you get to be a data analyst!
#'
#'
#' library(dplyr)
#' res %>% summarise(mean(welch), mean(independent))
#' res %>% group_by(standard_deviation_ratio, group_size_ratio) %>%
#'    summarise(mean(welch), mean(independent))
#'
#' # quick ANOVA analysis method with all two-way interactions
#' SimAnova( ~ (sample_size + group_size_ratio + standard_deviation_ratio)^2, res,
#'   rates = TRUE)
#'
#' # or more specific ANOVAs
#' SimAnova(independent ~ (group_size_ratio + standard_deviation_ratio)^2,
#'     res, rates = TRUE)
#'
#' # make some plots
#' library(ggplot2)
#' library(tidyr)
#' dd <- res %>%
#'    select(group_size_ratio, standard_deviation_ratio, welch, independent) %>%
#'    pivot_longer(cols=c('welch', 'independent'), names_to = 'stats')
#' dd
#'
#' ggplot(dd, aes(factor(group_size_ratio), value)) + geom_boxplot() +
#'     geom_abline(intercept=0.05, slope=0, col = 'red') +
#'     geom_abline(intercept=0.075, slope=0, col = 'red', linetype='dotted') +
#'     geom_abline(intercept=0.025, slope=0, col = 'red', linetype='dotted') +
#'     facet_wrap(~stats)
#'
#' ggplot(dd, aes(factor(group_size_ratio), value, fill = factor(standard_deviation_ratio))) +
#'     geom_boxplot() + geom_abline(intercept=0.05, slope=0, col = 'red') +
#'     geom_abline(intercept=0.075, slope=0, col = 'red', linetype='dotted') +
#'     geom_abline(intercept=0.025, slope=0, col = 'red', linetype='dotted') +
#'     facet_grid(stats~standard_deviation_ratio) +
#'     theme(legend.position = 'none')
#'
#' #-------------------------------------------------------------------------------
#' # Example with prepare() function - Loading pre-computed objects
#'
#' \dontrun{
#'
#' # Step 1: Pre-generate expensive objects offline (can be parallelized)
#' Design <- createDesign(N = c(10, 20), rho = c(0.3, 0.7))
#'
#' # Create directory for storing prepared objects
#' dir.create('prepared_objects', showWarnings = FALSE)
#'
#' # Generate and save correlation matrices for each condition
#' for(i in 1:nrow(Design)) {
#'   cond <- Design[i, ]
#'
#'   # Generate correlation matrix
#'   corr_matrix <- matrix(cond$rho, nrow=cond$N, ncol=cond$N)
#'   diag(corr_matrix) <- 1
#'
#'   # Create filename based on design parameters
#'   fname <- paste0('prepared_objects/N', cond$N, '_rho', cond$rho, '.rds')
#'
#'   # Save to disk
#'   saveRDS(corr_matrix, file = fname)
#' }
#'
#' # Step 2: Use prepare() to load these objects during simulation
#' prepare <- function(condition, fixed_objects) {
#'   # Create matching filename
#'   fname <- paste0('prepared_objects/N', condition$N,
#'                   '_rho', condition$rho, '.rds')
#'
#'   # Load the pre-computed correlation matrix
#'   fixed_objects$corr_matrix <- readRDS(fname)
#'
#'   return(fixed_objects)
#' }
#'
#' generate <- function(condition, fixed_objects) {
#'   # Use the loaded correlation matrix to generate multivariate data
#'   dat <- MASS::mvrnorm(n = 50,
#'                        mu = rep(0, condition$N),
#'                        Sigma = fixed_objects$corr_matrix)
#'   data.frame(dat)
#' }
#'
#' analyse <- function(condition, dat, fixed_objects) {
#'   # Calculate mean correlation in generated data
#'   obs_corr <- cor(dat)
#'   c(mean_corr = mean(obs_corr[lower.tri(obs_corr)]))
#' }
#'
#' summarise <- function(condition, results, fixed_objects) {
#'   c(mean_corr = mean(results$mean_corr))
#' }
#'
#' # Run simulation - prepare() loads objects efficiently
#' results <- runSimulation(design = Design,
#'                          replications = 2,
#'                          prepare = prepare,
#'                          generate = generate,
#'                          analyse = analyse,
#'                          summarise = summarise)
#'
#' results
#'
#' # Cleanup
#' SimClean(dirs='prepared_objects')
#'
#' }
#'
runSimulation <- function(design, replications, generate, analyse, summarise,
                          prepare = NULL, fixed_objects = NULL, packages = NULL, filename = NULL,
                          debug = 'none', load_seed = NULL, load_seed_prepare = NULL,
                          save = any(replications > 2),
                          store_results = TRUE, save_results = FALSE,
                          parallel = FALSE,
                          ncores = min(parallelly::availableCores(omit = 1L), replications),
                          cl = NULL, notification = 'none', notifier = NULL,
                          beep = FALSE, sound = 1, check.globals = FALSE,
                          CI = .95, seed = NULL, boot_method='none', boot_draws = 1000L,
                          max_errors = 50L, resume = TRUE, save_details = list(),
                          control = list(), not_parallel = NULL, progress = TRUE,
                          verbose)
{
    if(missing(verbose))
        verbose <- interactive() || on_HPC.cluster()
    max_time.start <- if(is.null(control$max_time.start))
        proc.time()[3L] else control$max_time.start

    #### input checks
    stopifnot(!missing(analyse))
    control <- check_control(control, save_details=save_details, replications=replications,
                             verbose=verbose)
    resume.row <- NA
    if(is.numeric(resume)){
        resume.row <- resume
        resume <- TRUE
    }
    GENERATE_FUNCTIONS <- ANALYSE_FUNCTIONS <- TRY_ALL_ANALYSE <- NULL
    if(is.character(parallel)){
        useFuture <- tolower(parallel) == 'future'
        parallel <- TRUE
    } else useFuture <- FALSE
    random_seed <- is.null(seed)
    if(random_seed)
        seed <- genSeeds(design)
    if(debug != 'none'){
        if(grepl('-', debug)){
            tmp <- strsplit(debug, '-')[[1]]
            debug <- tmp[1L]
            design <- design[as.integer(tmp[2L]), , drop=FALSE]
            seed <- seed[as.integer(tmp[2L])]
        }
    }
    useGenerate <- TRUE
    if(missing(generate) && !missing(analyse)){
        generate <- function(condition, dat, fixed_objects){}
        useGenerate <- FALSE
    }
    if(is.list(generate)){
        picked <- check_function_list(generate, 'generate', debug=debug)
        debug <- picked$debug
        if(is.null(picked$single)){
            .SIMDENV$GENERATE_FUNCTIONS <- GENERATE_FUNCTIONS <- picked$all
            on.exit(.SIMDENV$GENERATE_FUNCTIONS <- NULL, add = TRUE)
            generate <- combined_Generate
        } else generate <- picked$single
    }
    if(is.list(analyse)){
        picked <- check_function_list(analyse, 'analyse', debug=debug)
        debug <- picked$debug
        if(is.null(picked$single)){
            .SIMDENV$ANALYSE_FUNCTIONS <- ANALYSE_FUNCTIONS <- picked$all
            on.exit(.SIMDENV$ANALYSE_FUNCTIONS <- .SIMDENV$TRY_ALL_ANALYSE <- NULL,
                    add = TRUE)
            .SIMDENV$TRY_ALL_ANALYSE <- TRY_ALL_ANALYSE  <-
                ifelse(is.null(control$try_all_analyse),
                       TRUE, control$try_all_analyse)
            analyse <- combined_Analyses
        } else analyse <- picked$single
    }
    if(beep) check_suggested('beepr', 'beep = TRUE') # before running the simulation
    stopifnot(notification %in% c('none', 'condition', 'complete'))
    if(notification != "none" && is.null(notifier)) {
        stop(
            "You requested notifications but did not provide a 'notifier'.\n",
            "Use 'listAvailableNotifiers()' to see built-in options, or create ",
            "your own notifier (see ?new_Notifier)."
        )
    }
    flags <- control_flags(control)
    save_seeds <- flags$save_seeds
    if(verbose){
        if(any(replications >= 200))
            if(!save_results && !store_results)
                message(c('NOTE: using save_results or store_results is ',
                        'recommended for higher replication simulations'))
    }
    NA_summarise <- FALSE
    if(!missing(summarise)){
        NA_summarise <- if(!is.function(summarise) && is.na(summarise)) TRUE else FALSE
        if(NA_summarise){
            summarise <- function(condition, results, fixed_objects){0}
            if(!save_results)
                message('NA value for summarise input supplied; automatically setting save_results to TRUE\n')
            save <- save_results <- TRUE
        }
    } else save <- FALSE
    if(is.null(.SIMDENV$FromSimSolve)){ # SimSolve() has compiled them already
        generate <- compiler::cmpfun(generate)
        analyse <- compiler::cmpfun(analyse)
    }
    if(!verbose) progress <- FALSE
    files <- file_locations(save_details, filename=filename)
    filename <- files$filename
    if(!is.null(cl)) parallel <- TRUE
    if(!is.null(load_seed)) seed <- NULL
    debug <- tolower(debug)
    summarise_asis <- FALSE
    if(missing(summarise)){
        summarise <- function(condition, results, fixed_objects) results
        summarise_asis <- TRUE
        if(save || save_results)
            message("save-based inputs not used when summarise input is missing.
                    Consider passing summarise=NA instead")
        save <- save_results <- FALSE
    }
    Functions <- list(generate=generate, analyse=analyse, summarise=summarise)
    dummy_run <- FALSE
    if(missing(design)){
        design <- createDesign(dummy_run=NA)
        dummy_run <- TRUE
    }
    if(nrow(design) == 1L)
        store_results <- TRUE
    if(is.null(attr(design, 'Design.ID')))
        attr(design, 'Design.ID') <- 1L:nrow(design)
    Design.ID <- attr(design, 'Design.ID')
    if(save_results) store_results <- FALSE
    SimSolveRun <- !is.null(attr(design, 'SimSolve'))
    stopifnot(!missing(replications))
    replications <- as.integer(replications)
    if(length(replications) == 1L)
        replications <- rep(replications, nrow(design))
    stopifnot("length of replications not equal to nrow(design)"=
                  nrow(design) == length(replications))
    if(length(attr(design, 'Design.ID')) > length(unique(attr(design, 'Design.ID')))){
        stopifnot('design constructed with expandDesign() must have exactly one seed'=length(unique(seed)) == 1)
        seed <- genSeeds(design, iseed=seed)
    }
    if(!is.null(seed))
        stopifnot(nrow(design) == length(seed) || length(seed) == 1)
    check_user_functions(Functions, prepare=prepare)
    start <- 1L; end <- nrow(design)
    if(!is.null(load_seed)){
        load_seed <- unpad_seed(load_seed)
        if(length(load_seed) == 7L){
            rngkind <- RNGkind()
            RNGkind("L'Ecuyer-CMRG")
            on.exit(RNGkind(rngkind[1L]), add = TRUE)
        }
        save <- save_seeds <- parallel <- useFuture <- FALSE
        replications <- rep(1L, nrow(design))
        if(is.character(load_seed)){
            load_seed2 <- gsub('design-row-', '', load_seed)
            start <- end <- as.numeric(gsub('/.*', '', load_seed2))
            load_seed <- paste0(files$save_seeds_dirname, '/', load_seed)
        }
        load_seed <- read_seed(load_seed)
        stopifnot(is.integer(load_seed))
    }
    # Validate load_seed_prepare (same logic as load_seed)
    if(!is.null(load_seed_prepare)){
        if(length(load_seed_prepare) == 7L){
            rngkind <- RNGkind()
            RNGkind("L'Ecuyer-CMRG")
            on.exit(RNGkind(rngkind[1L]), add = TRUE)
        }
        # Only prepend save_seeds_dirname if it's a relative path to a saved prepare seed
        if(is.character(load_seed_prepare) && !file.exists(load_seed_prepare))
            load_seed_prepare <- paste0(files$save_seeds_dirname, '/', load_seed_prepare)
        load_seed_prepare <- read_seed(load_seed_prepare)
        stopifnot(is.integer(load_seed_prepare))
    }
    packages <- needed_packages(packages)
    # inspect every user-supplied function (including list elements)
    user_funs <- c(Functions, GENERATE_FUNCTIONS, ANALYSE_FUNCTIONS, list(prepare))
    if(any(vapply(user_funs, uses_call, logical(1L), name='browser'))){
        if(verbose && parallel)
            message(paste0('A browser() call was detected. Parallel processing/object ',
                    'saving will be disabled while visible'))
        save <- save_results <- save_seeds <- parallel <- useFuture <- FALSE
    }
    if(any(vapply(user_funs, uses_call, logical(1L), name='attach')))
        stop('Did you mean to use Attach() instead of attach()?', call.=FALSE)
    was_tibble <- is(design, 'tbl') || is(design, 'tbl_df')
    design <- check_design(design, replications=replications, debug=debug,
                           analyse_list=!is.null(ANALYSE_FUNCTIONS),
                           include_replication_index=flags$include_replication_index)
    use_try  <- debug != 'error'
    if(debug != 'none' && use_try){
        max_errors <- 5L
        save <- save_results <- save_seeds <- FALSE
        if(!(debug %in% 'summarise')) parallel <- useFuture <- FALSE
        if(debug == 'all'){
            debug(Functions[['generate']]); debug(Functions[['analyse']])
            debug(Functions[['summarise']])
            on.exit({undebug(Functions[['generate']]); undebug(Functions[['analyse']])
                undebug(Functions[['summarise']])}, add = TRUE)
        } else {
            debug(Functions[[debug]])
            on.exit(undebug(Functions[[debug]]), add = TRUE)
        }
    }

    #### cluster
    # (the calling environments are located relative to this function)
    export_funs <- parent_env_fun(control$global_fun_level)
    load_balance <- if(is.null(control$load_balance)) !useFuture && !SimSolveRun
        else control$load_balance
    if(parallel && !useFuture){
        if(is.null(cl)){
            if(control$use_mirai && load_balance && control$replication_streams){
                cl <- balanced_daemons(ncores)
                on.exit(stop_daemons(cl), add = TRUE)
            } else if(control$use_mirai){
                cl <- mirai::make_cluster(ncores)
                on.exit(mirai::stop_cluster(cl), add = TRUE)
            } else {
                cl <- parallel::makeCluster(ncores, type=flags$type)
                on.exit(parallel::stopCluster(cl), add = TRUE)
            }
        }
        export_to_workers(cl, export_funs, envir=parent.frame(1L))
        export_function_lists(cl, GENERATE_FUNCTIONS=GENERATE_FUNCTIONS,
                              ANALYSE_FUNCTIONS=ANALYSE_FUNCTIONS,
                              TRY_ALL_ANALYSE=TRY_ALL_ANALYSE, prepare=prepare)
        if(verbose)
            message(sprintf("\nNumber of cores used in cluster: %i", length(cl)))
    }
    if(check.globals){
        globals <- find_globals(list(generate, analyse, summarise, prepare))
        return(setdiff(globals, c(names(design), names(fixed_objects))))
    }

    # to recognise results that were created with other functions
    code <- if(!SimSolveRun)
        list(generate=function_code(if(is.null(GENERATE_FUNCTIONS)) generate else GENERATE_FUNCTIONS),
             analyse=function_code(if(is.null(ANALYSE_FUNCTIONS)) analyse else ANALYSE_FUNCTIONS),
             summarise=function_code(summarise), prepare=function_code(prepare))

    #### resume
    Result_list <- vector('list', nrow(design))
    names(Result_list) <- rownames(design)
    resuming <- resume && files$tmpfilename %in% dir(files$out_rootdir) &&
        is.null(load_seed) && debug == 'none'
    if(resuming){
        resumed <- resume_rows(design, files=files, resume.row=resume.row, verbose=verbose,
                               new_seed=if(!random_seed) seed, code=code, replications=replications)
        Result_list <- resumed$Result_list
        start <- resumed$start
        files <- resumed$files
        seed <- if(random_seed) resumed_seed(seed, stored=resumed$seed)
            else resumed_seed(seed, stored=resumed$seed, rows=seq_len(start - 1L))
    }
    TIME0 <- proc.time()[3L]
    if(save_results){
        save <- TRUE
        files <- setup_results_dir(files, resuming=resuming, start=start, verbose=verbose)
    }
    if(save_seeds){
        save <- TRUE
        files <- setup_seeds_dir(files, resuming=resuming, verbose=verbose)
    }
    load_packages(packages)
    if(files$safe && parallel)
        check_worker_packages(packages, cl=cl, parallel=parallel, useFuture=useFuture)
    if(is.null(attr(Result_list, 'SimDesign_names')))
        attr(Result_list, 'SimDesign_names') <-
        c(save_results_dirname=file.path(files$out_rootdir, files$save_results_dirname),
          save_seeds_dirname=file.path(files$out_rootdir, files$save_seeds_dirname),
          design_names=paste0(colnames(design), collapse=';'))
    attr(Result_list, 'seed') <- seed
    checkpoint <- if(save && !is.null(files$checkpoint))
        list(size=files$checkpoint, files=files, verbose=verbose,
             code=code[c('generate', 'analyse', 'prepare')])
    if(is.null(checkpoint)){
        if(!is.null(files$checkpoint) && any(replications > 2L) && debug == 'none' &&
           is.null(load_seed))
            warning('save_details$checkpoint has no effect without save = TRUE and a ',
                    'summarise function', call.=FALSE)
    } else if(!resuming) start_tempfile(Result_list, files=files)
    if(progress) verbose <- TRUE

    #### design rows
    analyse_row <- function(i, condition)
        Analysis(Functions=Functions, condition=condition, condition.row=i,
                 replications=replications[i], fixed_objects=fixed_objects,
                 prepare=prepare, load_seed_prepare=load_seed_prepare,
                 cl=if(i %in% not_parallel) NULL else cl,
                 useFuture=if(i %in% not_parallel) FALSE else useFuture,
                 seed=seed[i], load_seed=load_seed,
                 boot_method=boot_method, boot_draws=boot_draws, CI=CI,
                 save_results=save_results, save_seeds=save_seeds,
                 save_results_out_rootdir=files$out_rootdir,
                 save_results_dirname=files$save_results_dirname,
                 save_results_filename=files$save_results_filename,
                 save_seeds_dirname=files$save_seeds_dirname,
                 checkpoint=if(!is.null(checkpoint)) c(checkpoint, row=i),
                 store_results=store_results && !summarise_asis,
                 store_Random.seeds=flags$store_Random.seeds,
                 store_warning_seeds=flags$store_warning_seeds,
                 allow_na=flags$allow_na, allow_nan=flags$allow_nan,
                 warnings_as_errors=flags$warnings_as_errors,
                 stop_on_fatal=flags$stop_on_fatal, max_errors=max_errors,
                 include_replication_index=flags$include_replication_index,
                 max_time.start=max_time.start, max_time=flags$max_time,
                 multirow=nrow(design) > 1L, summarise_asis=summarise_asis,
                 useGenerate=useGenerate, useAnalyseHandler=control$useAnalyseHandler,
                 progress=progress, use_try=use_try,
                 allow_gen_errors=!SimSolveRun, logging=control$logging,
                 replication_streams=control$replication_streams,
                 load_balance=load_balance)
    rows <- run_rows(analyse_row, design=design, rows=start:end, Result_list=Result_list,
                     replications=replications, summarise=summarise,
                     fixed_objects=fixed_objects, was_tibble=was_tibble,
                     summarise_asis=summarise_asis, SimSolveRun=SimSolveRun,
                     store_results=store_results, save=save, save_seeds=save_seeds,
                     code=code, seed=seed, files=files, print_RAM=flags$print_RAM, max_RAM=flags$max_RAM,
                     max_time=flags$max_time, TIME0=TIME0,
                     notification=notification, notifier=notifier,
                     verbose=verbose, progress=progress)
    if(!is.null(rows$SimSolve)) return(rows$SimSolve)
    Result_list <- rows$Result_list
    attr(Result_list, 'SimDesign_names') <- attr(Result_list, 'seed') <- NULL
    if(rows$terminated_early){
        keep <- rows$keep
        design <- design[keep, , drop=FALSE]
        replications <- replications[keep]
        Design.ID <- Design.ID[keep]
        if(length(seed) > 1L) seed <- seed[keep]
    }

    #### final assembly
    if(summarise_asis){
        ret <- assemble_raw_results(Result_list, design=design)
        if(notification %in% c('condition', 'complete'))
            notify_single_or_list(notifier, "complete",
                                  list(final = notification_totals(rows$raw_info)))
        if(beep)
            beepr::beep(sound=sound)
        return(ret)
    }
    if(NA_summarise){
        Result_list <- lapply(Result_list, function(x){
            x$value <- NULL
            x
        })
    }
    stored_results <- if(store_results) assemble_stored_results(Result_list, design=design)
    if(verbose && nrow(design) > 1L)
        message('\nSimulation complete. Total execution time: ',
                timeFormater_internal(sum(row_times(Result_list))), "\n")
    seeds <- collect_seeds(Result_list, store_Random.seeds=flags$store_Random.seeds)
    Final <- assemble_table(Result_list, design=design, replications=replications, seed=seed,
                            memory_used=rows$memory_used, stop_on_fatal=flags$stop_on_fatal)
    filename <- unique_filename(filename, safe=files$safe, verbose=verbose)
    pick <- c(save_results, save_seeds)
    if(!is.null(filename)) pick <- c(save, pick)
    attr(Final, 'extra_info') <- list(sessionInfo = cached_session_info(),
                                      packages=package_versions(packages),
                                      save_info = c(filename=filename,
                                                    save_results_dirname=files$save_results_dirname,
                                                    save_seeds_dirname=files$save_seeds_dirname)[pick],
                                      seeds=seed, stored_Random.seeds_list=seeds$stored_Random.seeds,
                                      ncores = if(parallel) length(cl) else 1L,
                                      number_of_conditions = nrow(design),
                                      date_completed = noquote(date()),
                                      total_elapsed_time = sum(Final$SIM_TIME),
                                      error_seeds=dplyr::as_tibble(seeds$error),
                                      warning_seeds=dplyr::as_tibble(seeds$warning),
                                      prepare_seeds=seeds$prepare,
                                      prepare_error_seeds=seeds$prepare_error,
                                      stored_results = stored_results,
                                      Design.ID=Design.ID,
                                      log_times=lapply(unname(Result_list), function(x)
                                          dplyr::as_tibble(attr(x, "generate_analyse_times"))),
                                      fixed_objects=fixed_objects,
                                      code=code,
                                      functions=list(Generate=generate, Analyse=analyse, Summarise=summarise))
    if(dummy_run) Final$dummy_run <- NULL
    class(Final) <- c('SimDesign', class(Final))
    if(!is.null(filename)){ #save file
        if(verbose)
            message(paste('\nSaving simulation results to file:', filename))
        saveRDS(Final, file.path(files$out_rootdir, filename))
    }
    if((save || save_results || save_seeds) && !rows$terminated_early)
        remove_tempfiles(files)
    if(notification %in% c('condition', 'complete')) notify_single_or_list(notifier, "complete", list(final = Final))
    if(beep)
        beepr::beep(sound=sound)
    return(Final)
}

#' @rdname runSimulation
#' @param object SimDesign object returned from \code{\link{runSimulation}}
#' @param ... additional arguments
#' @export
summary.SimDesign <- function(object, ...){
    ret <- attr(object, 'extra_info')
    ret$total_elapsed_time <- noquote(
        timeFormater_internal(ret$total_elapsed_time, TRUE))
    ret$stored_results <- NULL
    ret$error_seeds <- NULL
    ret$warning_seeds <- NULL
    ret$summarise_list <- NULL
    ret$log_times <- NULL
    ret$collected_seeds <- NULL
    ret$prepare_seeds <- NULL
    ret$functions <- NULL
    ret$code <- NULL

    ret <- ret[!sapply(ret, is.null)]
    ret
}

#' @param x SimDesign object returned from \code{\link{runSimulation}}
#' @param list2char logical; for \code{tibble} object re-evaluate list elements
#'   as character vectors for better printing of the levels? Note that this
#'   does not change the original classes of the object, just how they are printed.
#'   Default is TRUE
#' @rdname runSimulation
#' @export
print.SimDesign <- function(x, list2char = TRUE, ...){
    org <- x
    if(suppressWarnings(!is.null(x$SIM_TIME)))
        x$SIM_TIME <- sapply(x$SIM_TIME, function(x)
            noquote(timeFormater_internal(x)))
    class(x) <- c('Design', class(x)[-1L])
    print(x=x, list2char=list2char, ...)
    invisible(org)
}
