#' Template-based generation of the Generate-Analyse-Summarise functions
#'
#' This function prints template versions of the required \code{Design} and Generate-Analyse-Summarise functions
#' for \code{SimDesign} to run simulations. Templated output comes complete with the correct inputs,
#' class of outputs, and optional comments to help with the initial definitions.
#' Use this at the start of your Monte Carlo simulation study. Following
#' the definition of the \code{SimDesign} template file please refer to the detailed the information
#' in \code{\link{runSimulation}} for how to edit this template to make a working simulation study.
#'
#' The recommended approach to organizing Monte Carlo simulation files is to first save the template generated
#' by this function to the hard-drive by passing a suitable \code{filename} argument
#' (which, if users are interacting
#' with R via the RStudio IDE, will also open the template file after it has been saved).
#' For larger simulations, two
#' separate files could also be used (achieved by changing \code{out.files}),
#' and may be easier for debugging/sourcing the simulation code; however, this is a
#' matter of preference and does not change any functionality in the package.
#'
#' @param filename a character vector indicating whether the output should be saved to two respective files
#'   containing the simulation design and the functional components, respectively. Using this option
#'   is generally the recommended approach when beginning to write a Monte Carlo simulation
#'
#' @param dir the directory to write the files to. Default is the working directory
#'
#' @param comments logical; include helpful comments? Default is \code{FALSE}
#'
#' @param save_structure character indicating the number of files to break the simulation code into
#'   when \code{filename} is included (default is 'single' for one file). When \code{save_structure = 'double'} the
#'   output is saved to two separate files containing the functions and design definitions,
#'   and when \code{save_structure = 'all'} the generate, analyse, summarise, and execution code are all saved into
#'   separate files. The purpose of this structure is because multiple structured files
#'   often makes organization and debugging slightly easier for larger Monte Carlo simulations, though, in principle,
#'   all files could be stored in a single R script
#'
#' @param extra_file logical; should an extra file be saved containing user-defined functions or objects?
#'   Default is \code{FALSE}
#'
#' @param summarise include \code{summarise} function? Default is \code{TRUE}
#'
#' @param nAnalyses number of analysis functions to create (default is 1). Increasing the value
#'   of this argument when independent analysis are being performed allows function definitions
#'   to be better partitioned and potentially more modular
#'
#' @param nGenerate number of generate functions to create (default is 1). Increase the value
#'   of this argument when when the data generation functions are very different and should
#'   be isolated from each other (otherwise, if there is much in common between the generate
#'   steps, the default of 1 should be preferred). Otherwise, if \code{nGenerate == 0}
#'   then no generate function will be provided and instead this data-generation
#'   step can be defined in the analysis function(s) (only recommended for smaller simulations)
#'
#' @param openFiles logical; after files have been generated, open them in your text editor
#'   (e.g., if Rstudio is running the scripts will open in a new tab)?
#'
#' @param SimSolve logical; should the template be generated that is intended for a
#'   \code{\link{SimSolve}} implementation? Default is \code{FALSE}
#'
#' @param spin_header logical; include a basic \code{knitr::spin} header to allow the simulation
#'   to be knitted? Default is \code{TRUE}. For those less familiar with \code{spin} documents
#'   see \code{https://bookdown.org/yihui/rmarkdown-cookbook/spin.html} for further details
#'
#' @param clip logical; use the `clipr` package to copy the simulation template to the
#'  OS clipboard? Requires this package to be installed
#'
#' @param from (optional) name of an existing \code{.R} file containing a simulation, such as one
#'   previously created with \code{SimFunctions()}, to use in place of the blank template.
#'   See the section below for details
#'
#' @section Adding functions to an existing simulation:
#'
#' When \code{from} is supplied the code in this file is copied as-is, including any comments and
#' formatting, and only the structural pieces that are missing are added to the copy.
#' The original file is never modified. The copy is saved to \code{filename}, or printed to the
#' console if this was not supplied. Specifically,
#'
#' \itemize{
#'   \item \code{nAnalyses} and \code{nGenerate} are the total number of functions
#'     that the new file should contain. For instance, if the file already contains one analysis
#'     function then \code{nAnalyses = 3} adds two template functions. If omitted then
#'     the number of functions in the file is left as it is
#'   \item \code{summarise = TRUE} adds a \code{Summarise()} function if there currently is none
#'   \item the new functions are included in the \code{generate}, \code{analyse}, and
#'     \code{summarise} inputs of each \code{\link{runSimulation}},
#'     \code{\link{runArraySimulation}}, or \code{\link{SimSolve}} call in the file
#' }
#'
#' Existing functions are neither renamed nor removed. If the functions are
#' stored in separate files that the simulation loads via \code{source()} then supply the main file
#' (the one that runs the simulation). The new functions are then added to the copy of
#' this main file, while the sourced files are left as they are.
#'
#' Note that when a second analysis function is added the names of the results change
#' (e.g., \code{p} becomes \code{A1.p}), which may require changes to the \code{Summarise()} function.
#' New generate functions start with \code{\link{GenerateIf}}, and should be given the design
#' conditions in which they are to replace the existing generate function.
#'
#' @return invisibly returns \code{NULL}. Called to print the template to the console, or to write it
#'   to the files or clipboard
#'
#' @aliases SimFunctions
#'
#' @seealso \code{\link{runSimulation}}
#'
#' @export SimFunctions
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
#' @author Phil Chalmers \email{rphilip.chalmers@@gmail.com}
#'
#' @examples
#'
#' SimFunctions()
#' SimFunctions(comments = TRUE) #with helpful comments
#'
#' \dontrun{
#'
#' # write output files to a single file with comments
#' SimFunctions('mysim', comments = TRUE)
#'
#' # Multiple analysis functions for optional partitioning
#' SimFunctions(nAnalyses = 2)
#' SimFunctions(nAnalyses = 3)
#'
#' # Multiple analysis + generate functions
#' SimFunctions(nAnalyses = 2, nGenerate=2)
#'
#' # save multiple files for the purpose of designing larger simulations
#' #  (also include extra_file for user-defined objects/functions)
#' SimFunctions('myBigSim', save_structure = 'all',
#'    nAnalyses = 3, nGenerate=2, extra_file = TRUE)
#'
#' # after editing mysim.R, create mysim2.R that contains the same code along with
#' #   two more analysis functions and one more generate function
#' SimFunctions('mysim2', from = 'mysim.R', nAnalyses = 3, nGenerate = 2)
#'
#' }
#'
SimFunctions <- function(filename = NULL, dir = getwd(),
                         save_structure = 'single', extra_file = FALSE,
                         nAnalyses = 1, nGenerate = 1,
                         summarise = TRUE, comments = FALSE, openFiles = TRUE,
                         clip = FALSE, spin_header = TRUE, SimSolve = FALSE,
                         from = NULL){
    if(!is.null(from)){
        # structure, header, and type of simulation are those of the existing file
        fixed <- c(save_structure = !missing(save_structure), extra_file = !missing(extra_file),
                   spin_header = !missing(spin_header), SimSolve = !missing(SimSolve))
        if(any(fixed))
            stop(sprintf('The following cannot be changed when using the from input: %s',
                         paste0(names(fixed)[fixed], collapse=', ')), call.=FALSE)
        return(modify_simulation_file(from, filename=filename, dir=dir,
                                      nAnalyses = if(!missing(nAnalyses)) nAnalyses,
                                      nGenerate = if(!missing(nGenerate)) nGenerate,
                                      summarise = if(!missing(summarise)) summarise,
                                      comments=comments, openFiles=openFiles, clip=clip))
    }
    generate <- TRUE
    if(clip) check_suggested('clipr', 'clip = TRUE')
    if(clip && is.null(filename))
        filename <- tempfile()
    if(nGenerate == 0L)
        generate <- FALSE
    if(save_structure == 'single'){
        out.files <- 1
    } else if(save_structure == 'double'){
        out.files <- 2
    } else if(save_structure == 'all'){
        out.files <- 4
    } else {
        stop('Specified save_structure is invalid', call.=FALSE)
    }
    stopifnot(out.files %in% c(1,2,4))
    stopifnot(nAnalyses >= 1)

    SPIN <- function(){
        if(is.null(filename)) return(invisible(NULL))
        cat('#\' --- \n')
        cat('#\' title: \"Simulation title\"\n')
        cat('#\' output:\n')
        cat('#\'   html_document:\n')
        cat('#\'     theme: readable\n')
        cat('#\'     code_download: true\n')
        cat('#\' ---\n\n\n')
    }
    LINE <- function()
        cat('#-------------------------------------------------------------------\n')
    HEAD <- function(){
        LINE()
        cat('\nlibrary(SimDesign)\n')
        if(comments)
            cat('\n### Define design conditions')
        cat('\nDesign <- createDesign(factor1 = NA,
                       factor2 = NA)\n\n')
        if(!is.null(filename) && out.files == 2L){
            if(comments) cat('### Source in essential functions\n')
            cat('# setwd(\"', dir, '\")', sep='')
            cat('\nsource(\"', paste0(filename, '-functions.R\"'), ')', sep='')
            if(extra_file)
                cat('\nsource(\"', paste0(filename, '-extras.R\"'), ')', sep='')
            cat('\n\n')
        }
        if(!is.null(filename) && out.files == 4L){
            if(comments) cat('### Source in essential functions\n')
            cat('# setwd(\"', dir, '\")', sep='')
            if(generate) cat('\nsource(\"', paste0(filename, '-generate.R\"'), ')', sep='')
            cat('\nsource(\"', paste0(filename, '-analyse.R\"'), ')', sep='')
            if(summarise) cat('\nsource(\"', paste0(filename, '-summarise.R\"'), ')', sep='')
            if(extra_file)
                cat('\nsource(\"', paste0(filename, '-extras.R\"'), ')\n', sep='')
            cat('\n\n')
        }
    }

    FUNCTIONS <- function(add.gen=TRUE, add.analyse=TRUE, add.summarise=TRUE){
        LINE()
        if(comments) cat('\n### Define essential simulation functions\n')
        if(generate && add.gen){
            if(nGenerate == 1L){
                cat(template_generate('Generate', comments=comments))
            } else {
                for(i in 1L:nGenerate)
                    cat(template_generate(paste0('Generate.G', i), comments=comments,
                                          GenerateIf = i < nGenerate))
                cat('\n')
                LINE()
            }
        }
        if(add.analyse){
            if(nAnalyses == 1L){
                cat(template_analyse('Analyse', comments=comments))
                cat('\n')
            } else {
                for(i in 1L:nAnalyses)
                    cat(template_analyse(paste0('Analyse.A', i), comments=comments))
                cat('\n')
                LINE()
                cat('\n')
            }
        }
        if(summarise && add.summarise){
            cat(template_summarise(comments=comments, SimSolve=SimSolve))
            cat('\n')
            LINE()
            cat('\n')
        }
    }

    TAIL <- function(){
        if(comments) cat('### Run the simulation\n')
        if(nAnalyses==1L && nGenerate==1L){
            if(SimSolve){
                cat('solved <- SimSolve(design=Design, b=VALUE, interval=RANGE,',
                    if(generate) 'generate=Generate, ')
                cat(sprintf('\n                     analyse=Analyse%s',
                            if(summarise) ', summarise=Summarise)' else ')'))

            } else {
                cat('res <- runSimulation(design=Design, replications=2,',
                    if(generate) 'generate=Generate, ')
                cat(sprintf('\n                     analyse=Analyse%s',
                            if(summarise) ', summarise=Summarise)' else ')'))
            }
        } else {
            Analyse_string <- if(nAnalyses > 1L)
                sprintf("list(%s)",paste0(paste0('A', 1L:nAnalyses, sep='='),
                                          paste0('Analyse.A', 1L:nAnalyses), collapse=', '))
            else "Analyse"
            Generate_string <- if(nGenerate > 1L)
                sprintf("list(%s)",paste0(paste0('G', 1L:nGenerate, sep='='),
                                          paste0('Generate.G', 1L:nGenerate), collapse=', '))
            else "Generate"
            genspace <- if(nGenerate > 1L) '\n                     ' else ""
            if(SimSolve) cat('solved <- SimSolve(design=Design, b=VALUE, interval=RANGE,')
            else cat('res <- runSimulation(design=Design, replications=2,')
            if(generate)
                cat(sprintf('%sgenerate=%s, ', genspace, Generate_string))
            cat(sprintf('\n                     analyse=%s%s', Analyse_string,
                        if(summarise) ', \n                     summarise=Summarise)' else ')'))

        }
        if(SimSolve) cat('\nsolved\n\n')
        else cat('\nres\n\n')
    }

    #main
    if(!is.null(filename)){
        if(file.exists(paste0(filename, '.R')))
            stop('File already exists! Please rename input or rename/remove existing files',
                 call.=FALSE)
    }
    if(is.null(filename) || out.files == 1L){
        if(out.files == 1L){
            if(!is.null(filename)){
                if(!clip)
                    cat(sprintf('Writing simulation components to file \"%s\" in \n  directory \"%s\"',
                                paste0(filename, '.R'), dir))
                sink(paste0(filename, '.R'))
            }
        }
        if(spin_header) SPIN()
        HEAD()
        FUNCTIONS()
        TAIL()
        if(!is.null(filename)) sink()
    } else {
        if(out.files == 2L){
            cat(sprintf('Writing simulation components to files to \"%s\" and \"%s\" in \n  directory \"%s\"',
                        paste0(filename, '.R'), paste0(filename, '-functions.R'), dir))
            sink(paste0(filename, '.R'))
            if(spin_header) SPIN()
            HEAD()
            TAIL()
            sink()
            sink(paste0(filename, '-functions.R'))
            FUNCTIONS()
            sink()
            if(extra_file){
                sink(paste0(filename, '-extras.R'))
                cat('# File for extra user-defined function and object definitions\n')
                sink()
            }
        } else if(out.files == 4L){
            cat(sprintf('Writing simulation components to multiple files (main file is \"%s\") in \n  directory \"%s\"',
                        paste0(filename, '.R'), dir))
            sink(paste0(filename, '.R'))
            if(spin_header) SPIN()
            HEAD()
            TAIL()
            sink()
            if(generate){
                sink(paste0(filename, '-generate.R'))
                FUNCTIONS(add.analyse = FALSE, add.summarise = FALSE)
                sink()
            }
            sink(paste0(filename, '-analyse.R'))
            FUNCTIONS(add.gen = FALSE, add.summarise = FALSE)
            sink()
            if(summarise){
                sink(paste0(filename, '-summarise.R'))
                FUNCTIONS(add.gen = FALSE, add.analyse = FALSE)
                sink()
            }
            if(extra_file){
                sink(paste0(filename, '-extras.R'))
                cat('# File for extra user-defined function and object definitions\n')
                sink()
            }
        }
    }
    if(!clip && !is.null(filename) && openFiles){
        message('\n\nOpening file(s) in your current text editor...')
        if(out.files > 1L){
            if(out.files == 2L){
                file.show(paste0(filename, '-functions.R'))
            } else {
                if(file.exists(paste0(filename, '-summarise.R')))
                    file.show(paste0(filename, '-summarise.R'))
                if(file.exists(paste0(filename, '-analyse.R')))
                    file.show(paste0(filename, '-analyse.R'))
                if(file.exists(paste0(filename, '-generate.R')))
                    file.show(paste0(filename, '-generate.R'))
            }
        }
        if(file.exists(paste0(filename, '-extras.R')))
            file.show(paste0(filename, '-extras.R'))
        file.show(paste0(filename, '.R'))
    }
    if(clip)
        clipr::write_clip(readLines(paste0(filename, '.R')))
    invisible(NULL)
}

# Template definitions of the individual functions
template_generate <- function(name, comments = FALSE, GenerateIf = FALSE)
    paste0(sprintf('\n%s <- function(condition, fixed_objects) {', name),
           if(GenerateIf) '\n    GenerateIf(TRUE)',
           if(comments) '\n    # Define data generation code ...\n',
           if(comments) '\n    # Return a vector, matrix, data.frame, or list',
           '\n    dat <- data.frame()\n    dat\n}\n')

template_analyse <- function(name, comments = FALSE)
    paste0(sprintf('\n%s <- function(condition, dat, fixed_objects) {', name),
           if(comments) '\n    # Run statistical analyses of interest ... \n',
           if(comments) '\n    # Return a named vector or list',
           '\n    ret <- nc(stat1 = NaN, stat2 = NaN)\n    ret\n}\n')

template_summarise <- function(name = 'Summarise', comments = FALSE, SimSolve = FALSE)
    paste0(sprintf('%s <- function(condition, results, fixed_objects) {', name),
           if(comments) '\n    # Summarise the simulation results ...\n',
           if(comments) '\n    # Return a named vector of results',
           if(SimSolve) '\n    ret <- EDR(results)' else '\n    ret <- c(bias = NaN, RMSE = NaN)',
           '\n    ret\n}\n')
