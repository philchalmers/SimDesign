# Internals for SimFunctions(from = ...)
#
# The file is never rewritten from the parsed code, as this would lose the comments and
# formatting. Instead R's parser is only used to find where things are, and all changes are
# insertions into the original text. Hence, everything in the original file is kept.

modify_simulation_file <- function(from, filename, dir, nAnalyses, nGenerate, summarise,
                                   comments, openFiles, clip){
    if(clip) check_suggested('clipr', 'clip = TRUE')
    if(!is.character(from) || length(from) != 1L)
        stop('from must be the name of a single file', call.=FALSE)
    if(!file.exists(from) && file.exists(paste0(from, '.R')))
        from <- paste0(from, '.R')
    if(!file.exists(from))
        stop(sprintf('File \"%s\" does not exist', from), call.=FALSE)
    whole <- function(x) is.numeric(x) && length(x) == 1L && isTRUE(x == round(x))
    if(!is.null(nAnalyses)) stopifnot(whole(nAnalyses), nAnalyses >= 1)
    if(!is.null(nGenerate)) stopifnot(whole(nGenerate), nGenerate >= 0)
    if(!is.null(filename)){
        outfile <- paste0(filename, '.R')
        if(!grepl('^(/|~|\\\\|[A-Za-z]:)', outfile)) outfile <- file.path(dir, outfile)
        if(file.exists(outfile))
            stop('File already exists! Please rename input or rename/remove existing files',
                 call.=FALSE)
    }

    src <- read_simulation_file(from)
    src$sourced <- sourced_definitions(src, from)
    calls <- find_simulation_calls(src)
    if(!length(calls))
        stop(sprintf(paste0('No runSimulation(), runArraySimulation(), or SimSolve() call found in \"%s\". ',
                            'If the simulation is split over several files please supply the one ',
                            'that runs the simulation'), from), call.=FALSE)
    if(any(vapply(calls, function(x) is.null(x$args$analyse), logical(1L))))
        stop('Could not find the analyse input in the call that runs the simulation', call.=FALSE)
    SimSolve <- calls[[1L]]$fun == 'SimSolve'
    current <- list(generate = current_functions(src, calls, 'generate'),
                    analyse = current_functions(src, calls, 'analyse'),
                    summarise = current_functions(src, calls, 'summarise'))

    # what to add
    nadd <- function(want, type, input){
        if(is.null(want)) return(0L)
        if(!is.null(current[[type]]$problem)) stop(current[[type]]$problem, call.=FALSE)
        have <- current[[type]]$n
        if(want < have)
            stop(sprintf(paste0('%s = %i is less than the %i %s function(s) in the file. ',
                                'Existing functions are not removed'),
                         input, as.integer(want), have, type), call.=FALSE)
        as.integer(want - have)
    }
    add <- c(generate = nadd(nGenerate, 'generate', 'nGenerate'),
             analyse = nadd(nAnalyses, 'analyse', 'nAnalyses'),
             summarise = nadd(if(!is.null(summarise)) as.integer(summarise),
                              'summarise', 'summarise'))
    if(!any(add > 0L))
        stop('Nothing to add. The file already contains the requested number of functions',
             call.=FALSE)

    used <- c(src$symbols, vapply(src$sourced, `[[`, '', 'name'))
    edits <- list()
    insert <- function(line, col, text)
        edits[[length(edits) + 1L]] <<- list(line=line, col=col, text=text)
    for(type in names(add)[add > 0L]){
        new <- new_functions(type, add[[type]], current[[type]], used)
        used <- c(used, new$fun)
        # existing functions without a GenerateIf() remain the default
        guard <- current$generate$n > 0L | seq_along(new$fun) < length(new$fun)
        code <- switch(type,
                       generate = mapply(template_generate, new$fun, GenerateIf=guard,
                                         MoreArgs=list(comments=comments)),
                       analyse = vapply(new$fun, template_analyse, '', comments=comments),
                       summarise = paste0('\n', template_summarise(new$fun, comments=comments,
                                                                   SimSolve=SimSolve)))
        at <- definition_location(src, calls, current, type)
        insert(at$line, at$col, if(at$before) paste0(sub('^\n', '', paste0(code, collapse='')), '\n')
               else paste0('\n', sub('\n$', '', paste0(code, collapse=''))))
        for(edit in call_edits(src, calls, type, current[[type]], new))
            insert(edit$line, edit$col, edit$text)
    }
    out <- insert_text(src$lines, edits)
    if(inherits(try(parse(text=mask_text(out), keep.source=FALSE), silent=TRUE), 'try-error'))
        stop(sprintf('Could not add the functions to \"%s\" without breaking the code', from),
             call.=FALSE)

    renamed <- add[['analyse']] > 0L && !current$analyse$list
    if(renamed && current$summarise$n > 0L)
        message(paste0('Note: the names of the results from the existing analysis function now start ',
                       'with \"A1.\"\n  Please check whether the summarise function refers to ',
                       'them by name'))
    if(clip) clipr::write_clip(out)
    if(is.null(filename)){
        if(!clip) cat(out, sep='\n')
        return(invisible(NULL))
    }
    cat(sprintf('Writing modified version of \"%s\" to file \"%s\"\n', from, outfile))
    writeLines(iconv(out, 'UTF-8', src$encoding), outfile, useBytes=TRUE)
    if(!clip && openFiles){
        message('\n\nOpening file(s) in your current text editor...')
        file.show(outfile)
    }
    invisible(NULL)
}

# Copy of the text in which each character has a width of one, so that the locations
# reported by the parser are also those of the characters in the original text
mask_text <- function(lines){
    lines <- gsub('[\t\ufeff]', ' ', lines, perl=TRUE)
    gsub('[^\\x01-\\x7F]', 'X', lines, perl=TRUE)
}

read_simulation_file <- function(file){
    lines <- readLines(file, warn=FALSE)
    encoding <- if(all(validUTF8(lines))) 'UTF-8' else 'latin1'
    if(encoding == 'UTF-8') Encoding(lines) <- 'UTF-8'
    else lines <- iconv(lines, 'latin1', 'UTF-8')
    masked <- mask_text(lines)
    exprs <- try(parse(text=masked, keep.source=TRUE), silent=TRUE)
    if(inherits(exprs, 'try-error'))
        stop(sprintf('\"%s\" could not be read as R code:\n%s', file,
                     conditionMessage(attr(exprs, 'condition'))), call.=FALSE)
    pd <- utils::getParseData(exprs, includeText=TRUE)
    pd <- pd[order(pd$line1, pd$col1, -pd$line2, -pd$col2), ]
    refs <- attr(exprs, 'srcref')
    # objects defined in the script, in order
    defs <- lapply(seq_along(exprs), function(i){
        e <- exprs[[i]]
        if(!is.call(e) || !(as.character(e[[1L]])[1L] %in% c('<-', '=', '<<-')) || !is.name(e[[2L]]))
            return(NULL)
        ref <- as.integer(refs[[i]])
        list(name=as.character(e[[2L]]), value=e[[3L]], line1=ref[7L], col1=ref[5L],
             line2=ref[8L], col2=ref[6L])
    })
    symbols <- pd$text[pd$token %in% c('SYMBOL', 'SYMBOL_FUNCTION_CALL')]
    list(lines=lines, encoding=encoding, masked=masked, exprs=exprs, refs=refs, pd=pd,
         defs=Filter(Negate(is.null), defs), symbols=unique(symbols))
}


# Objects defined in files that are loaded via source("file.R"). Only used to look things up
sourced_definitions <- function(src, from){
    ret <- list()
    for(e in as.list(src$exprs)){
        if(!is.call(e) || !identical(e[[1L]], quote(source)) || length(e) < 2L ||
           !is.character(e[[2L]])) next
        file <- c(file.path(dirname(from), e[[2L]]), e[[2L]])
        file <- file[file.exists(file)]
        if(!length(file)) next
        other <- try(read_simulation_file(file[1L]), silent=TRUE)
        if(!inherits(other, 'try-error'))
            ret <- c(ret, lapply(other$defs, function(x) c(x, list(file=e[[2L]]))))
    }
    ret
}

# Parse data children of an element, without the comments
pd_children <- function(pd, id) pd[pd$parent == id & pd$token != 'COMMENT', ]

# Arguments in a function call, with the location of the complete argument (e.g., x=1),
# and of its value (1)
call_arguments <- function(pd, id){
    child <- pd_children(pd, id)
    child <- child[-c(1L, 2L, nrow(child)), ]  # function name and parentheses
    ret <- lapply(split(child, cumsum(child$token == "','")), function(x){
        x <- x[x$token != "','", ]
        if(!nrow(x) || x$token[nrow(x)] == 'EQ_SUB') return(NULL)
        value <- x[nrow(x), ]
        list(name = if(nrow(x) > 1L) gsub('^[`"\']|[`"\']$', '', x$text[1L]) else '',
             id=value$id, line1=x$line1[1L], col1=x$col1[1L],
             vline1=value$line1, vcol1=value$col1, line2=value$line2, col2=value$col2)
    })
    unname(Filter(Negate(is.null), ret))
}

# Calls that run the simulation, and where their generate/analyse/summarise inputs are
find_simulation_calls <- function(src){
    pd <- src$pd
    funs <- c('runSimulation', 'runArraySimulation', 'SimSolve')
    picks <- pd[pd$token == 'SYMBOL_FUNCTION_CALL' & pd$text %in% funs, ]
    lapply(seq_len(nrow(picks)), function(i){
        id <- pd$parent[pd$id == picks$parent[i]]
        args <- call_arguments(pd, id)
        # use R's own argument matching, where the inputs are replaced by their position
        cl <- as.list(seq_along(args))
        names(cl) <- vapply(args, `[[`, '', 'name')
        around <- pd_children(pd, pd$parent[pd$id == id])
        piped <- nrow(around) == 3L && around$id[3L] == id &&
            (around$token[2L] == 'PIPE' || around$text[2L] == '%>%')
        dots <- vapply(args, function(x) src$pd$text[src$pd$id == x$id] %in% c('_', '.'), logical(1L))
        if(piped && !any(dots)) cl <- c(list(0L), cl)
        fun <- picks$text[i]
        matched <- as.list(match.call(get(fun, envir=asNamespace('SimDesign')),
                                      as.call(c(as.name(fun), cl))))
        pos <- matched[intersect(c('generate', 'analyse', 'summarise'), names(matched))]
        call <- pd[pd$id == id, ]
        list(fun=fun, line=call$line1, col=call$col1,
             args=lapply(pos, function(x) args[[x]]))
    })
}

# The function(s) currently used for the generate, analyse, or summarise input.
# These are either a single function, or a list written in the call or defined earlier
current_functions <- function(src, calls, type){
    found <- lapply(calls, function(x) resolve_input(src, x, type))
    problem <- unlist(lapply(found, `[[`, 'problem'))
    if(length(problem)) return(list(problem=problem[1L]))
    same <- unique(lapply(found, function(x) x[c('n', 'list', 'names', 'code')]))
    if(length(same) > 1L)
        return(list(problem=sprintf(paste0('The calls that run the simulation (lines %s) use different ',
                                           '%s functions, and therefore cannot be modified'),
                                    paste0(vapply(calls, `[[`, 1L, 'line'), collapse=', '), type)))
    ret <- found[[1L]]
    # the locations to modify differ over the calls
    ret$targets <- unique(lapply(found, `[[`, 'target'))
    ret
}

resolve_input <- function(src, call, type){
    pd <- src$pd
    arg <- call$args[[type]]
    if(is.null(arg)) return(list(n=0L, list=FALSE, target=NULL))
    unclear <- function(x)
        list(problem=sprintf(paste0('The %s input on line %i is \"%s\", while only functions and ',
                                    'list(...) definitions can be modified'), type, call$line, x))
    id <- arg$id
    listname <- NULL
    code <- pd$text[pd$id == id]
    value <- str2lang(code)
    if(is.name(value)){
        def <- find_definition(src$defs, code, call$line)
        if(is.null(def)){
            def <- find_definition(src$sourced, code)
            if(!is.null(def) && !is_function_code(def$value))
                return(list(problem=sprintf(paste0('The %s input \"%s\" is defined in \"%s\". Please define ',
                                                   'this list in the main file'), type, code, def$file)))
        } else if(is_list_code(def$value)){
            # right-hand side of the top-level assignment
            listname <- code
            value <- def$value
            inside <- pd[pd$token == 'expr' & pd$line1 >= def$line1 & pd$line2 <= def$line2, ]
            ids <- inside$id[vapply(inside$text, function(x)
                identical(try(str2lang(x), silent=TRUE), value), logical(1L))]
            if(!length(ids)) return(unclear(code))
            id <- ids[1L]
        } else if(!is_function_code(def$value)) return(unclear(code))
    }
    if(is_list_code(value)){
        items <- call_arguments(pd, id)
        if(!length(items)) return(unclear(code))
        codes <- vapply(items, function(x) pd$text[pd$id == x$id], '')
        return(list(n=length(items), list=TRUE, names=vapply(items, `[[`, '', 'name'),
                    code=codes, listname=listname, target=list(items=items)))
    }
    if(!is_function_code(value)) return(unclear(code))
    list(n=1L, list=FALSE, names='', code=code, target=list(items=list(arg)))
}

find_definition <- function(defs, name, before = Inf){
    picks <- Filter(function(x) x$name == name && x$line1 <= before, defs)
    if(length(picks)) picks[[length(picks)]]
}

is_list_code <- function(x) is.call(x) && as.character(x[[1L]])[1L] %in% c('list', 'c')

is_function_code <- function(x)
    is.name(x) || (is.call(x) && any(as.character(x[[1L]]) %in%
                                     c('function', 'cmpfun', '::', ':::')))

# Names of the functions to add
new_functions <- function(type, n, current, used){
    if(type == 'summarise')
        return(list(fun=rev(make.unique(c(used[used == 'Summarise'][0:1], 'Summarise'), sep=''))[1L],
                    names=''))
    base <- c(generate='Generate', analyse='Analyse')[[type]]
    letter <- c(generate='G', analyse='A')[[type]]
    if(current$n == 0L && n == 1L && !(base %in% used))
        return(list(fun=base, names=''))
    i <- current$n
    names <- fun <- character(0)
    while(length(fun) < n){
        i <- i + 1L
        nm <- paste0(letter, i)
        if(paste0(base, '.', nm) %in% used || nm %in% current$names) next
        fun <- c(fun, paste0(base, '.', nm))
        names <- c(names, nm)
    }
    # lists without names should remain so
    if(current$n > 0L && current$list && all(current$names == '')) names[] <- ''
    list(fun=fun, names=names)
}

# Where to define the new functions: after the last function of this type, and otherwise
# before the simulation is run
definition_location <- function(src, calls, current, type){
    top <- do.call(rbind, lapply(src$refs, function(x) as.integer(x)[c(7L, 8L)]))
    firstcall <- calls[[1L]]$line
    limit <- min(top[top[ , 1L] <= firstcall & top[ , 2L] >= firstcall, 1L])
    for(x in current)
        if(!is.null(x$listname))
            limit <- min(limit, find_definition(src$defs, x$listname, firstcall)$line1)
    defined <- function(type)
        Filter(Negate(is.null), lapply(current[[type]]$code, function(x)
            find_definition(src$defs, x, limit - 1L)))
    after <- defined(type)
    if(type == 'summarise') after <- c(defined('generate'), defined('analyse'))
    if(length(after)){
        line <- max(vapply(after, `[[`, 1L, 'line2'))
        return(list(line=line, col=nchar(src$lines[line]) + 1L, before=FALSE))
    }
    if(type == 'generate' && length(before <- defined('analyse')))
        limit <- min(vapply(before, `[[`, 1L, 'line1'))
    # keep comments together with the code they describe
    while(limit > 1L && grepl('^\\s*#', src$masked[limit - 1L])) limit <- limit - 1L
    list(line=limit, col=1L, before=TRUE)
}

# Insertions that include the new functions in the call(s)
call_edits <- function(src, calls, type, current, new){
    edit <- function(line, col, text) list(line=line, col=col, text=text)
    funs <- paste0(ifelse(new$names == '', '', paste0(new$names, '=')), new$fun, collapse=', ')
    if(current$n == 0L){
        if(any(new$names != '')) funs <- sprintf('list(%s)', funs)
        return(lapply(calls, function(x){
            analyse <- x$args$analyse
            if(type == 'generate') edit(analyse$line1, analyse$col1, sprintf('generate=%s, ', funs))
            else edit(analyse$line2, analyse$col2 + 1L, sprintf(', summarise=%s', funs))
        }))
    }
    # The first valid generate function is used. Hence, add these before any function that
    # is always valid
    first <- NA
    if(type == 'generate')
        first <- which(!vapply(current$code, function(x){
            def <- find_definition(c(src$sourced, src$defs), x)
            'GenerateIf' %in% all.names(if(is.null(def)) str2lang(x) else def$value)
        }, logical(1L)))[1L]
    ret <- list()
    for(target in current$targets){
        items <- target$items
        last <- items[[length(items)]]
        if(!current$list)
            ret <- c(ret, list(edit(last$vline1, last$vcol1,
                                    paste0('list(', if(!is.na(first)) paste0(funs, ', '),
                                           if(type == 'generate') 'G1=' else 'A1=')),
                               edit(last$line2, last$col2 + 1L,
                                    paste0(if(is.na(first)) paste0(', ', funs), ')'))))
        else if(!is.na(first))
            ret <- c(ret, list(edit(items[[first]]$line1, items[[first]]$col1, paste0(funs, ', '))))
        else ret <- c(ret, list(edit(last$line2, last$col2 + 1L, paste0(', ', funs))))
    }
    ret
}

# Insert text before the given characters
insert_text <- function(lines, edits){
    line <- vapply(edits, function(x) as.integer(x$line), 1L)
    col <- vapply(edits, function(x) as.integer(x$col), 1L)
    # from last to first so that the locations remain valid
    for(i in rev(order(line, col, seq_along(edits)))){
        old <- lines[line[i]]
        lines[line[i]] <- paste0(substr(old, 1L, col[i] - 1L), edits[[i]]$text,
                                 substr(old, col[i], nchar(old)))
    }
    unlist(strsplit(paste0(lines, '\n'), '\n', fixed=TRUE))
}
