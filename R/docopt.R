#' Parse `args` based on command-line interface described in `doc`.
#'
#' `docopt` creates your command-line interface based on its
#' description that you pass as `doc`.
#' Such description can contain
#' `--options`, `<positional-argument>`, commands, which could be
#' `[optional]`, `(required)`, `(mutually | exclusive)` or `repeated...`
#'
#' @examples
#' doc <- "Usage: my_program.R [-hso FILE] [--quiet | --verbose] [INPUT ...]
#'
#' -h --help    show this
#' -s --sorted  sorted output
#' -o FILE      specify output file [default: ./test.txt]
#' --quiet      print less text
#' --verbose    print more text"
#' docopt(doc, "-s --quiet")
#' @param doc `character` with command line specification. Multiple elements are the lines of the specification.
#' @param args `character` vector of commandline arguments.
#' If `args` is missing
#' `commandArgs(trailingOnly = TRUE)` will be used.
#' @param name Currently not used
#' @param help `logical` should "-h" or "--help" generate a usage string?
#' @param version `character`. If supplied the option "-v" generates
#' the given version number and stops.
#' @param strict `logical` if `TRUE` docopt will conform to docopt.py
#' in and output (`strip_names = FALSE` and `quoted_args = FALSE`)
#' @param strip_names `logical` if `TRUE` it will remove dashes and angles from the
#' resulting names and add these to the resulting list.
#' Note that this is different from docopt standard!
#' @param quoted_args `logical` if `TRUE` it will accept quoted arguments.
#' Note that this is different from docopt standard!
#' @details
#' `docopt` gives a warning if `doc` is not a valid docopt string. This will be an error in a future version.
#' Use [check_docopt()] to find problems in a docopt string.
#' A usage line can be continued on the next line, if that line starts with a bracket or `<`, if it is indented
#' deeper than the name of the program, or if the usage line ends with a backslash.
#' @return named list with all parsed options, arguments and commands.
#' @references <http://docopt.org>
#' @export
#' @import methods
docopt <- function(
    doc,
    args = commandArgs(TRUE),
    name = NULL,
    help = TRUE,
    version = NULL,
    strict = FALSE,
    strip_names = !strict,
    quoted_args = !strict
){
  if (missing(args)){
    # littler compatibility - map argv vector to args
    if (exists("argv", where = .GlobalEnv, inherits = FALSE)){
      args <- get("argv", envir = .GlobalEnv)
    } else {
      args <- quote_spaced(args)
    }
  }

  parsed <- parse_doc(doc)
  pot_options <- parsed$options
  pattern <- parsed$pattern
  fill_any_options(pattern, pot_options$options)

  args <- parse_args(args, pot_options)
  extras(help, version, args, doc)
  m <- pattern$fix()$match(args)
  if (m$matched && length(m$left) == 0){
    cl <- vapply(m$collected, class, "")
    options <- m$collected[cl == "Option"]

    pot_arguments <- pattern$flat()
    pot_arguments <- pot_arguments[
      vapply(pot_arguments, class, "") %in% c("Argument", "Command")
    ]

    arguments <- m$collected
    arguments <- arguments[
      vapply(arguments, class, "") %in% c("Argument", "Command")
    ]
    # a missing option that is counted is 0, also when its description says FALSE
    counted <- Filter(function(x){
      inherits(x, "Option") && is.integer(x$value)
    }, pattern$flat())

    dict <- list()
    class(dict) <- c("docopt", "list")

    for (kv in c(pot_options$options, counted, options, pot_arguments, arguments)){
      value <- kv$value
      dict[kv$name()] <- list(value)
    }
    if (isTRUE(strip_names)){
      dict[strip_name(names(dict))] <- dict
    }
    return(dict)
  }
  help(doc)
  stop(unmatched_message(m, args, pot_options$options), call. = FALSE)
}

# name without dashes and angles, in snake case
strip_name <- function(name){
  name <- gsub("(^<)|(^\\-\\-?)|(>$)", "", name)
  gsub("-", "_", name)
}

# [options] stands for the described options that are not mentioned in the usage
fill_any_options <- function(pattern, options){
  is_option <- function(x) inherits(x, "Option")
  used <- lapply(Filter(is_option, pattern$flat()), function(o) o$name())
  unused <- Filter(function(o) !(o$name() %in% used), options)
  # an option that is described twice is not a repeated option
  unused <- unused[!duplicated(vapply(unused, as.character, ""))]

  # flat also returns the leaves that are not of the requested type
  for (p in pattern$flat("AnyOptions")){
    if (inherits(p, "AnyOptions")){
      p$children <- unused
    }
  }
}

# describes why the arguments do not match the usage
unmatched_message <- function(m, args, known_options){
  if (length(args) == 0){
    return("Missing argument(s)")
  }

  if (m$matched){
    # everything in the usage is found, so these are too many
    return(paste0("Unknown arguments: ", quote_args(m$left)))
  }

  known <- lapply(known_options, function(o) o$name())
  unknown <- Filter(function(a){
    inherits(a, "Option") && !(a$name() %in% known)
  }, args)

  if (length(unknown)){
    return(paste0("Unknown arguments: ", quote_args(unknown)))
  }
  # one of the arguments is wrong or missing, but it is not known which one
  paste0("Arguments do not match the usage: ", quote_args(args))
}

# options have a name, positional arguments only have a value
quote_args <- function(args){
  labels <- vapply(args, function(a){
    as.character(if (inherits(a, "Option")) a$name() else a$value)
  }, "")
  paste(sQuote(labels), collapse = ", ")
}

# print help
help <- function(doc){
  cat(doc, "\n")
}

# print version
version <- function(version = NULL){
  if (!is.null(version)){
    cat("Version: ", version, "\n")
  }
}

# handles --help and --version
extras <- function(help, version = NULL, options, doc){
  opts <- list()
  for (opt in options){
    if (!is.null(opt$value)){
      opts[opt$name()] <- TRUE
    }
  }
  if (help && any(names(opts) %in% c("-h", "--help"))){
    help <- str_replace_all(doc, "^\\s*|\\s*$", "")
    cat(help, "\n")
    if (interactive()){
      stop(call. = FALSE)
    } else {
      quit(save = "no")
    }
  }
  if (!is.null(version) && any(names(opts) %in% "--version")){
    cat(version)
    if (interactive()){
      stop(call. = FALSE)
    } else {
      quit(save = "no")
    }
  }
}

# one pattern for all usage lines: the program name is replaced with "|"
formal_usage <- function(usage){
  pu <- unlist(str_split(usage, "\\s+"))
  prog <- pu[1]
  pu[pu == prog] <- "|"
  paste(tail(pu, -1), collapse = " ")
}

quote_spaced <- function(x){
  ifelse(
    str_detect(x, "\\s"),
    shQuote(x),
    x
  )
}

# fix wrong shell quoting
fix_quoted_options <- function(x){
  x <- gsub("'(--?[[:alpha:]]+=)", "\\1'", x)
}

#' @export
print.docopt <- function(x, ...){
  str(x, give.attr = FALSE)
  invisible(x)
}
