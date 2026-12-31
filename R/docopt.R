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
#' @param doc `character` vector with command line specification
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

  usage <- printable_usage(doc, name)
  pot_options <- parse_doc_options(doc)
  pattern <- parse_pattern(formal_usage(usage), pot_options)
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
      nms <- gsub("(^<)|(^\\-\\-?)|(>$)", "", names(dict))
      # kebab case to snake case
      nms <- gsub("-", "_", nms)
      dict[nms] <- dict
    }
    return(dict)
  }
  help(doc)
  stop(unmatched_message(m, args, pot_options$options), call. = FALSE)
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

# the usage lines, each starting with "usage: "
printable_usage <- function(doc, name){
  usage_split <- str_split(doc, "(?i)usage:\\s*")[[1]]
  if (length(usage_split) < 2){
    stop("'usage:' (case-insensitive) not found", call. = FALSE)
  } else if (length(usage_split) > 2){
    stop("More than one \"usage:\" (case-insensitive).", call. = FALSE)
  }
  usage <- str_split(usage_split[2], "\n\\s*")[[1]]
  firstword <- str_extract(usage, "^\\S+")
  progs <- which(firstword == firstword[1])
  usage <- str_c("usage: ", usage[progs])
  str_trim(usage)
}

# one pattern for all usage lines: the program name is replaced with "|"
formal_usage <- function(printable_usage){
  formal <- str_replace(printable_usage, "^usage:\\s*", "")
  pu <- unlist(str_split(formal, "\\s+"))
  prog <- pu[1]
  pu[pu == prog] <- "|"
  formal <- str_c(tail(pu, -1), collapse = " ")
  formal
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
