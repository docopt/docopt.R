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
#' @param args `character` vector of command line arguments, or one string with all arguments.
#' If `args` is missing `commandArgs(trailingOnly = TRUE)` will be used. In an interactive session there are no
#' command line arguments, so supply `args` to try a docopt string: `docopt(doc, "--speed=10 file.txt")`.
#' @param name Currently not used
#' @param help `logical` if `TRUE` the options `-h` and `--help` show the docopt string and stop the script.
#' @param version `character`. If supplied, the option `--version` shows this text and stops the script.
#' @param strict `logical` if `TRUE` docopt will conform to docopt.py
#' output (`strip_names = FALSE`)
#' @param strip_names `logical` if `TRUE` it will remove dashes and angles from the
#' resulting names and add these to the resulting list.
#' Note that this is different from docopt standard!
#' @param quoted_args Currently not used: quoted arguments are always accepted.
#' @details
#' `docopt` gives a warning if `doc` is not a valid docopt string. This will be an error in a future version.
#' Use [check_docopt()] to find problems in a docopt string.
#' A usage line can be continued on the next line, if that line starts with a bracket or `<`, if it is indented
#' deeper than the name of the program, or if the usage line ends with a backslash.
#'
#' An option takes a value if its description has one: `--speed=<kn>` or `-o FILE`. Two things often go wrong:
#'
#' - There must be **two spaces** between an option and its description. With one space the description is read as value.
#' - A default needs a space after the colon: `[default: 10]`.
#'
#' If the arguments do not match the usage, `docopt` shows the usage on stderr and stops with an error of class
#' `docopt_usage_error`.
#' @return named list with all parsed options, arguments and commands.
#' @family functions for writing a docopt string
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

  args <- parse_args(args, pot_options, error = function(...){
    usage_error(paste0(...), doc, help)
  })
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
  usage_error(unmatched_message(pattern, args, pot_options$options, help), doc, help)
}

# name without dashes and angles, in snake case
strip_name <- function(name){
  name <- gsub("(^<)|(^\\-\\-?)|(>$)", "", name)
  gsub("-", "_", name)
}

# [options] stands for the described options that are not mentioned in the usage
fill_any_options <- function(pattern, options){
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

# Prints the help text. Not used by docopt itself, but scripts use docopt:::help(doc), see issue #16.
help <- function(doc){
  cat(doc, "\n")
}

# handles --help and --version
extras <- function(help, version = NULL, options, doc){
  given <- lapply(options, function(o) if (!is.null(o$value)) o$name())
  if (help && any(c("-h", "--help") %in% given)){
    cat(str_replace_all(doc, "^\\s*|\\s*$", ""), "\n")
    exit_script("the help text")
  }
  if (!is.null(version) && "--version" %in% given){
    cat(version, "\n", sep = "")
    exit_script("the version")
  }
}

# ends the script without an error, but does not close an interactive session
exit_script <- function(shown){
  if (interactive()){
    stop("docopt stops here, because it has shown ", shown, call. = FALSE)
  }
  quit(save = "no")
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

#' @export
print.docopt <- function(x, ...){
  str(x, give.attr = FALSE)
  invisible(x)
}
