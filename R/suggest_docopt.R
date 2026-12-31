#' Suggest a first version of a docopt string
#'
#' `suggest_docopt` writes a docopt string for a script that calls a function, or for a list of options.
#' The result is a starting point: replace each `TODO` with a description, and paste it into your script.
#'
#' The arguments of a function are translated as follows:
#'
#' | Function argument | Docopt |
#' |---|---|
#' | without default | `<arg>` |
#' | `...` | `[<args>...]` |
#' | `FALSE` | flag `--arg` |
#' | `TRUE` | flag `--no-arg` |
#' | `NULL` or `NA` | `--arg=<arg>`, without default |
#' | one number or string | `--arg=<arg>`, with its default |
#' | `c("a", "b")` | `--arg=<arg>`, with the choices in the description and the first one as default |
#' | other expressions | `--arg=<arg>`, with the expression in the description |
#'
#' An option of one letter is written as `-n <n>`.
#'
#' Some things to know when using the result of [docopt()] for calling the function:
#'
#' - The values are text, so a number needs `as.numeric()`.
#' - An argument that is `TRUE` by default has to be reversed: `arg = !opt$no_arg`.
#' - `.` and `_` in the name of an option become `-`, and [docopt()] returns these as `_`: `na.rm` becomes `--na-rm` and
#' is found in `opt$na_rm`.
#' - An option without default is `NULL` if it is not used.
#'
#' @example example/suggest_docopt.R
#' @param x `function`, or a named `list` with options and their default values.
#' @param name `character` name of the script. Default is the name of the function.
#' @param arguments `character` names of the positional arguments, which come after the options.
#' @param file `character` optional name of a file to which the docopt string is written.
#' @param ... Currently not used
#' @return `character` with the docopt string, which is shown as text when printed.
#' @family functions for writing a docopt string
#' @export
suggest_docopt <- function(x, ...){
  UseMethod("suggest_docopt")
}

#' @rdname suggest_docopt
#' @export
suggest_docopt.function <- function(x, name = NULL, file = NULL, ...){
  if (is.null(name)){
    name <- script_name(substitute(x))
  }
  # formals does not work for primitive functions
  pars <- as.list(formals(args(x)))
  has_default <- !vapply(pars, identical, NA, quote(expr = ))
  is_dots <- names(pars) == "..."

  arguments <- names(pars)[!has_default & !is_dots]
  dots <- if (any(is_dots)) setdiff(c("args", "dots", "others"), names(pars))[1]
  options <- lapply(pars[has_default], constant_value)
  write_suggestion(name, options, arguments, dots, file)
}

#' @rdname suggest_docopt
#' @export
suggest_docopt.list <- function(x, arguments = character(), name = "script.R", file = NULL, ...){
  if (length(x) && (is.null(names(x)) || !all(nzchar(names(x))))){
    stop("All options in `x` must have a name", call. = FALSE)
  }
  write_suggestion(name, x, arguments, dots = NULL, file)
}

#' @export
suggest_docopt.default <- function(x, name = NULL, ...){
  # functions with a class, for example selfStart
  if (is.function(x)){
    if (is.null(name)){
      name <- script_name(substitute(x))
    }
    return(suggest_docopt.function(x, name = name, ...))
  }
  stop("`x` must be a function or a named list with options", call. = FALSE)
}

#' @export
print.docopt_suggestion <- function(x, ...){
  cat(x, "\n", sep = "")
  invisible(x)
}

# convert or pkg::convert is convert.R
script_name <- function(fun){
  if (is.call(fun) && as.character(fun[[1]])[1] %in% c("::", ":::")){
    fun <- fun[[3]]
  }
  if (is.symbol(fun)) paste0(as.character(fun), ".R") else "script.R"
}

# the value of a constant such as -1 or c("a", "b"); other expressions are not evaluated
constant_value <- function(expr){
  is_constant <- function(e){
    if (is.call(e)){
      f <- e[[1]]
      return(is.symbol(f) && as.character(f) %in% c("c", "-", "+", "(") &&
        all(vapply(as.list(e)[-1], is_constant, NA)))
    }
    !is.symbol(e) || as.character(e) %in% c("T", "F")
  }
  if (!is_constant(expr)){
    return(expr)
  }
  tryCatch(eval(expr, baseenv()), error = function(e) expr)
}

write_suggestion <- function(name, options, arguments, dots, file){
  if (length(name) != 1 || !grepl("^[^][()<>|[:space:]]+$", name)){
    stop("`name` must be the name of a script, without spaces and brackets", call. = FALSE)
  }
  if ("help" %in% names(options)){
    warning("Option 'help' is left out, because `--help` shows the help text", call. = FALSE)
    options <- options[names(options) != "help"]
  }

  flags <- vapply(seq_along(options), function(i) option_flag(names(options)[i], options[[i]]), "")
  text <- vapply(seq_along(options), function(i) option_text(names(options)[i], options[[i]]), "")
  # docopt also handles --help if it is not described
  if (!("help" %in% arguments)){
    flags <- c("-h --help", flags)
    text <- c("Show this screen.", text)
  }
  check_unique(c(names(options), arguments, dots), c(option_name(names(options), options), arguments, dots))

  usage <- c(
    name,
    if (length(flags)) "[options]",
    sprintf("<%s>", arguments),
    if (!is.null(dots)) sprintf("[<%s>...]", dots)
  )
  doc <- c("Usage:", paste0("  ", paste(usage, collapse = " ")))
  if (length(flags)){
    doc <- c(doc, "", "Options:", paste0("  ", formatC(flags, width = -max(nchar(flags))), "  ", text))
  }
  doc <- structure(paste(doc, collapse = "\n"), class = c("docopt_suggestion", "character"))
  if (is.null(file)){
    return(doc)
  }
  writeLines(doc, file)
  invisible(doc)
}

# name of the option, with dashes: n_max is --n-max
option_name <- function(names, values){
  names <- gsub("[^[:alnum:]]+", "-", names)
  names <- gsub("^-|-$", "", names)
  reversed <- vapply(values, isTRUE, NA)
  # -h is used for help
  short <- nchar(names) == 1 & names != "h" & !reversed
  paste0(ifelse(short, "-", "--"), ifelse(reversed, "no-", ""), names)
}

option_flag <- function(name, value){
  flag <- option_name(name, list(value))
  if (isTRUE(value) || isFALSE(value)){
    return(flag)
  }
  paste0(flag, if (startsWith(flag, "--")) "=" else " ", "<", strip_name(flag), ">")
}

option_text <- function(name, value){
  text <- paste("TODO describe", name)
  if (isTRUE(value)){
    return(paste0(text, ", which this option switches off."))
  }
  if (is.null(value) || isFALSE(value)){
    return(paste0(text, "."))
  }
  if (is.atomic(value) && is_default(value)){
    choices <- if (length(value) > 1) paste0(": ", choice_text(value)) else ""
    return(sprintf("%s%s [default: %s].", text, choices, as.character(value[1])))
  }
  # docopt can not have this default
  expr <- paste(str_trim(deparse(unname_value(value), width.cutoff = 500)), collapse = " ")
  if (nchar(expr) > 60){
    expr <- paste0(substr(expr, 1, 57), "...")
  }
  if (is_plain(expr)) sprintf("%s, in R the default is %s.", text, expr) else paste0(text, ".")
}

# can the value be written as [default: value]? A vector must be a character with choices.
is_default <- function(value){
  if (anyNA(value) || !(is.character(value) || (is.numeric(value) && length(value) == 1 && !is.object(value)))){
    return(FALSE)
  }
  value <- as.character(value)
  length(value) > 0 && all(nzchar(value)) && all(value == str_trim(value)) && is_plain(value)
}

# text that has no special meaning in a docopt string
is_plain <- function(text){
  !any(grepl("[[:cntrl:]]|usage:|options:|\\[default:", text, ignore.case = TRUE))
}

unname_value <- function(value){
  if (is.atomic(value)) unname(value) else value
}

# a, b or c
choice_text <- function(x){
  paste(paste(x[-length(x)], collapse = ", "), "or", x[length(x)])
}

check_unique <- function(original, names){
  stripped <- strip_name(names)
  double <- which(duplicated(stripped))
  if (length(double)){
    first <- match(stripped[double[1]], stripped)
    stop(
      sprintf("'%s' and '%s' have the same name in docopt: '%s'", original[first], original[double[1]],
        stripped[first]),
      call. = FALSE
    )
  }
}
