# Errors for the user of a script: the arguments do not match the usage.

# Shows the usage and stops. The usage is not part of the error, because R shortens long error messages.
usage_error <- function(text, doc, help = TRUE){
  usage <- usage_text(doc)
  # docopt always handles --help, also if it is not in the docopt string
  message(usage, "\n", if (isTRUE(help)) "\nUse --help for more information.\n")
  stop(structure(
    class = c("docopt_usage_error", "error", "condition"),
    list(
      message = text,
      call = NULL,
      usage = usage
    )
  ))
}

# the usage as it is written in the docopt string
usage_text <- function(doc){
  doc <- clean_doc(doc)
  start <- find_usage(doc)
  lines <- doc_lines(doc)
  lines[start$line] <- substring(lines[start$line], start$column)
  paste(lines[union(start$line, usage_lines(doc)$line)], collapse = "\n")
}

# describes why the arguments do not match the usage
unmatched_message <- function(pattern, args, options, help = TRUE){
  known <- vapply(options, function(o) o$name(), "")
  given <- vapply(Filter(is_option, args), function(a) a$name(), "")
  unknown <- unique(setdiff(given, known))
  if (length(unknown)){
    long <- unlist(lapply(options, function(o) o$long))
    return(unknown_options(unknown, c(long, if (isTRUE(help)) "--help")))
  }

  tried <- attempts(pattern, args)
  typo <- mistyped_command(tried, pattern)
  if (!is.null(typo)){
    return(typo)
  }

  # the usage line that uses most of the arguments
  n_left <- vapply(tried, function(a) length(a$left), 0L)
  best <- tried[n_left == min(n_left)]
  complete <- Filter(function(a) is.null(a$missing), best)
  if (length(complete)){
    return(surplus_message(complete[[1]]$left, given))
  }
  missing_message(lapply(best, function(a) a$missing), positional(best[[1]]$left))
}

is_option <- function(x){
  inherits(x, "Option")
}

# values of the arguments that are not an option
positional <- function(args){
  vapply(Filter(function(a) !is_option(a), args), function(a) as.character(a$value), "")
}

# The ways in which the arguments can be matched with a pattern: the arguments that are left, and
# the element of the pattern that is missing (`NULL` if the pattern is complete).
attempts <- function(pattern, args){
  if (inherits(pattern, "Either")){
    tried <- lapply(pattern$children, attempts, args = args)
    return(unlist(tried, recursive = FALSE))
  }
  if (inherits(pattern, "Required") && length(pattern$children) == 1){
    return(attempts(pattern$children[[1]], args))
  }

  m <- pattern$match(args)
  if (m$matched){
    complete <- list(list(left = m$left, missing = NULL))
    return(c(complete, incomplete_optionals(pattern, m$left)))
  }
  if (length(pattern$children) == 0){
    return(list(list(left = args, missing = pattern)))
  }
  # the first child that does not match
  for (child in pattern$children){
    m <- child$match(args)
    if (!m$matched){
      break
    }
    args <- m$left
  }
  attempts(child, args)
}

# [(--foo=<x> --bar=<y>)] with only --foo: --bar is missing
incomplete_optionals <- function(pattern, left){
  if (length(left) == 0){
    return(list())
  }
  optionals <- Filter(function(p) inherits(p, "Optional"), pattern$flat("Optional"))
  children <- unlist(lapply(optionals, function(o) o$children))
  tried <- unlist(lapply(children, attempts, args = left), recursive = FALSE)
  Filter(function(a) !is.null(a$missing) && length(a$left) < length(left), tried)
}

mistyped_command <- function(tried, pattern){
  commands <- Filter(function(p) inherits(p, "Command"), pattern$flat())
  commands <- vapply(commands, function(p) p$name(), "")
  # start with the one that uses most of the arguments
  for (a in tried[order(vapply(tried, function(a) length(a$left), 0L))]){
    value <- positional(a$left)[1]
    if (inherits(a$missing, "Command") && !is.na(value) && !(value %in% commands)){
      if (is_similar(value, a$missing$name())){
        return(sprintf("Unknown command '%s'. Did you mean '%s'?", value, a$missing$name()))
      }
    }
  }
  NULL
}

unknown_options <- function(unknown, candidates){
  text <- sprintf("Unknown option%s %s.", if (length(unknown) > 1) "s" else "", quote_names(unknown))
  if (length(unknown) == 1){
    similar <- similar_option(unknown, candidates)
    if (!is.na(similar)){
      text <- sprintf("%s Did you mean '%s'?", text, similar)
    }
  }
  text
}

surplus_message <- function(left, given){
  values <- positional(left)
  if (length(values)){
    return(sprintf("Unexpected argument%s %s.", if (length(values) > 1) "s" else "", quote_names(values)))
  }
  name <- left[[1]]$name()
  if (sum(given == name) > 1){
    sprintf("Option '%s' can not be repeated that many times.", name)
  } else {
    sprintf("Option '%s' can not be used here.", name)
  }
}

# `missing` are the elements that could come next, `values` the arguments that do not match these
missing_message <- function(missing, values){
  names <- vapply(missing, function(p) p$name(), "")
  # these are always possible, but not what is missing
  is_help <- names %in% c("-h", "--help", "--version")
  if (!all(is_help)){
    missing <- missing[!is_help]
    names <- names[!is_help]
  }
  names <- unique(names)
  is_command <- all(vapply(missing, inherits, NA, "Command"))
  few <- length(names) <= 4

  if (length(values) && is_command){
    text <- sprintf("Unknown command '%s'.", values[1])
    return(if (few) sprintf("%s Expected %s.", text, quote_names(names, "or")) else text)
  }
  is_options <- all(vapply(missing, is_option, NA))
  if (length(values) && !is_options){
    # it is not clear what is meant
    return("The arguments do not match the usage.")
  }
  type <- if (is_options) "option" else if (is_command) "command" else "argument"
  if (few){
    sprintf("Missing %s: %s.", type, quote_names(names, "or"))
  } else {
    sprintf("Missing %s.", type)
  }
}

# 'a', 'b' or 'c'
quote_names <- function(names, last = "and"){
  names <- paste0("'", names, "'")
  n <- length(names)
  if (n == 1){
    return(names)
  }
  paste(paste(names[-n], collapse = ", "), last, names[n])
}

# one typing error, or two in a long word or if letters are swapped
is_similar <- function(x, y){
  distance <- vapply(seq_along(x), function(i) as.numeric(adist(x[i], y[i])), 0)
  letters <- function(words) lapply(strsplit(words, ""), sort)
  swapped <- mapply(identical, letters(x), letters(y))
  allowed <- ifelse(nchar(x) > 5 | swapped, 2, 1)
  distance > 0 & distance <= allowed & nchar(x) > 1
}

# the long option that is most similar, or NA
similar_option <- function(name, candidates){
  candidates <- unique(candidates[!is.na(candidates)])
  if (!startsWith(name, "--") || length(candidates) == 0){
    return(NA_character_)
  }
  # without dashes, because these are always the same
  x <- rep_len(substring(name, 3), length(candidates))
  y <- substring(candidates, 3)
  similar <- candidates[is_similar(x, y)]
  if (length(similar) == 0){
    return(NA_character_)
  }
  similar[which.min(adist(name, similar))]
}
