# parses a token with one or more short options: -a, -abc or -ovalue
parse_shorts <- function(tokens, optionlist){
  left <- substring(tokens$move(), 2)
  parsed <- list()
  while (nchar(left) > 0){
    r <- paste0("-", substr(left, 1, 1))
    left <- substring(left, 2)
    simular <- Filter(function(o){
      !is.null(o$short) && substring(o$short, 1, 3) == r
    }, optionlist$options)
    if (length(simular) > 1){
      tokens$error("Option '", r, "' is described ", length(simular), " times.")
    }

    if (length(simular) < 1){
      o <- Option(r, NULL)
      if (tokens$strict){
        o <- Option(r, value = TRUE) # needed for version and help
      } else {
        optionlist$push(o)
      }
    } else {
      simular <- tail(simular, 1)[[1]]
      o <- Option(simular$short, simular$long, simular$argcount, simular$value)
      value <- ""
      if (simular$argcount != 0){
        if (left == ""){
          if (tokens$current() %in% c("", "--")){
            tokens$error("Option '", o$short, "' needs a value.")
          }
          value <- tokens$move()
        } else {
          value <- left
        }
        left <- ""
      }
      if (tokens$strict){
        o$value <- if (value != "") value else TRUE
      }
    }
    parsed <- c(parsed, o)
  }
  parsed
}

starts_with <- function(x, start){
  identical(str_sub(x, 1, nchar(start)), start)
}

# parses a long option: --option or --option=value
parse_long <- function(tokens, optionlist){
  # using move, because it strips quotation (and current not)
  token <- tokens$move()
  m <- str_match(token, "(.*?)=(.*)")
  if (!any(is.na(m))){
    raw <- m[, 2]
    value <- m[, 3]
  } else {
    raw <- token
    value <- NULL
  }
  # on the command line an option may be abbreviated
  check <- if (tokens$strict) starts_with else identical
  simular <- Filter(function(o){
    (nchar(o$long) && check(o$long, raw))
  }, optionlist$options)
  if (length(simular) > 1){
    exact <- Filter(function(o){
      identical(o$long, raw)
    }, simular)
    if (length(exact) > 1){
      tokens$error("Option '", raw, "' is described ", length(exact), " times.")
    } else if (length(exact) == 0){
      names <- vapply(simular, function(o) o$long, "")
      tokens$error("Option '", raw, "' is not complete: it can be ", quote_names(names, "or"), ".")
    }
    simular <- exact
  }
  if (length(simular) < 1){
    argcount <- if (is.null(value)) 0 else 1
    o <- Option(NULL, raw, argcount)
    if (tokens$strict){
      o <- Option(NULL, raw, argcount, if (argcount > 0) value else TRUE)
    } else {
      optionlist$push(o)
    }
    return(list(o))
  }
  simular <- simular[[1]]
  o <- Option(simular$short, simular$long, simular$argcount, simular$value)
  if (o$argcount == 1){
    if (is.null(value)){
      if (tokens$current() == ""){
        tokens$error("Option '", o$name(), "' needs a value.")
      }
      value <- tokens$move()
    }
  } else if (!is.null(value)){
    tokens$error("Option '", o$name(), "' does not have a value.")
  }
  if (tokens$strict){
    o$value <- if (is.null(value) || identical(value, FALSE)) TRUE else value
  }
  list(o)
}

# parses the docopt string, and tells what is wrong with it
parse_doc <- function(doc){
  doc <- clean_doc(doc)
  errors <- syntax_errors(doc)
  if (nrow(find_usage(doc)) != 1){
    stop(syntax_condition(errors, doc, "error"))
  }

  usage <- usage_lines(doc)
  options <- parse_doc_options(doc, usage)
  # the parser does not know positions: only used for errors that are not found by the checks
  reported <- character()
  pattern <- tryCatch(
    parse_pattern(formal_usage(usage$text), options, error = function(...){
      reported <<- c(reported, paste0(...))
    }),
    error = function(e){
      if (nrow(errors) == 0){
        errors <- problem(message = conditionMessage(e), severity = "error")
      }
      stop(syntax_condition(errors, doc, "error"))
    }
  )

  if (nrow(errors) == 0 && length(reported)){
    errors <- problem(message = unique(reported), severity = "error")
  }
  if (nrow(errors)){
    warning(syntax_condition(errors, doc, "warning"))
  }
  list(pattern = pattern, options = options)
}

parse_pattern <- function(src, optionlist, error){
  src <- gsub("([\\(\\)\\|]|\\[|\\]|\\.\\.\\.)", " \\1 ", src)
  tokens <- Tokens(src, error)
  result <- parse_expr(tokens, optionlist)
  if (tokens$current() != ""){
    stop("unexpected ending:'", tokens$join(" "), "'", call. = FALSE)
  }
  Required(result)
}

# expr ::= seq ( '|' seq )* ;
parse_expr <- function(tokens, optionlist){
  seq <- parse_seq(tokens, optionlist)
  if (tokens$current() != "|"){
    return(seq)
  }

  optional <- FALSE
  result <- if (length(seq) > 1) list(Required(seq)) else seq
  if (length(seq) == 0){
    optional <- TRUE
  }

  while (tokens$current() == "|"){
    tokens$move()
    seq <- parse_seq(tokens, optionlist)
    if (length(seq) == 0){
      optional <- TRUE
    }
    result <- c(result, if (length(seq) > 1) list(Required(seq)) else seq)
  }

  if (length(result) > 1){
    result <- list(Either(result))
  }

  if (optional){
    result <- list(Optional(result))
  }

  result
}

# seq ::= ( atom [ '...' ] )* ;
parse_seq <- function(tokens, optionlist){
  result <- list()
  while (!isTRUE(tokens$current() %in% c("", "]", ")", "|"))){
    atom <- parse_atom(tokens, optionlist)
    if (isTRUE(tokens$current() == "...")){
      atom <- OneOrMore(atom)
      tokens$move()
    }
    result <- c(result, atom)
  }
  result
}

# atom ::= '(' expr ')' | '[' expr ']' | '[' 'options' ']' | '--'
#        | long | shorts | argument | command ;
parse_atom <- function(tokens, optionlist){
  token <- tokens$current()
  result <- list()
  if (token == "("){
    tokens$move()
    result <- list(Required(parse_expr(tokens, optionlist)))
    if (tokens$move() != ")"){
      tokens$error("Unmatched '('")
    }
    result
  } else if (token == "["){
    tokens$move()
    if (tokens$current() == "options"){
      result <- list(Optional(list(AnyOptions())))
      tokens$move()
    } else {
      result <- list(Optional(parse_expr(tokens, optionlist)))
    }
    if (tokens$move() != "]"){
      tokens$error("Unmatched '['")
    }
    result
  } else if (substr(token, 1, 2) == "--"){
    if (token == "--"){
      list(Command(tokens$move()))
    } else {
      parse_long(tokens, optionlist)
    }
  } else if (substr(token, 1, 1) == "-" && token != "-"){
    parse_shorts(tokens, optionlist)
  } else if (grepl("^<.+>$", token) || grepl("^[^a-z]*[A-Z]+[^a-z]*$", token)){
    list(Argument(tokens$move()))
  } else {
    list(Command(tokens$move()))
  }
}

# parses the command line arguments into a list of options and arguments
parse_args <- function(src, optionlist, error = stop){
  QUOTED <- "^'(.*?)'$"
  cmdargs <- length(src) > 1 || any(str_detect(src, QUOTED))
  if (cmdargs){
    src <- sub(QUOTED, "\\1", src)
  }
  tokens <- Tokens(src, error, as_is = cmdargs, strict = TRUE)

  opts <- list()
  while ((token <- tokens$current()) != ""){
    if (token == "--"){
      # if token is '--' then this and the rest of the arguments
      # are positional arguments.
      return(c(opts, lapply(tokens$tokens, function(x) Argument(NULL, x))))
    } else if (grepl("^--", token)){
      long <- parse_long(tokens, optionlist)
      opts <- c(opts, long)
    } else if (grepl("^-.+", token)){
      shorts <- parse_shorts(tokens, optionlist)
      opts <- c(opts, shorts)
    } else {
      opts <- c(opts, Argument(NULL, tokens$move()))
    }
  }
  opts
}

# the part before the first 2 consecutive spaces, which can also be on the next line
option_part <- function(description){
  sub("(?s)  .*", "", str_trim(description), perl = TRUE)
}

# parses the description of an option: "-o FILE --output=FILE  text [default: x]"
parse_option <- function(description){
  description <- str_trim(description)
  options <- gsub(",|=", " ", option_part(description))

  short <- NULL
  long <- NULL
  argcount <- 0
  value <- FALSE
  for (s in strsplit(options, "\\s+")[[1]]){
    if (substring(s, 1, 2) == "--"){
      long <- s
    } else if (substring(s, 1, 1) == "-"){
      short <- s
    } else {
      argcount <- 1
    }
  }
  if (argcount == 1){
    matched <- str_match(description, "(?i)\\[default:\\s+(.*)\\]")
    value <- matched[, 2]
    if (is.na(value)){
      value <- NULL
    }
  }
  Option(short, long, argcount, value)
}

parse_doc_options <- function(doc, usage = usage_lines(doc)){
  OptionList(lapply(option_descriptions(doc, usage)$text, parse_option))
}
