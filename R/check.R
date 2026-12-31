#' Check a docopt string
#'
#' `check_docopt` tells what is wrong with a docopt string: at which position, and how it can be repaired.
#' It is meant for the author of a script: use it while writing the docopt string, or in a test.
#'
#' There are two types of problems:
#'
#' - An **error** is a docopt string that can not be interpreted, for example because a bracket is not closed.
#' [docopt()] gives a warning for these, which will become an error in a future version.
#' - A **warning** is a docopt string that is probably not what you meant, for example a default that is ignored.
#' [docopt()] does not mention these.
#'
#' @example example/check_docopt.R
#' @param doc `character` with the docopt string, or its lines.
#' @return `data.frame` with a row for each problem and the columns `line`, `column`, `severity`, `message` and `hint`,
#' invisibly. It has no rows if there are no problems, which can be used in a test.
#' @export
check_docopt <- function(doc){
  doc <- clean_doc(doc)
  problems <- syntax_errors(doc)
  if (nrow(find_usage(doc)) == 1){
    problems <- rbind(problems, syntax_warnings(doc))
  }
  problems <- problems[order(problems$line, problems$column), , drop = FALSE]
  rownames(problems) <- NULL
  print_problems(problems, doc)
  invisible(problems)
}

print_problems <- function(problems, doc){
  if (nrow(problems) == 0){
    cat("No problems found.\n")
    return(invisible())
  }
  n <- c(error = 0L, warning = 0L)
  n[] <- vapply(names(n), function(s) sum(problems$severity == s), 0L)
  counts <- paste0(n, " ", names(n), ifelse(n == 1, "", "s"))
  cat(paste(counts[n > 0], collapse = ", "), "\n", sep = "")

  prefix <- ifelse(problems$severity == "error", "Error", "Warning")
  cat(paste0("\n", format_problems(problems, doc, prefix), "\n"), sep = "")
}

# message, line with a marker and hint, for each problem
format_problems <- function(problems, doc, prefix){
  lines <- doc_lines(doc)
  prefix <- rep_len(prefix, nrow(problems))
  vapply(seq_len(nrow(problems)), function(i){
    p <- problems[i, ]
    if (is.na(p$line)){
      return(paste(c(paste0(prefix[i], ": ", p$message), p$hint[!is.na(p$hint)]), collapse = "\n"))
    }
    before <- substr(lines[p$line], 1, p$column - 1)
    number <- paste0("  ", p$line, " | ")
    text <- c(
      paste0(prefix[i], ", line ", p$line, ": ", p$message),
      paste0(number, lines[p$line]),
      # tabs keep their width
      paste0(strrep(" ", nchar(number)), gsub("[^\t]", " ", before), "^"),
      p$hint[!is.na(p$hint)]
    )
    paste(text, collapse = "\n")
  }, "")
}

# condition with a class, so scripts and tests can recognize it
syntax_condition <- function(errors, doc, type = c("warning", "error")){
  type <- match.arg(type)
  text <- format_problems(errors, doc, "Invalid docopt string")
  if (type == "warning"){
    text <- c(text, "This will be an error in a future version of docopt.")
  }
  structure(
    class = c(paste0("docopt_syntax_", type), type, "condition"),
    list(
      message = paste(text, collapse = "\n\n"),
      call = NULL,
      problems = errors
    )
  )
}

problem <- function(
    line = NA_integer_,
    column = NA_integer_,
    message = character(),
    hint = NA_character_,
    severity = character()
){
  # the message can be the same for all lines
  n <- if (length(message)) length(line) else 0L
  data.frame(
    line = rep_len(line, n),
    column = rep_len(column, n),
    severity = rep_len(severity, n),
    message = rep_len(message, n),
    hint = rep_len(hint, n),
    stringsAsFactors = FALSE
  )
}

# strings that can not be interpreted
syntax_errors <- function(doc){
  if (nrow(find_usage(doc)) != 1){
    problems <- check_usage_found(doc)
  } else {
    tokens <- usage_tokens(doc)
    options <- described_options(doc)
    used <- used_options(tokens, options)
    problems <- rbind(
      check_program(doc),
      check_brackets(tokens),
      check_angles(tokens),
      check_any_options(tokens),
      check_values(used, options),
      check_described_twice(options)
    )
  }
  problems$severity <- rep_len("error", nrow(problems))
  problems[order(problems$line, problems$column), , drop = FALSE]
}

# strings that are probably not what was meant
syntax_warnings <- function(doc){
  tokens <- usage_tokens(doc)
  options <- described_options(doc)
  used <- used_options(tokens, options)
  problems <- rbind(
    check_usage_ignored(doc),
    check_separate_values(used, tokens),
    check_typos(used, options),
    check_unused(used, options, tokens),
    check_names(used, options, tokens),
    check_option_names(options),
    check_spaces(options),
    check_defaults(options)
  )
  problems$severity <- rep_len("warning", nrow(problems))
  problems
}

# tokens of the usage with their position; id is the usage line they belong to
usage_tokens <- function(doc){
  usage <- usage_lines(doc)
  pattern <- "\\.\\.\\.|[][()|]|(<[^<>]*>|(?!\\.\\.\\.)[^][()|\\s])+"
  m <- gregexpr(pattern, usage$text, perl = TRUE)
  text <- regmatches(usage$text, m)
  n <- lengths(text)
  tokens <- data.frame(
    text = unlist(text),
    line = rep(usage$line, n),
    column = rep(usage$column, n) + unlist(m) - 1L,
    id = rep(usage$id, n),
    stringsAsFactors = FALSE
  )
  # the program name is not part of the pattern
  tokens[tokens$text != tokens$text[1], , drop = FALSE]
}

described_options <- function(doc){
  descriptions <- option_descriptions(doc)
  options <- lapply(descriptions$text, parse_option)
  or_na <- function(x) if (is.null(x)) NA_character_ else x
  descriptions$short <- vapply(options, function(o) or_na(o$short), "")
  descriptions$long <- vapply(options, function(o) or_na(o$long), "")
  descriptions$name <- vapply(options, function(o) o$name(), "")
  descriptions$has_value <- vapply(options, function(o) o$argcount > 0, NA)
  descriptions$no_default <- vapply(options, function(o) is.null(o$value) || isFALSE(o$value), NA)
  descriptions$options <- option_part(descriptions$text)
  words <- strsplit(gsub("[,=]", " ", descriptions$options), "\\s+")
  descriptions$values <- lapply(words, function(w) w[!grepl("^-", w)])
  descriptions
}

# The options in the usage: `value` is attached to the option, `following` is the next token,
# `described` the row in options and `takes` the row of the token that is used as value.
used_options <- function(tokens, options){
  used <- lapply(which(grepl("^-", tokens$text) & !(tokens$text %in% c("-", "--"))), function(i){
    is_next <- i < nrow(tokens) && tokens$id[i + 1] == tokens$id[i]
    following <- if (is_next) tokens$text[i + 1] else ""
    parts <- split_option(tokens$text[i], options)
    has_value <- options$has_value[parts$described] %in% TRUE
    takes <- has_value & is.na(parts$value) & is_value(following)
    cbind(
      parts,
      line = tokens$line[i],
      column = tokens$column[i],
      following = following,
      takes = ifelse(takes, i + 1L, NA_integer_),
      stringsAsFactors = FALSE
    )
  })
  if (length(used)){
    return(do.call(rbind, used))
  }
  data.frame(
    name = character(),
    value = character(),
    described = integer(),
    line = integer(),
    column = integer(),
    following = character(),
    takes = integer(),
    stringsAsFactors = FALSE
  )
}

# --long=value is one option, -abc can be three
split_option <- function(text, options){
  if (startsWith(text, "--")){
    name <- sub("=.*", "", text)
    return(data.frame(
      name = name,
      value = if (name == text) NA_character_ else sub("^[^=]*=", "", text),
      described = match(name, options$long),
      stringsAsFactors = FALSE
    ))
  }
  left <- substring(text, 2)
  name <- value <- character()
  while (nzchar(left)){
    name <- c(name, paste0("-", substr(left, 1, 1)))
    left <- substring(left, 2)
    has_value <- options$has_value[match(tail(name, 1), options$short)] %in% TRUE
    if (nzchar(left) && (has_value || grepl("^[=<]", left))){
      value <- c(value, sub("^=", "", left))
      left <- ""
    } else {
      value <- c(value, NA_character_)
    }
  }
  data.frame(
    name = name,
    value = value,
    described = match(name, options$short),
    stringsAsFactors = FALSE
  )
}

is_value <- function(text){
  nzchar(text) & !(text %in% c("[", "]", "(", ")", "|", "...")) & !startsWith(text, "-")
}

check_usage_found <- function(doc){
  found <- find_usage(doc)
  if (nrow(found) > 1){
    return(problem(
      line = found$line[2],
      column = found$column[2],
      message = "More than one \"usage:\" (case-insensitive).",
      hint = paste0("The first one is in line ", found$line[1], ".")
    ))
  }
  empty <- regexpr("(?i)usage:", doc, perl = TRUE)
  if (empty > 0){
    position <- doc_position(doc, as.integer(empty))
    return(problem(
      line = position$line,
      column = position$column,
      message = "There is no text after 'usage:'.",
      hint = "Add a line with the name of the program and its arguments."
    ))
  }
  problem(
    message = "'usage:' (case-insensitive) not found.",
    hint = "Add a line that starts with 'Usage:', followed by the name of the program and its arguments."
  )
}

# prog[options] would be the name of the program
check_program <- function(doc){
  usage <- usage_lines(doc)
  usage <- usage[!duplicated(usage$id), , drop = FALSE]
  word <- sub("\\s.*", "", usage$text)
  bracket <- as.integer(regexpr("[[(|]", word))
  found <- bracket > 0
  problem(
    usage$line[found],
    (usage$column + bracket - 1L)[found],
    message = sprintf("There is no space between the name of the program and '%s'.",
      substr(word, bracket, bracket)[found]),
    hint = sprintf("Write '%s %s'.", substr(word, 1, bracket - 1L), substring(word, bracket))[found]
  )
}

# each usage line must have matching brackets
check_brackets <- function(tokens){
  closing <- c("(" = ")", "[" = "]")
  found <- list()
  report <- function(i, message, hint){
    found[[length(found) + 1]] <<- problem(tokens$line[i], tokens$column[i], message, hint)
  }
  not_closed <- function(i, where, neighbour){
    open <- tokens$text[i]
    report(
      i,
      message = paste0("'", open, "' is not closed."),
      hint = paste0("Add a '", closing[[open]], "' ", where, " '", tokens$text[neighbour], "'.")
    )
  }

  for (rows in split(seq_len(nrow(tokens)), tokens$id)){
    open <- integer()
    for (i in rows){
      token <- tokens$text[i]
      if (token %in% names(closing)){
        open <- c(open, i)
      } else if (token %in% closing){
        expected <- closing[tokens$text[open]]
        matching <- tail(which(expected == token), 1)
        if (length(matching)){
          for (o in open[-seq_len(matching)]){
            not_closed(o, "before", i)
          }
          open <- head(open, matching - 1)
        } else if (length(open)){
          report(
            i,
            message = paste0("'", tokens$text[tail(open, 1)], "' is closed with '", token, "'."),
            hint = paste0("Replace '", token, "' with '", tail(expected, 1), "'.")
          )
          open <- head(open, -1)
        } else {
          start <- names(closing)[closing == token]
          report(
            i,
            message = paste0("'", token, "' is not opened."),
            hint = paste0("Add a '", start, "' or remove this '", token, "'.")
          )
        }
      }
    }
    for (o in open){
      not_closed(o, "after", tail(rows, 1))
    }
  }
  do.call(rbind, c(list(problem()), found))
}

check_angles <- function(tokens){
  # without the complete ones
  rest <- gsub("<[^<>]*>", "", tokens$text)
  open <- grepl("<", rest, fixed = TRUE)
  close <- grepl(">", rest, fixed = TRUE) & !open
  rbind(
    problem(
      tokens$line[open],
      tokens$column[open],
      message = sprintf("'%s' has a '<' without '>'.", tokens$text[open]),
      hint = sprintf("Write '%s>'.", tokens$text[open])
    ),
    problem(
      tokens$line[close],
      tokens$column[close],
      message = sprintf("'%s' has a '>' without '<'.", tokens$text[close]),
      hint = "Write the name of an argument as '<name>'."
    )
  )
}

# [options] can not be combined with something else between the same brackets
check_any_options <- function(tokens){
  n <- nrow(tokens)
  previous <- c("", tokens$text[-n])[seq_len(n)]
  following <- c(tokens$text[-1], "")[seq_len(n)]
  last <- !duplicated(tokens$id, fromLast = TRUE)
  # a bracket that is not closed is reported by check_brackets
  found <- tokens$text == "options" & previous == "[" & following != "]" & !last
  problem(
    tokens$line[found],
    tokens$column[found],
    message = sprintf("'options' is followed by '%s'.", following[found]),
    hint = "Write '[options]' separately from the rest."
  )
}

# an option must have a value in both the usage and its description, or in neither
check_values <- function(used, options){
  used <- used[!duplicated(used$name), , drop = FALSE]
  description <- options[used$described, , drop = FALSE]
  described <- !is.na(used$described)

  missing <- description$has_value %in% TRUE & is.na(used$value) & is.na(used$takes)
  value <- vapply(description$values[missing], function(v) v[1], "")
  write_as <- paste0(used$name, ifelse(startsWith(used$name, "--"), "=", " "))
  hint <- ifelse(
    is_text(description$values[missing], description$options[missing]),
    sprintf("Use two spaces between the option and its description in line %d.", description$line[missing]),
    sprintf("Write '%s%s', or remove the value in line %d.", write_as[missing], value, description$line[missing])
  )

  surplus <- described & !(description$has_value %in% TRUE) & !is.na(used$value)
  # -x=<x> would be read as the options -x, -=, -<, ...
  unknown <- !described & !startsWith(used$name, "--") & !is.na(used$value)
  rbind(
    problem(
      used$line[missing],
      used$column[missing],
      message = sprintf("'%s' takes a value according to line %d, but not here.", used$name[missing],
        description$line[missing]),
      hint = hint
    ),
    problem(
      used$line[surplus],
      used$column[surplus],
      message = sprintf("'%s' has a value here, but not in its description.", used$name[surplus]),
      hint = sprintf("Write '%s%s' in line %d.", write_as[surplus], used$value[surplus], description$line[surplus])
    ),
    problem(
      used$line[unknown],
      used$column[unknown],
      message = sprintf("'%s' has a value, but it is not described.", used$name[unknown]),
      hint = sprintf("Add a line with '%s%s' and its description under 'Options:'.", write_as[unknown],
        used$value[unknown])
    )
  )
}

# more words than options: these are not the names of values
is_text <- function(values, options){
  n_options <- lengths(regmatches(options, gregexpr("(^|[ ,])-", options)))
  lengths(values) > n_options
}

check_described_twice <- function(options){
  found <- lapply(c("short", "long"), function(type){
    name <- options[[type]]
    twice <- !is.na(name) & duplicated(name) & !grepl("^-+$", name)
    problem(
      options$line[twice],
      options$column[twice],
      message = sprintf("'%s' is described twice.", name[twice]),
      hint = sprintf("The first description is in line %d.", options$line[match(name[twice], name)])
    )
  })
  found <- do.call(rbind, found)
  # -a --all twice is one problem
  found[!duplicated(found$line), , drop = FALSE]
}

# lines directly below the usage that look like usage, but are not
check_usage_ignored <- function(doc){
  usage <- usage_lines(doc)
  lines <- doc_lines(doc)
  text <- str_trim(lines)
  indent <- as.integer(regexpr("\\S", lines, perl = TRUE))
  prog <- sub("\\s.*", "", usage$text[1])

  found <- list(problem())
  report <- function(i, message, hint){
    found[[length(found) + 1]] <<- problem(i, indent[i], message, hint)
  }
  for (i in seq_along(lines)){
    if (i %in% usage$line || !((i - 1) %in% usage$line) || !nzchar(text[i])){
      next
    }
    deeper <- indent[i] > tail(usage$column[usage$line < i & !duplicated(usage$id)], 1)
    if (grepl("^-", text[i])){
      if (deeper && !grepl("  |\t", text[i])){
        report(
          i,
          message = "This line is read as the description of an option, not as usage.",
          hint = "To continue the usage, end the previous line with a '\\', or use brackets: '[--option]'."
        )
      }
    } else if (!grepl("^[^][()<>|]*:(\\s|$)", text[i])){
      word <- sub("\\s.*", "", text[i])
      report(
        i,
        message = "This line is not used: it is directly below the usage, but is not part of it.",
        hint = if (is_similar(word, prog)){
          sprintf("Did you mean '%s' instead of '%s'?", prog, word)
        } else {
          sprintf("Start a usage line with '%s', or add an empty line above this one.", prog)
        }
      )
    }
  }
  do.call(rbind, found)
}

# a small number of typing errors, compared with the length
is_similar <- function(x, y){
  distance <- diag(as.matrix(adist(x, y, counts = FALSE)))
  # swapped letters count as two
  distance > 0 & distance <= pmin(2, nchar(x) %/% 2)
}

# -p PATHS: without a description these are an option and an argument
check_separate_values <- function(used, tokens){
  used <- used[!duplicated(used$name), , drop = FALSE]
  separate <- is.na(used$described) & is.na(used$value) & is_argument(used$following)
  used <- used[separate, , drop = FALSE]
  problem(
    used$line,
    used$column,
    message = sprintf("'%s' is an argument, not the value of '%s'.", used$following, used$name),
    hint = sprintf("If it is a value, add a line with '%s %s' and its description under 'Options:'.", used$name,
      used$following)
  )
}

is_argument <- function(text){
  # same as in parse_atom
  grepl("^<.+>$", text) | grepl("^[^a-z]*[A-Z]+[^a-z]*$", text)
}

# --sped in the usage, and --speed only in the description
check_typos <- function(used, options){
  used <- used[!duplicated(used$name) & is.na(used$described) & startsWith(used$name, "--"), , drop = FALSE]
  candidates <- setdiff(options$long, c(NA, used$name))
  similar <- vapply(used$name, function(name){
    close <- candidates[is_similar(rep_len(name, length(candidates)), candidates)]
    c(close, NA)[1]
  }, "")
  found <- !is.na(similar)
  problem(
    used$line[found],
    used$column[found],
    message = sprintf("'%s' is not described, but '%s' is.", used$name[found], similar[found]),
    hint = "Use the same name if this is the same option."
  )
}

# described options that can not be used
check_unused <- function(used, options, tokens){
  n <- nrow(tokens)
  if (any(tokens$text[-1] == "options" & tokens$text[-n] == "[")){
    return(problem())
  }
  unused <- !(seq_len(nrow(options)) %in% used$described) & !(options$name %in% used$name) &
    !grepl("^-+$", options$name)
  problem(
    options$line[unused],
    options$column[unused],
    message = sprintf("'%s' is described, but it is not in the usage.", options$name[unused]),
    hint = "Add it to the usage, or add '[options]' for all described options."
  )
}

# different elements that get the same name in the result
check_names <- function(used, options, tokens){
  is_positional <- !grepl("^-", tokens$text) &
    !(tokens$text %in% c("[", "]", "(", ")", "|", "...", "options")) &
    !(seq_len(nrow(tokens)) %in% used$takes)
  elements <- rbind(
    options[c("name", "line", "column")],
    data.frame(
      name = ifelse(is.na(used$described), used$name, options$name[used$described]),
      used[c("line", "column")],
      stringsAsFactors = FALSE
    ),
    data.frame(
      name = tokens$text[is_positional],
      tokens[is_positional, c("line", "column")],
      stringsAsFactors = FALSE
    )
  )
  elements <- elements[!duplicated(elements$name), , drop = FALSE]
  stripped <- strip_name(elements$name)
  double <- duplicated(stripped) & nzchar(stripped)
  first <- elements$name[match(stripped[double], stripped)]
  problem(
    elements$line[double],
    elements$column[double],
    message = sprintf("'%s' and '%s' have the same name in the result: '%s'.", first, elements$name[double],
      stripped[double]),
    hint = "Rename one of them, or use `strip_names = FALSE` in `docopt()`."
  )
}

check_option_names <- function(options){
  no_name <- grepl("^-($|-{2,}$)", options$name)
  long_short <- !is.na(options$short) & nchar(options$short) > 2 & !no_name
  second <- sub("(?s)^.*?  +(--?\\w[^ ]*)?.*$", "\\1", str_trim(options$text), perl = TRUE)
  lost <- grepl("(?s)^[^ ]+(?: [^ ]+)*  +--?\\w", str_trim(options$text), perl = TRUE)
  rbind(
    problem(
      options$line[no_name],
      options$column[no_name],
      message = "This line is read as the description of an option, because it starts with '-'.",
      hint = "Use for example '*' if this is an item of a list."
    ),
    problem(
      options$line[long_short],
      options$column[long_short],
      message = sprintf("'%s' has one dash, but more than one letter.", options$short[long_short]),
      hint = sprintf("Write '-%s'.", options$short[long_short])
    ),
    problem(
      options$line[lost],
      options$column[lost],
      message = sprintf("'%s' is read as description, because there are two spaces before it.", second[lost]),
      hint = "Use one space or a comma between the names of an option."
    )
  )
}

check_spaces <- function(options){
  # other lines that start with a dash are reported by check_option_names
  text <- is_text(options$values, options$options) & !grepl("^-+$", options$name)
  problem(
    options$line[text],
    options$column[text],
    message = sprintf("The description of '%s' is read as its value.", options$name[text]),
    hint = "Use two spaces between an option and its description."
  )
}

check_defaults <- function(options){
  has_default <- grepl("(?i)\\[default:", options$text, perl = TRUE)
  no_value <- has_default & !options$has_value
  no_space <- has_default & options$has_value & options$no_default &
    grepl("(?i)\\[default:[^\\s\\]]", options$text, perl = TRUE)
  rbind(
    problem(
      options$line[no_value],
      options$column[no_value],
      message = sprintf("The default of '%s' is ignored, because the option has no value.", options$name[no_value]),
      hint = sprintf("Write '%s', or remove the default.", with_value(options$name[no_value]))
    ),
    problem(
      options$line[no_space],
      options$column[no_space],
      message = sprintf("The default of '%s' is ignored, because there is no space after 'default:'.",
        options$name[no_space]),
      hint = "Write '[default: x]'."
    )
  )
}

with_value <- function(name){
  paste0(name, ifelse(startsWith(name, "--"), "=<value>", " <value>"))
}
