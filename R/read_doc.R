# Reads the parts of a docopt string, with their position. Used by the parser and by the checks, so that both have the
# same view on what is usage and what is the description of an option.

# one string, without the ANSI codes that are used for formatting the help text
clean_doc <- function(doc){
  if (!is.character(doc) || length(doc) == 0 || anyNA(doc)){
    stop("`doc` must be a character with a docopt string", call. = FALSE)
  }
  doc <- paste(doc, collapse = "\n")
  doc <- gsub("\033\\[[0-9;:?]*[A-Za-z]", "", doc)
  # links: ESC ] ... BEL or ESC ] ... ESC \
  doc <- gsub("\033\\][^\007\033]*(\007|\033\\\\)", "", doc)
  gsub("\r\n", "\n", doc, fixed = TRUE)
}

doc_lines <- function(doc){
  strsplit(doc, "\n", fixed = TRUE)[[1]]
}

# line and column of positions in doc
doc_position <- function(doc, pos){
  newlines <- c(0L, which(strsplit(doc, "")[[1]] == "\n"))
  line <- findInterval(pos - 1L, newlines)
  data.frame(
    line = line,
    column = pos - newlines[line]
  )
}

# positions of each "usage:" that is followed by text
find_usage <- function(doc){
  m <- gregexpr("(?i)usage:(?=\\s*\\S)", doc, perl = TRUE)[[1]]
  doc_position(doc, m[m > 0])
}

# The lines of the usage, for a doc with one "usage:".
# `id` is the number of the usage line, which can be continued on the next lines.
usage_lines <- function(doc){
  start <- find_usage(doc)
  lines <- doc_lines(doc)
  # white space keeps the columns the same
  before <- start$column + nchar("usage:") - 1L
  lines[start$line] <- paste0(strrep(" ", before), substring(lines[start$line], before + 1L))
  lines[seq_len(start$line - 1L)] <- ""

  text <- str_trim(lines)
  text[text == "\\"] <- ""
  indent <- as.integer(regexpr("\\S", lines, perl = TRUE))
  word <- sub("\\s.*", "", text)
  prog <- word[nzchar(text)][1]

  id <- integer(length(lines))
  for (i in which(nzchar(text))){
    if (word[i] == prog){
      id[i] <- max(id) + 1L
      prog_indent <- indent[i]
    } else if (i > 1 && id[i - 1] > 0 && is_continued(text[i - 1], text[i], indent[i] > prog_indent)){
      id[i] <- id[i - 1]
    }
  }

  used <- which(id > 0)
  data.frame(
    line = used,
    column = indent[used],
    id = id[used],
    text = sub("\\s*\\\\$", "", text[used]),
    stringsAsFactors = FALSE
  )
}

# does the usage in `previous` continue in `text`?
is_continued <- function(previous, text, deeper){
  if (grepl("\\\\$", previous)){
    return(TRUE)
  }
  # "Options:", or "<file>  the file to read"
  is_heading <- grepl("^[^][()<>|]*:(\\s|$)", text)
  is_description <- grepl("^(<[^>]*>|\\w+)(\\s{2,}|\\t)\\w", text, perl = TRUE)
  if (is_heading || is_description){
    return(FALSE)
  }
  grepl("^[[(<|]", text) || (deeper && !grepl("^-", text))
}

# descriptions of options: they start with a dash on a new line, or after "options:"
option_descriptions <- function(doc, usage = usage_lines(doc)){
  m <- gregexpr("(?i)(\\n|Options:)\\s*-", doc, perl = TRUE)[[1]]
  found <- m > 0
  start <- m[found]
  dash <- start + attr(m, "match.length")[found] - 1L
  end <- c(start[-1] - 1L, nchar(doc))[seq_along(start)]
  descriptions <- cbind(
    doc_position(doc, dash),
    text = substring(rep_len(doc, length(dash)), dash, end),
    stringsAsFactors = FALSE
  )
  descriptions[!(descriptions$line %in% usage$line), , drop = FALSE]
}
