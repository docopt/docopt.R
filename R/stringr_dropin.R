# small replacements of functions in stringr, to avoid a dependency

str_trim <- function(x){
  gsub("^\\s+|\\s+$", "", x)
}

str_split <- function(string, pattern){
  strsplit(string, split = pattern, perl = TRUE)
}

str_detect <- function(string, pattern){
  grepl(pattern, string)
}

str_sub <- function(string, start = 1L, stop = -1L){
  substr(string, start = start, stop = stop)
}

str_replace_all <- function(string, pattern, replacement){
  gsub(pattern, replacement = replacement, x = string, perl = TRUE)
}

str_match <- function(string, pattern){
  ms <- regexpr(pattern = pattern, text = string, perl = TRUE)
  ms_stop <- ms + attr(ms, "match.length") - 1
  cap_start <- attr(ms, "capture.start")
  cap_stop <- cap_start + attr(ms, "capture.length") - 1
  cap_n <- ncol(cap_start)
  m <- vapply(seq_along(string), function(i){
    s <- string[i]
    groups <- vapply(seq_len(cap_n), function(j){
      substr(s, cap_start[i, j], cap_stop[i, j])
    }, "")
    c(substr(s, ms[i], ms_stop[i]), groups)
  }, character(cap_n + 1))
  m <- t(m)
  is.na(m) <- nchar(m) == 0
  m
}
