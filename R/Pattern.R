Pattern <- setRefClass(
  "Pattern",
  fields = list(
    children = "list"
  ),
  methods = list(
    initialize = function(.children = list()){
      children <<- .children
    },
    toString = function(){
      formals <- paste0(vapply(children, as.character, ""), collapse = ", ")
      paste0(class(.self), "(", formals, ")")
    },
    show = function(){
      cat(toString())
    },
    match = function(){
      stop("classes inheriting from Pattern
                  must overload the match method")
    },
    # all leaves, or all patterns of the given types
    flat = function(...){
      types <- list(...)
      if (class(.self) %in% types){
        return(list(.self))
      }
      if (length(children) == 0){
        return(list(.self))
      }
      unlist(lapply(children, function(child){
        child$flat(...)
      }))
    },
    fix = function(){
      fix_identities()
      fix_repeating_arguments()
    },
    # make pattern-tree tips point to same object if they are equal
    fix_identities = function(uniq = NULL){
      if (length(children) == 0){
        return(.self)
      }
      if (is.null(uniq)){
        uniq <- flat()
        names(uniq) <- vapply(uniq, as.character, "")
      }
      for (i in seq_along(children)){
        child <- children[[i]]
        if (length(child$children)){
          # TODO check what uniq does.
          child$fix_identities(uniq)
        } else {
          children[[i]] <<- uniq[[child$toString()]]
        }
      }
      uniq
    },
    # find arguments that should accumulate values and fix them
    fix_repeating_arguments = function(){
      eith <- lapply(either()$children, function(c) c$children)
      for (child in eith){
        nms <- vapply(child, as.character, "")
        counts <- table(nms)
        for (e in child){
          if (isTRUE(unname(counts[as.character(e)] > 1))){
            if (inherits(e, "Argument") || (inherits(e, "Option") && e$argcount > 0)){
              if (is.null(e$value)){
                e$value <- list()
              } else if (!inherits(e$value, "list")){
                e$value <- as.list(e$value)
              }
            }
            if (inherits(e, "Command") || (inherits(e, "Option") && e$argcount == 0)){
              e$value <- 0L
            }
          }
        }
      }
      .self
    },
    # rewrite the pattern as one Either, with a Required for each combination
    either = function(){
      if (length(children) == 0L){
        return(Either(list(Required(list(.self)))))
      }
      ret <- list()
      groups <- list(list(.self))
      while (length(groups)){
        .children <- head(groups, 1)[[1]]
        groups <- tail(groups, -1)
        type <- c("Either", "Required", "Optional", "OneOrMore", "AnyOptions")
        childtype <- vapply(.children, class, "")
        m <- base::match(childtype, type, nomatch = 0L)

        if (any(m > 0)){
          # take first child bigger than zero
          idx <- which(m > 0L)[1]
          child <- .children[[idx]]
          .children <- .children[-idx]
          if (inherits(child, "Either")){
            for (ci in child$children){
              group <- c(ci, .children)
              groups[[length(groups) + 1]] <- group
            }
          } else if (inherits(child, "OneOrMore")){
            group <- c(child$children, child$children, .children)
            groups[[length(groups) + 1]] <- group
          } else {
            group <- c(child$children, .children)
            groups[[length(groups) + 1]] <- group
          }
        } else {
          ret[[length(ret) + 1]] <- .children
        }
      }
      Either(lapply(ret, function(e) Required(e)))
    }
  )
)

Argument <- setRefClass(
  "Argument",
  contains = "Pattern",
  fields = c("argname", "value"),
  methods = list(
    initialize = function(argname, value = NULL){
      argname <<- argname
      value <<- value
    },
    name = function(){
      argname
    },
    toString = function(){
      paste0("Argument(", argname, ",", value, ")")
    },
    match = function(left, collected = list()){
      argsidx <- which(vapply(left, class, "") == "Argument")
      arg <- head(argsidx, 1)
      if (!length(arg)){
        return(matched(FALSE, left, collected))
      }
      arg <- left[[arg]]
      left <- Filter(function(l){
        !identical(l, arg)
      }, left)
      if (is.null(value) || !is.list(value)){
        collected <- c(collected, list(Argument(name(), arg$value)))
        return(matched(TRUE, left, collected))
      }
      same_name <- Filter(function(a){
        inherits(a, "Argument") && identical(a$name(), name())
      }, collected)
      if (length(same_name)){
        same_name[[1]]$value <- c(same_name[[1]]$value, arg$value)
        return(matched(TRUE, left, collected))
      } else {
        collected <- c(collected, Argument(name(), arg$value))
        return(matched(TRUE, left, collected))
      }
    }
  )
)

Command <- setRefClass(
  "Command",
  contains = "Pattern",
  fields = c("cmdname", "value"),
  methods = list(
    initialize = function(cmdname, value = FALSE){
      cmdname <<- cmdname
      value <<- value
    },
    name = function(){
      cmdname
    },
    toString = function(){
      paste0("Command(", cmdname, ",", value, ")")
    },
    match = function(left, collected = list()){
      argsidx <- which(vapply(left, class, "") == "Argument")
      firstarg <- head(argsidx, 1)
      if (!length(firstarg) || left[[firstarg]]$value != name()){
        return(matched(FALSE, left, collected))
      }
      left <- left[-firstarg]
      if (!is.integer(value)){
        return(matched(TRUE, left, c(collected, Command(name(), TRUE))))
      }
      # a repeated command is counted
      same_name <- vapply(collected, function(a){
        inherits(a, "Command") && identical(a$name(), name())
      }, NA)
      counted <- lapply(collected[same_name], function(a) a$value)
      # a new object, because an alternative may also use the previous one
      command <- Command(name(), sum(1L, unlist(counted)))
      matched(TRUE, left, c(collected[!same_name], command))
    }
  )
)

Option <- setRefClass(
  "Option",
  contains = "Pattern",
  fields = c("short", "long", "argcount", "value", "cardinality"),
  methods = list(
    initialize = function(short = NULL, long = NULL, argcount = 0L, value = FALSE){
      short <<- short
      long <<- long
      argcount <<- argcount
      if (argcount && missing(value)){
        value <<- NULL
      } else {
        value <<- value
      }
      cardinality <<- 1L
    },
    toString = function(){
      val <- value
      if (length(val) > 1){
        val <- paste0("[", paste0(val, collapse = ","), "]")
      }
      paste0("Option(", short, ",", long, ",", argcount, ",", val, ")")
    },
    name = function(){
      if (!is.null(long)) long else short
    },
    match = function(left, collected = list()){
      pos <- single_match(left)
      if (pos == 0){
        return(matched(FALSE, left, collected))
      }
      match <- left[[pos]]
      left_ <- left[-pos]

      same_name <- Filter(function(l){
        identical(name(), l$name())
      }, collected)
      if (class(value) %in% c("list", "integer")){

        if (is.integer(value)){
          match$value <- 1L
        }

        if (length(same_name)){
          if (is.integer(value)){
            same_name[[1]]$value <- same_name[[1]]$value + match$value
          } else {
            same_name[[1]]$value <- c(same_name[[1]]$value, match$value)
          }
          return(matched(TRUE, left_, collected))
        }
      }
      matched(TRUE, left_, c(collected, match))
    },
    single_match = function(left){
      # positional arguments on the command line have no name, so this is a list
      nms <- lapply(left, function(l) l$name())
      base::match(name(), nms, nomatch = 0)
    }
  )
)

Required <- setRefClass(
  "Required",
  contains = "Pattern",
  methods = list(
    match = function(left, collected = list()){
      m <- matched(TRUE, left, collected)
      for (p in children){
        m <- p$match(m$left, m$collected)
        if (!m$matched){
          return(matched(FALSE, left, collected))
        }
      }
      m
    }
  )
)

Optional <- setRefClass(
  "Optional",
  contains = "Pattern",
  methods = list(
    match = function(left, collected = list()){
      m <- matched(FALSE, left, collected)
      for (p in children){
        m <- p$match(m$left, m$collected)
      }
      m$matched <- TRUE
      m
    }
  )
)

AnyOptions <- setRefClass("AnyOptions", contains = "Optional")

OneOrMore <- setRefClass(
  "OneOrMore",
  contains = "Pattern",
  methods = list(
    match = function(left, collected = list()){
      m <- matched(TRUE, left, collected)
      l_ <- character()
      times <- 0L
      while (m$matched){
        # could it be that something didn't match but changed left or collected?
        m <- children[[1]]$match(m$left, m$collected)
        if (m$matched){
          times <- times + 1L
        }
        if (identical(paste0(l_, collapse = ", "), paste0(m$left, collapse = ", "))){
          break
        }
        l_ <- m$left
      }
      if (times >= 1){
        matched(TRUE, m$left, m$collected)
      } else {
        matched(FALSE, left, collected)
      }
    }
  )
)

Either <- setRefClass(
  "Either",
  contains = "Pattern",
  methods = list(
    # the outcome that leaves the fewest arguments
    match = function(left, collected = list()){
      m <- matched(FALSE, left, collected)
      outcomes <- lapply(children, function(p){
        p$match(left, collected)
      })
      outcomes <- Filter(function(p){
        p$matched
      }, outcomes)
      if (length(outcomes)){
        sizes <- vapply(outcomes, function(o) length(o$left), 0L)
        return(outcomes[[which.min(sizes)]])
      }
      matched(FALSE, left, collected)
    }
  )
)

#' as.character.Pattern
#'
#' as.character.Pattern
#' @keywords internal
setMethod("as.character", "Pattern", function(x, ...){
  x$toString()
})

# utility function for returning a tuple of a match
matched <- function(matched, left, collected){
  list(matched = matched, left = left, collected = collected)
}

# utility function for collecting options
OptionList <- setRefClass(
  "OptionList",
  fields = list(
    options = "list"
  ),
  methods = list(
    initialize = function(.options = list()){
      options <<- .options
    },
    push = function(o){
      options <<- append(options, o)
    }
  )
)
