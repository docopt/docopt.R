# check without printing
quiet_check <- function(doc){
  capture.output(problems <- check_docopt(doc))
  problems
}

expect_problem <- function(doc, message, line, column, severity = "error", hint = NULL){
  problems <- quiet_check(doc)
  found <- problems[grepl(message, problems$message, fixed = TRUE), ]
  expect_equal(nrow(found), 1, info = doc)
  expect_equal(found$line, line, info = doc)
  expect_equal(found$column, column, info = doc)
  expect_equal(found$severity, severity, info = doc)
  if (!is.null(hint)){
    expect_match(found$hint, hint, fixed = TRUE, info = doc)
  }
}

with_options <- function(usage, ...){
  paste(c(paste("Usage: prog", usage), "", "Options:", ...), collapse = "\n")
}

test_that("a valid docopt string has no problems", {
  doc <- "Naval Fate.

Usage:
  naval_fate ship new <name>...
  naval_fate ship <name> move <x> <y> [--speed=<kn>]
  naval_fate mine (set|remove) <x> <y> [--moored|--drifting]
  naval_fate -h | --help

Options:
  -h --help     Show this screen.
  --speed=<kn>  Speed in knots [default: 10].
  --moored      Moored (anchored) mine.
  --drifting    Drifting mine.
"
  expect_output(problems <- check_docopt(doc), "No problems found")
  expect_equal(nrow(problems), 0)
  expect_equal(names(problems), c("line", "column", "severity", "message", "hint"))
  expect_silent(docopt(doc, "ship new a"))
})

test_that("brackets are checked", {
  expect_problem("Usage: prog [-a <x>", "'[' is not closed", 1, 13, hint = "']' after '<x>'")
  expect_problem("Usage:\n  prog a\n  prog (a | b", "'(' is not closed", 3, 8)
  expect_problem("Usage: prog (a [b) c", "'[' is not closed", 1, 16, hint = "']' before ')'")
  expect_problem("Usage: prog [a)", "'[' is closed with ')'", 1, 15, hint = "with ']'")
  expect_problem("Usage: prog a]", "']' is not opened", 1, 14)
  expect_problem("Usage: prog [options -a]", "'options' is followed by '-a'", 1, 14)
})

test_that("names of arguments and the program are checked", {
  expect_problem("Usage: prog <file", "'<file' has a '<' without '>'", 1, 13, hint = "<file>")
  expect_problem("Usage: prog file>", "'file>' has a '>' without '<'", 1, 13)
  expect_problem("Usage: prog[options]", "no space", 1, 12, hint = "'prog [options]'")
})

test_that("the usage is checked", {
  expect_problem("Usage:\n", "no text after 'usage:'", 1, 1)
  expect_problem("Usage: prog\nusage: x", "More than one", 2, 1)
  expect_problem("prog", "not found", NA_integer_, NA_integer_)
})

test_that("values in the usage and the description are compared", {
  expect_problem(with_options("[--speed]", "  --speed=<kn>  Speed."), "'--speed' takes a value", 1, 14,
    hint = "'--speed=<kn>'")
  expect_problem(with_options("[--speed=<kn>]", "  --speed  Speed."), "has a value here", 1, 14)
  expect_problem("Usage: prog [-x=<x>]", "'-x' has a value, but it is not described", 1, 14)
  expect_equal(nrow(quiet_check(with_options("[-o FILE] -v <x>", "  -o FILE  Out.", "  -v  Verbose."))), 0)
  expect_equal(nrow(quiet_check(with_options("[-vofile]", "  -o FILE  Out.", "  -v  Verbose."))), 0)
})

test_that("one space before a description is reported", {
  doc <- with_options("[--verbose]", "  --verbose print more text")
  expect_problem(doc, "'--verbose' takes a value", 1, 14, hint = "two spaces")
  expect_problem(doc, "is read as its value", 4, 3, "warning", hint = "two spaces")
})

test_that("an option that is described twice is reported once", {
  doc <- with_options("[options]", "  -a --all  All.", "  -b  Both.", "  -a --all  Again.")
  expect_problem(doc, "described twice", 6, 3, hint = "line 4")
})

test_that("ignored defaults are reported", {
  doc <- with_options("[options]", "  -o <f>  Out [default:x].", "  -p  P [default: x].")
  expect_problem(doc, "default of '-o' is ignored", 4, 3, "warning", hint = "[default: x]")
  expect_problem(doc, "default of '-p' is ignored", 5, 3, "warning", hint = "-p <value>")
})

test_that("options that do not agree are reported", {
  doc <- with_options("[--sped=<kn>]", "  --speed=<kn>  Speed.")
  expect_problem(doc, "'--sped' is not described, but '--speed' is", 1, 14, "warning")
  expect_problem(doc, "'--speed' is described, but it is not in the usage", 4, 3, "warning")
  expect_problem(with_options("[options]", "  -verbose  V."), "has one dash", 4, 3, "warning", hint = "--verbose")
  expect_problem(with_options("[options]", "  -z  --zz  Z."), "'--zz' is read as description", 4, 3, "warning")
})

test_that("a value without a description is reported (#28)", {
  problems <- quiet_check("Usage: x.R -p PATHS -o OUTPUT [ -n GENENAME ]")
  expect_equal(problems$severity, rep("warning", 3))
  expect_match(problems$message, "is an argument, not the value of")
})

test_that("lines that are not used are reported", {
  expect_problem("Usage:\n  prog a\n  porg b", "not used", 3, 3, "warning", hint = "'prog' instead of 'porg'")
  expect_problem("Usage: prog a\n         --foo=<x>", "not as usage", 2, 10, "warning")
  expect_problem("Tool\n- item\n\nUsage: prog a", "read as the description of an option", 2, 1, "warning")
})

test_that("elements with the same name in the result are reported", {
  expect_problem("Usage: prog file <file>", "'file' and '<file>' have the same name", 1, 18, "warning")
})

test_that("the position is shown", {
  out <- capture.output(check_docopt("Usage:\n\tprog [a"))
  expect_equal(out[1], "1 error")
  i <- grep("prog", out)
  expect_equal(out[i], "  2 | \tprog [a")
  expect_equal(out[i + 1], "      \t     ^")
})

test_that("docopt warns, and gives the same result", {
  doc <- "Usage: prog [-a <x>"
  expect_warning(opt <- docopt(doc, "-a 1"), "line 1: '\\[' is not closed", class = "docopt_syntax_warning")
  expect_true(opt$a)
  expect_equal(opt$x, "1")
  expect_warning(docopt(doc, "1"), "will be an error in a future version")
  # nothing is printed
  expect_equal(capture.output(suppressWarnings(res <- docopt(doc, "1"))), character())
})

test_that("docopt does not mention warnings", {
  expect_silent(docopt("Usage: prog -p PATHS", "-p x"))
})

test_that("strings that can not be parsed remain an error", {
  expect_error(docopt("Usage: prog a]", "a"), "line 1: ']' is not opened", class = "docopt_syntax_error")
  expect_error(docopt("no", "a"), "not found", class = "docopt_syntax_error")
  expect_error(docopt("Usage:", "a"), "no text after", class = "docopt_syntax_error")
  expect_error(docopt(NULL, "a"), "`doc` must be a character")
})

test_that("a warning with many errors is short", {
  doc <- "Usage:\n  prog [a\n  prog [b\n  prog [c\n  prog [d"
  expect_warning(docopt(doc, "a"), "There are 4 errors.*will be an error in a future version")
  w <- tryCatch(docopt(doc, "a"), warning = identity)
  expect_equal(nrow(w$problems), 4)
  expect_false(grepl("line 5", conditionMessage(w)))
})
