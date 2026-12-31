suggested_lines <- function(...){
  strsplit(suggest_docopt(...), "\n")[[1]]
}

# each suggestion must be a valid docopt string, without warnings
expect_valid <- function(doc){
  capture.output(problems <- check_docopt(doc))
  expect_equal(problems$message, character(), info = doc)
}

convert <- function(
    input,
    output = "out.csv",
    n_max = 100,
    na.rm = FALSE,
    header = TRUE,
    type = c("csv", "json", "xml"),
    date = Sys.Date(),
    label = NULL,
    ...
){}

test_that("a function is translated", {
  expect_equal(suggested_lines(convert), c(
    "Usage:",
    "  convert.R [options] <input> [<args>...]",
    "",
    "Options:",
    "  -h --help          Show this screen.",
    "  --output=<output>  TODO describe output [default: out.csv].",
    "  --n-max=<n_max>    TODO describe n_max [default: 100].",
    "  --na-rm            TODO describe na.rm.",
    "  --no-header        TODO describe header, which this option switches off.",
    "  --type=<type>      TODO describe type: csv, json or xml [default: csv].",
    "  --date=<date>      TODO describe date, in R the default is Sys.Date().",
    "  --label=<label>    TODO describe label."
  ))
})

test_that("docopt returns the defaults", {
  doc <- suggest_docopt(convert)
  expect_valid(doc)
  opt <- docopt(doc, "a.txt")
  expect_equal(opt$input, "a.txt")
  expect_equal(opt$output, "out.csv")
  expect_equal(as.numeric(opt$n_max), 100)
  expect_false(opt$na_rm)
  expect_true(!opt$no_header)
  expect_equal(opt$type, "csv")
  expect_null(opt$date)
  expect_null(opt$label)
  expect_equal(opt$args, list())

  opt <- docopt(doc, "a.txt b c --no-header --n-max=5")
  expect_false(!opt$no_header)
  expect_equal(opt$n_max, "5")
  expect_equal(opt$args, c("b", "c"))
})

test_that("constants are evaluated, other expressions are not", {
  fun <- function(low = -1, on = T, off = F, both = c(1, 2), bad = stop("evaluated")){}
  doc <- suggest_docopt(fun)
  expect_valid(doc)
  expect_match(doc, "describe low [default: -1].", fixed = TRUE)
  expect_match(doc, "--no-on ", fixed = TRUE)
  expect_match(doc, "--off ", fixed = TRUE)
  expect_match(doc, "in R the default is c(1, 2).", fixed = TRUE)
  expect_match(doc, "in R the default is stop(\"evaluated\").", fixed = TRUE)
  expect_equal(docopt(doc, "")$low, "-1")
})

test_that("defaults that docopt can not have are not used", {
  fun <- function(empty = "", space = " a", line = "a\nb", missing = NA, text = "Usage: x"){}
  doc <- suggest_docopt(fun)
  expect_valid(doc)
  expect_false(grepl("default:", doc, fixed = TRUE))
  expect_match(doc, "in R the default is \"\".", fixed = TRUE)
  opt <- docopt(doc, "")
  for (name in c("empty", "space", "line", "missing", "text")){
    expect_null(opt[[name]])
  }
})

test_that("options of one letter are short", {
  doc <- suggest_docopt(function(n = 10, v = FALSE, h = 1, x = TRUE){}, name = "f.R")
  expect_valid(doc)
  opt <- docopt(doc, "-v -n 3")
  expect_equal(opt$n, "3")
  expect_true(opt$v)
  # -h shows the help text
  expect_equal(opt$h, "1")
  expect_false(opt$no_x)
})

test_that("a list of options is translated", {
  doc <- suggest_docopt(list(n_max = 100, verbose = FALSE), arguments = c("input", "output"))
  expect_valid(doc)
  expect_match(doc, "  script.R [options] <input> <output>\n", fixed = TRUE)
  opt <- docopt(doc, "a b --verbose")
  expect_equal(opt$output, "b")
  expect_equal(opt$n_max, "100")
  expect_true(opt$verbose)

  expect_valid(suggest_docopt(list()))
  expect_error(suggest_docopt(list(1)), "must have a name")
  expect_error(suggest_docopt(1), "must be a function or a named list")
})

test_that("the name of the script is the name of the function", {
  expect_match(suggest_docopt(stats::sd), "  sd.R [options] <x>", fixed = TRUE)
  expect_match(suggest_docopt(function(x){}), "  script.R [options] <x>", fixed = TRUE)
  expect_match(suggest_docopt(stats::SSlogis), "  SSlogis.R [options] <input>", fixed = TRUE)
  expect_error(suggest_docopt(convert, name = "my script"), "`name` must be")
})

test_that("names that docopt can not separate are an error", {
  expect_error(suggest_docopt(function(a.b = 1, a_b = 2){}), "'a.b' and 'a_b' have the same name")
})

test_that("help is used for the help text", {
  expect_warning(doc <- suggest_docopt(function(x, help = FALSE){}), "'help' is left out")
  expect_valid(doc)
  doc <- suggest_docopt(function(help){})
  expect_valid(doc)
  expect_equal(docopt(doc, "topic")$help, "topic")
})

test_that("a suggestion can be printed and written to a file", {
  file <- tempfile(fileext = ".txt")
  on.exit(unlink(file))
  doc <- suggest_docopt(convert)
  expect_output(print(doc), "Usage:\n  convert.R", fixed = TRUE)
  expect_invisible(suggest_docopt(convert, file = file))
  expect_equal(paste(readLines(file), collapse = "\n"), as.character(unclass(doc)))
})

test_that("functions in R can be translated", {
  for (name in c("read.csv", "write.table", "head", "str")){
    doc <- suggest_docopt(getExportedValue("utils", name), name = "f.R")
    expect_valid(doc)
  }
})
