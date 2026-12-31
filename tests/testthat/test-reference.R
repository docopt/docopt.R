# agreement with the reference implementation, docopt.py

# without showing the usage
quietly_docopt <- function(...){
  suppressMessages(docopt(...))
}

test_that("[options] can precede a command and a required option (#48)", {
  doc <- "
My Program

Usage:
  progname [options] doit --reqarg <arg1>

Options:
  --opt1 <val>
"
  opt <- docopt(doc, c("doit", "--reqarg", "arg1val"), strict = TRUE)
  expect_true(opt$doit)
  expect_true(opt[["--reqarg"]])
  expect_equal(opt[["<arg1>"]], "arg1val")
  expect_null(opt[["--opt1"]])

  opt <- docopt(doc, "--opt1=a doit --reqarg b", strict = TRUE)
  expect_equal(opt[["--opt1"]], "a")
  expect_equal(opt[["<arg1>"]], "b")
})

test_that("[options] does not change the value of a missing option (#21)", {
  described <- "Options:\n  --foo=X  some description\n  --bar=X  other description\n"
  usage <- c("[(--foo=X --bar=X)]", "[options] [(--foo=X --bar=X)]")
  for (u in usage){
    for (options in c("", described)){
      opt <- docopt(paste0("Usage:\n  prog ", u, "\n\n", options), "", strict = TRUE)
      expect_equal(names(opt), c("--foo", "--bar"))
      expect_null(opt[["--foo"]])
      expect_null(opt[["--bar"]])
    }
  }
})

test_that("[options] does not break required combinations (#22)", {
  doc <- "Usage:\n  prog [options] [(--foo=X --bar=Y)]\n"
  expect_error(quietly_docopt(doc, "--foo=bar", strict = TRUE), "Missing option: '--bar'")

  opt <- docopt(doc, "--foo=bar --bar=foo", strict = TRUE)
  expect_equal(opt[["--foo"]], "bar")
  expect_equal(opt[["--bar"]], "foo")
})

test_that("[options] contains the options that are not in the usage", {
  doc <- "Usage: prog [options] [-a]\n\nOptions:\n  -a --all   All.\n  -b --both  Both.\n"
  opt <- docopt(doc, "-b -a")
  expect_true(opt$all)
  expect_true(opt$both)
  expect_error(quietly_docopt(doc, "-a -a"), "'--all' can not be repeated")
})

test_that("an option that is described twice is not counted", {
  doc <- "Usage: prog [options]\n\nOptions:\n  -a  one\n  -a  two\n"
  expect_warning(opt <- docopt(doc, ""), "described twice")
  expect_identical(opt$a, FALSE)
})

test_that("repeated commands are counted", {
  expect_identical(docopt("Usage: prog go...", "go go go")$go, 3L)
  expect_identical(docopt("Usage: prog go...", "go")$go, 1L)
  expect_identical(docopt("Usage: prog [go go]", "")$go, 0L)
  expect_identical(docopt("Usage: prog [go go]", "go go")$go, 2L)
  expect_error(quietly_docopt("Usage: prog [go go]", "go go go"), "Unexpected argument 'go'")
})

test_that("a command that is not repeated is TRUE or FALSE", {
  doc <- "Usage:\n  prog add <x>\n  prog rm <x>...\n"
  opt <- docopt(doc, "add a")
  expect_identical(opt$add, TRUE)
  expect_identical(opt$rm, FALSE)
})

test_that("commands are counted once when there are alternatives", {
  opt <- docopt("Usage: prog go (go a | go b | go go c)", "go go b")
  expect_identical(opt$go, 2L)
  expect_true(opt$b)
})

test_that("repeated options are counted", {
  options <- "\n\nOptions:\n  -v --verbose  Verbose.\n"
  for (usage in c("[-v...]", "[options] [-v...]")){
    doc <- paste0("Usage: prog ", usage, options)
    expect_identical(docopt(doc, "")$verbose, 0L)
    expect_identical(docopt(doc, "-vv --verbose")$verbose, 3L)
  }
  expect_identical(docopt("Usage: prog [--ver --ver]", "--ver --ver")$ver, 2L)
})

test_that("___ in a value is preserved", {
  doc <- "Usage: prog [--out=<file>] <name>"
  expect_equal(docopt(doc, "foo___bar")$name, "foo___bar")
  expect_equal(docopt(doc, "'foo___bar baz'")$name, "foo___bar baz")

  opt <- docopt(doc, "--out='a b___c' \"d e___f\"")
  expect_equal(opt$out, "a b___c")
  expect_equal(opt$name, "d e___f")
})

test_that("the full program name is compared", {
  doc <- "Usage:\n  my-prog add <x>\n  my-other rm\n"
  expect_equal(names(docopt(doc, "add a", strict = TRUE)), c("add", "<x>"))

  # options are not a usage line
  doc <- "Usage:\n  ./prog add <x>\n  ./prog rm\n\nOptions:\n  -q --quiet  Print less.\n"
  opt <- docopt(doc, "rm", strict = TRUE)
  expect_setequal(names(opt), c("--quiet", "add", "<x>", "rm"))
  expect_true(opt$rm)
  expect_error(quietly_docopt(doc, "Print less."), "Unknown command 'Print'")
})
