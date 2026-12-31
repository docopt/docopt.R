test_that("usage lines can be continued (#29)", {
  doc <- "Usage: example.r [-a <ABCEDARIAN>] [-b <BOTHER>] \
 [-O <OOOPS>]
-a ABCEDARIAN               just an example. [default: abcde]
-b BOTHER                   just an example. [default: bother]
-O OOOPS                    just an example. [default: ooops]
"
  opt <- docopt(doc, "-O nofooz")
  expect_equal(opt$O, "nofooz")
  expect_equal(opt$a, "abcde")
})

test_that("a deeper line continues the usage", {
  doc <- "Usage:
  prog ship <name>
       move <x>
       [--fast]
  prog mine

Options:
  --fast  Fast.
"
  opt <- docopt(doc, "ship a move 1 --fast")
  expect_equal(opt$x, "1")
  expect_true(opt$fast)
  expect_true(docopt(doc, "mine")$mine)
})

test_that("a backslash continues the usage", {
  doc <- "Usage:\n  prog <x> \\\n  --foo=<f>\n\nOptions:\n  --bar  Bar."
  opt <- docopt(doc, "a --foo=1", strict = TRUE)
  expect_equal(opt[["--foo"]], "1")
  expect_setequal(names(opt), c("<x>", "--foo", "--bar"))
})

test_that("other lines are not part of the usage", {
  docs <- c(
    "Usage: prog <file>\n  <file>  The file.",
    "Usage: prog <file>\n            Options:\n  -a  All.",
    "Usage: prog <file>\n\n             [not usage]",
    "Usage:\n  prog <file>\n  Some text."
  )
  for (doc in docs){
    expect_equal(docopt(doc, "x")$file, "x")
  }
})

test_that("ANSI codes are ignored, but shown in the help text (#47)", {
  doc <- "
\033[1;4mTest ANSI in R scripts using docopt.\033[0m
\033[1m
Usage:
\033[0m
test.R [--par=PAR]
test.R -h | --help
\033[1m
Options:
\033[0m
--par=PAR    The parameter.
-h --help    Show help.
"
  expect_silent(opt <- docopt(doc, "--par=3"))
  expect_equal(opt$par, "3")
  local_mocked_bindings(exit_script = function(shown) stop("exit"))
  out <- capture.output(try(docopt(doc, "--help"), silent = TRUE))
  expect_true("\033[1m" %in% out)
})

test_that("the description can start on the next line", {
  doc <- "Usage: prog [options]\n\nOptions:\n  --foo\n      Enable foo.\n  --bar=<x>\n      Bar [default: 2]."
  opt <- docopt(doc, "--foo")
  expect_true(opt$foo)
  expect_equal(opt$bar, "2")
})

test_that("doc can be a vector of lines", {
  expect_equal(docopt(c("Usage:", "  prog <x>"), "a")$x, "a")
})
