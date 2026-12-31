doc <- "Usage:
  prog ship <name> [--speed=<kn>]
  prog mine (set|remove) <x>

Options:
  --speed=<kn>  Speed [default: 10].
  -n <num>      Number of mines.
"

# docopt prints the help text before it stops
docopt_error <- function(args, spec = doc){
  msg <- NULL
  capture.output(
    msg <- tryCatch(
      {
        docopt(spec, args)
        NULL
      },
      error = conditionMessage
    )
  )
  msg
}

test_that("an argument that is left over is reported (#49)", {
  expect_match(docopt_error("ship x y"), "Unknown arguments: .y.$")

  doc49 <- "
  run_script.R
  Usage:
    script [-x=<x> -y=<y> -z]
  Options:
    -x= --x_arg=<x> x argument
    -y= --y_arg=<y> y argument
    -z  --z_arg z argument
  "
  expect_match(docopt_error("-x -y pie", doc49), "Unknown arguments: .pie.$")
})

test_that("only the unknown option is reported", {
  expect_match(docopt_error("ship x --sped=3"), "Unknown arguments: .--sped.$")
  expect_match(docopt_error("ship --sped=3"), "Unknown arguments: .--sped.$")
  expect_match(docopt_error("-q"), "Unknown arguments: .-q.$")
})

test_that("known arguments are not reported as unknown", {
  # <name> is missing, 'ship' is correct
  expect_match(docopt_error("ship"), "do not match the usage: .ship.$")
  expect_match(docopt_error("shpi x"), "do not match the usage: .shpi., .x.$")
  expect_match(docopt_error("ship --speed=3"), "do not match the usage: .ship., .--speed.$")
})

test_that("missing arguments are reported", {
  expect_equal(docopt_error(""), "Missing argument(s)")
})

test_that("messages about options are readable", {
  expect_equal(docopt_error("mine set 1 -n"), "-n requires argument")

  twice <- "Usage: prog [options]\n\nOptions:\n  -a  one\n  -a  two\n"
  expect_equal(docopt_error("-a", twice), "-a is specified ambiguously 2 times")
})

test_that("print does not show NULL", {
  opt <- docopt(doc, "ship x")
  out <- capture.output(res <- withVisible(print(opt)))
  expect_false("NULL" %in% out)
  expect_match(out, "\\$ <name> *: chr \"x\"", all = FALSE)
  expect_identical(res$value, opt)
  expect_false(res$visible)
})
