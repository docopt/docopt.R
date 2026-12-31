doc <- "Usage:
  prog ship <name> [--speed=<kn>]
  prog mine (set|remove) <x>

Options:
  --speed=<kn>  Speed [default: 10].
  -n <num>      Number of mines.
"

# the message of the error, without showing the usage
usage_message <- function(args, spec = doc){
  tryCatch(
    {
      suppressMessages(docopt(spec, args))
      NULL
    },
    docopt_usage_error = conditionMessage
  )
}

test_that("an argument that is left over is reported (#49)", {
  expect_equal(usage_message("ship x y"), "Unexpected argument 'y'.")
  expect_equal(usage_message("ship x y z"), "Unexpected arguments 'y' and 'z'.")

  doc49 <- "
  run_script.R
  Usage:
    script [-x=<x> -y=<y> -z]
  Options:
    -x= --x_arg=<x> x argument
    -y= --y_arg=<y> y argument
    -z  --z_arg z argument
  "
  expect_equal(usage_message("-x -y pie", doc49), "Unexpected argument 'pie'.")
})

test_that("only the unknown option is reported", {
  expect_equal(usage_message("ship x --sped=3"), "Unknown option '--sped'. Did you mean '--speed'?")
  expect_equal(usage_message("ship --sped=3"), "Unknown option '--sped'. Did you mean '--speed'?")
  expect_equal(usage_message("-q"), "Unknown option '-q'.")
  expect_equal(usage_message("-q --other"), "Unknown options '-q' and '--other'.")
})

test_that("an option that is not allowed is reported", {
  expect_equal(usage_message("mine set 1 --speed=3"), "Option '--speed' can not be used here.")
  twice <- "Usage: prog [options]\n\nOptions:\n  -a --all  All.\n"
  expect_equal(usage_message("-a --all", twice), "Option '--all' can not be repeated that many times.")
})

test_that("an unknown command is reported", {
  expect_equal(usage_message("shpi x"), "Unknown command 'shpi'. Did you mean 'ship'?")
  expect_equal(usage_message("mine st 1"), "Unknown command 'st'. Did you mean 'set'?")
  expect_equal(usage_message("sail x"), "Unknown command 'sail'. Expected 'ship' or 'mine'.")
  expect_equal(usage_message("instal", "Usage: prog install"), "Unknown command 'instal'. Did you mean 'install'?")
  many <- "Usage: prog (a|b|c|d|e) <x>"
  expect_equal(usage_message("zz", many), "Unknown command 'zz'.")
})

test_that("a command that exists is not a typing error", {
  expect_equal(usage_message("set", "Usage:\n  prog get\n  prog set <x>"), "Missing argument: '<x>'.")
})

test_that("missing arguments are reported (#24)", {
  expect_equal(usage_message(""), "Missing command: 'ship' or 'mine'.")
  expect_equal(usage_message("ship"), "Missing argument: '<name>'.")
  expect_equal(usage_message("ship --speed=3"), "Missing argument: '<name>'.")
  expect_equal(usage_message("", "Usage: prog [-a] <file>"), "Missing argument: '<file>'.")
  # --help is not what is missing
  expect_equal(usage_message("", "Usage:\n  prog <file>\n  prog --help"), "Missing argument: '<file>'.")
  expect_equal(usage_message("a", "Usage: prog --foo=<x> <y>"), "Missing option: '--foo'.")
  expect_equal(usage_message("--foo=1", "Usage: prog [(--foo=X --bar=Y)]"), "Missing option: '--bar'.")
  # the line that uses most of the arguments
  expect_equal(usage_message("ship", "Usage:\n  prog [options]\n  prog ship <x>"), "Missing argument: '<x>'.")
})

test_that("values of options are checked", {
  expect_equal(usage_message("mine set 1 -n"), "Option '-n' needs a value.")
  expect_equal(usage_message("ship x --speed"), "Option '--speed' needs a value.")
  flag <- "Usage: prog [--version | --verbose]"
  expect_equal(usage_message("--version=1", flag), "Option '--version' does not have a value.")
  expect_equal(usage_message("--ver", flag), "Option '--ver' is not complete: it can be '--version' or '--verbose'.")
})

test_that("an option that is described twice can not be used", {
  twice <- "Usage: prog [options]\n\nOptions:\n  -a  one\n  -a  two\n"
  expect_warning(msg <- usage_message("-a", twice), "described twice")
  expect_equal(msg, "Option '-a' is described 2 times.")
})

test_that("the usage is shown as a message, and nothing is printed (#16)", {
  shown <- NULL
  out <- capture.output(
    err <- tryCatch(
      withCallingHandlers(docopt(doc, "foo"), message = function(m){
        shown <<- c(shown, conditionMessage(m))
        invokeRestart("muffleMessage")
      }),
      error = identity
    )
  )
  usage <- "Usage:\n  prog ship <name> [--speed=<kn>]\n  prog mine (set|remove) <x>"
  expect_equal(out, character())
  expect_s3_class(err, "docopt_usage_error")
  expect_equal(err$usage, usage)
  expect_equal(paste(shown, collapse = ""), paste0(usage, "\n\nUse --help for more information.\n\n"))
  # without --help
  expect_message(try(docopt(doc, "foo", help = FALSE), silent = TRUE), "<x>\n\n$")
})

test_that("only the usage lines are shown", {
  spec <- "A tool. Usage: prog a\n              [<b>]\nOptions:\n  -a  All."
  err <- tryCatch(suppressMessages(docopt(spec, "x")), error = identity)
  expect_equal(err$usage, "Usage: prog a\n              [<b>]")
})

test_that("--help and --version are printed", {
  local_mocked_bindings(exit_script = function(shown) stop("exit: ", shown))
  help_doc <- paste0("My tool.\n\n", doc)
  expect_output(expect_error(docopt(help_doc, "--help"), "exit: the help text"), "My tool.*Number of mines")
  expect_output(expect_error(docopt(help_doc, "-h"), "exit: the help text"), "My tool")
  expect_equal(
    capture.output(expect_error(docopt(doc, "--version", version = "tool 1.0"), "exit: the version")),
    "tool 1.0"
  )
})

test_that("print does not show NULL", {
  opt <- docopt(doc, "ship x")
  out <- capture.output(res <- withVisible(print(opt)))
  expect_false("NULL" %in% out)
  expect_match(out, "\\$ <name> *: chr \"x\"", all = FALSE)
  expect_identical(res$value, opt)
  expect_false(res$visible)
})
