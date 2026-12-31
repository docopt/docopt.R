# docopt 0.8.0

- added function `check_docopt()`, which tells what is wrong with a docopt string, at which position, and how it can be
repaired
- added function `suggest_docopt()`, which writes a first version of a docopt string from a function or a list of options
- `docopt()` gives a warning if the docopt string is not valid, for example if a bracket is not closed. It used to
continue with a wrong interpretation. **The warning will become an error in a future version**. The result is the same as before
- better messages if the arguments do not match the usage: they name the unknown option or command, with a suggestion for
typing errors, or the argument that is missing, thanks to @karoliskoncevicius and @zkamvar (issues #16 and #24)
- **after an error `docopt()` shows only the usage, on stderr**, and not the whole help text on stdout. `--help` still shows
the help text on stdout
- added a vignette that introduces docopt: `vignette("docopt")`
- improved the documentation: how to write and try a docopt string, thanks to @dselivanov (issue #38), and `--version`
instead of `-v`
- errors have the class `docopt_usage_error` or `docopt_syntax_error`, and the warning `docopt_syntax_warning`
- `--version` ends with a newline
- usage lines can be continued on the next line, thanks to @shabbybanks (issue #29)
- the docopt string can contain ANSI codes for formatting, thanks to @madsheilskov (issue #47)
- the description of an option can start on the line below the option. It was read as a value of the option
- `doc` can be a vector of lines. It used to ignore all but the first element
- `[options]` no longer includes options that are mentioned elsewhere in the usage. It can now precede commands
and required options, thanks to @mmuurr (issues #48, #22 and #21). An option that is mentioned in only
one of the usage lines is not accepted anymore by `[options]` in another line, as in docopt.py
- repeated commands are counted: `prog go...` with `go go` gives 2 instead of `TRUE`
- a repeated option that is missing is always 0, also when it is described under `Options:`
- `___` in a value is no longer changed into a space
- usage lines are recognized with the full program name, so `my-prog` and `my-other` are different programs

# docopt 0.7.3

- fixed the error for arguments that do not match the usage, which was `'short' is not a valid field...`,
thanks to @tanho63 (issue #49)
- arguments that are correct are no longer reported as unknown when another argument is missing
- fixed missing spaces in error messages
- printing the result no longer ends with `NULL`

# docopt 0.7.2

- fixed cut off of help statement, thanks to @eddelbuettel

# docopt 0.7.1

- fixed a debugging statement, thanks to @eddelbuettel

# docopt 0.7.0

- activated tests
- Implemented arguments and options with spaces (quoted) thanks to @ajmazurie and
@lorenzwalthert
- options with hyphens in the name are changed into snake_case, thanks to @t-kalinowski

# docopt 0.6.2

- improved README.md thanks to @andreysmelter
- improved error message (showing options) issue #24

# docopt 0.6.1

- changed methods dependency to import (issue #35, thanks to @eddelbuettel). Should
have be done earlier, but did work with R version <= 3.3

# docopt 0.6

- removed stringr dependency

# docopt 0.4.5

- Fixed single argument which embed a space (issue #11, thanks to @malcook)

# docopt 0.4.4

- Fixed arguments which embed a space (issue #11, thanks to @jennybc)
- Added `print` method for docopt (issue @12, thanks to @eddelbuettel)

# docopt 0.4.3.1

- Fixed stringr dependency thanks to (@eddelbuettel)

# docopt 0.4

- Fixed repeating options (issue #8, thanks to @cboettig)
- Fixed parsing after double `--` (thanks to @ljos)
- Fixed printing multiple usage statements (issue #7, thanks to @rgrannell1)

# docopt 0.3

- Breaking change! By default stripped names (no dashes and angles) are added to the return list
- added support for quoted strings as arguments (thanks to @aniketschneider/issue #4)
- added extra `"\n"` to `--help` output (thanks to @eddelbuettel)
- added `strip_names` to docopt (suggestion of @eddelbuettel)
- changed `Imports: methods` into `Depends: methods` (thanks to @pschulam)
