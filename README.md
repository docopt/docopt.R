[![version](https://www.r-pkg.org/badges/version/docopt)](https://cran.r-project.org/package=docopt)
![downloads](https://cranlogs.r-pkg.org/badges/docopt)
[![R build status](https://github.com/docopt/docopt.R/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/docopt/docopt.R/actions/workflows/R-CMD-check.yaml)
[![status](https://tinyverse.netlify.com/badge/docopt)](https://CRAN.R-project.org/package=docopt)


# docopt

`docopt` helps you to:

- define an interface for your command-line application, and
- automatically generate a parser for it.

R package `docopt` is an implementation of [docopt](http://docopt.org) in the R programming language.
See my presentation on the [useR! 2014](http://www.slideshare.net/EdwindeJonge1/docopt-user2014) for more details.

For a short introduction in R see `vignette("docopt")`. For more information see [docopt.org](http://docopt.org)


## Installation

The easiest way to get `docopt` is to install from 
[CRAN](https://cran.r-project.org/web/packages/docopt/index.html):

```R
install.packages("docopt")
library(docopt)
```
### Development version

The latest version of `docopt` can be installed from GitHub using 
[devtools](https://github.com/r-lib/devtools):

```R
devtools::install_github("docopt/docopt.R")
```


## Usage

`docopt` uses the description of the command-line interface (i.e. help message docstring) 
to parse command-line arguments.

```R
'Naval Fate.

Usage:
  naval_fate.R ship new <name>...
  naval_fate.R ship <name> move <x> <y> [--speed=<kn>]
  naval_fate.R ship shoot <x> <y>
  naval_fate.R mine (set|remove) <x> <y> [--moored | --drifting]
  naval_fate.R (-h | --help)
  naval_fate.R --version

Options:
  -h --help     Show this screen.
  --version     Show version.
  --speed=<kn>  Speed in knots [default: 10].
  --moored      Moored (anchored) mine.
  --drifting    Drifting mine.

' -> doc

library(docopt)
arguments <- docopt(doc, version = 'Naval Fate 2.0')
print(arguments)
```

The option parser is generated based on the docstring above that is passed to `docopt` function. 
`docopt` parses the usage pattern (`"Usage: ..."`) and option descriptions 
(lines starting with dash `"-"`) and ensures that the program invocation matches the 
usage pattern; it parses options, arguments and commands based on that. 
The basic idea is that *a good help message has all necessary information in it to make a parser*.

To execute your command-line application you need to provide path to command-line executable file
(i.e. `naval_fate.R` in our case) and provide relevant command-line `arguments/options/commands`.

For example

* To print command-line application help message:

```
$ Rscript path/to/naval_fate.R --help
Naval Fate.

Usage:
  naval_fate.R ship new <name>...
  naval_fate.R ship <name> move <x> <y> [--speed=<kn>]
  naval_fate.R ship shoot <x> <y>
  naval_fate.R mine (set|remove) <x> <y> [--moored | --drifting]
  naval_fate.R (-h | --help)
  naval_fate.R --version

Options:
  -h --help     Show this screen.
  --version     Show version.
  --speed=<kn>  Speed in knots [default: 10].
  --moored      Moored (anchored) mine.
  --drifting    Drifting mine.
```

* To print command-line application version information:

```
$ Rscript path/to/naval_fate.R --version
Naval Fate 2.0
```

* `docopt` function returns a list of command-line parameters and their 
  corresponding values that can be accessed via `$` within your command-line 
  application.

```
$ Rscript path/to/naval_fate.R ship Guardian move 10 50 --speed=20
List of 23
 $ --help    : logi FALSE
 $ --version : logi FALSE
 $ --speed   : chr "20"
 $ --moored  : logi FALSE
 $ --drifting: logi FALSE
 $ ship      : logi TRUE
 $ new       : logi FALSE
 $ <name>    : chr "Guardian"
 $ move      : logi TRUE
 $ <x>       : chr "10"
 $ <y>       : chr "50"
 $ shoot     : logi FALSE
 $ mine      : logi FALSE
 $ set       : logi FALSE
 $ remove    : logi FALSE
 $ help      : logi FALSE
 $ version   : logi FALSE
 $ speed     : chr "20"
 $ moored    : logi FALSE
 $ drifting  : logi FALSE
 $ name      : chr "Guardian"
 $ x         : chr "10"
 $ y         : chr "50"
```

  The names are available with and without dashes and angle brackets: `arguments$speed` is easier to type than 
  `arguments[["--speed"]]`. Use `strict = TRUE` to get only the names of the docopt standard.

* If the arguments do not match the usage, `docopt` shows the usage on stderr and tells what is wrong.

```
$ Rscript path/to/naval_fate.R shpi new Guardian
Usage:
  naval_fate.R ship new <name>...
  naval_fate.R ship <name> move <x> <y> [--speed=<kn>]
  naval_fate.R ship shoot <x> <y>
  naval_fate.R mine (set|remove) <x> <y> [--moored | --drifting]
  naval_fate.R (-h | --help)
  naval_fate.R --version

Use --help for more information.

Error: Unknown command 'shpi'. Did you mean 'ship'?
Execution halted
```


## Writing a docopt string

`suggest_docopt` writes a first version for you, from a function or from a list of options:

```R
convert <- function(input, output = "out.csv", n_max = 100, type = c("csv", "json"), verbose = FALSE){
  # ...
}

suggest_docopt(convert)
#> Usage:
#>   convert.R [options] <input>
#>
#> Options:
#>   -h --help          Show this screen.
#>   --output=<output>  TODO describe output [default: out.csv].
#>   --n-max=<n_max>    TODO describe n_max [default: 100].
#>   --type=<type>      TODO describe type: csv or json [default: csv].
#>   --verbose          TODO describe verbose.
```

Paste the result into your script and replace each `TODO` with a description. Some things to remember:

- Use **two spaces** between an option and its description, otherwise the description is read as a value.
- An option takes a value if its description has one: `--speed=<kn>` or `-o FILE`.
- Write a default as `[default: 10]`, with a space after the colon.
- `[options]` stands for all options with a description that are not mentioned elsewhere in the usage.
- A long usage line can be continued on the next line, if that line starts with a bracket or is indented deeper than the
  name of the program.
- All values are text: use for example `as.numeric()` for numbers.

`check_docopt` tells what is wrong with a docopt string:

```R
doc <- "Usage:
  naval_fate.R ship <name> [--speed=<kn>

Options:
  --speed=<kn>  Speed in knots [default:10]."

check_docopt(doc)
#> 1 error, 1 warning
#>
#> Error, line 2: '[' is not closed.
#>   2 |   naval_fate.R ship <name> [--speed=<kn>
#>                                  ^
#> Add a ']' after '--speed=<kn>'.
#>
#> Warning, line 5: The default of '--speed' is ignored, because there is no space after 'default:'.
#>   5 |   --speed=<kn>  Speed in knots [default:10].
#>         ^
#> Write '[default: x]'.
```

`docopt` gives a warning if a docopt string has errors. This will become an error in a future version.

### Trying it without the command line

An interactive R session has no command line arguments, so supply these to try your docopt string, here the one of
Naval Fate:

```R
docopt(doc, "ship Guardian move 10 50 --speed=20")
# or as a vector, which is useful for values with spaces
docopt(doc, c("ship", "new", "Boaty McBoatface"))
```
