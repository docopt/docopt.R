convert <- function(
    input,
    output = "out.csv",
    n_max = 100,
    type = c("csv", "json"),
    header = TRUE,
    verbose = FALSE
){}

suggest_docopt(convert)

# the result can be used directly
doc <- suggest_docopt(convert, name = "convert.R")
opt <- docopt(doc, "data.txt --n-max=10 --no-header")
opt$n_max
!opt$no_header

# for a script without a function
suggest_docopt(list(n_max = 100, verbose = FALSE), arguments = "input", name = "convert.R")
