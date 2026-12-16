# S7 probe: a result class whose parent is class_list (the object stays the list), with a validator,
# one subclass, generic dispatch, a saveRDS() round trip, and costs.
# Object: a real result (rectangular, grid c(3, 4), size c(300, 400), seed 42).
# Run from the package root with the project's renv library (the script calls devtools::load_all()):
#   Rscript docs/s7-probes/probe-class-list.R
# Numbers quoted in docs/s7-classes-plan.md: Windows, R 4.6.1, S7 1.0.1.
# Note: the `$<-` line below also calls validate(); review-probe-behaviour.R runs the two steps separately.
options(renv.config.auto.snapshot = FALSE)
suppressMessages(devtools::load_all(quiet = TRUE))
library(S7)
res <- suppressMessages(generate_puzzle(type = "rectangular", grid = c(3, 4), size = c(300, 400), seed = 42))
PuzzleResult <- new_class("PuzzleResult", package = "jigsawR", parent = class_list,
  validator = function(self) {
    problems <- character()
    required <- c("svg_content", "pieces", "canvas_size", "type", "parameters")
    absent <- setdiff(required, names(self))
    if (length(absent)) problems <- c(problems, paste("missing fields:", paste(absent, collapse = ", ")))
    if (!is.numeric(self$canvas_size) || length(self$canvas_size) != 2) problems <- c(problems, "canvas_size must be c(width, height)")
    problems
  })
RectangularPuzzle <- new_class("RectangularPuzzle", package = "jigsawR", parent = PuzzleResult)
obj <- RectangularPuzzle(res)
show <- function(label, expr) { r <- tryCatch(expr, error = function(e) paste("ERROR:", conditionMessage(e))); cat(sprintf("%-48s %s\n", label, paste(format(r), collapse = " "))) }
show("typeof(obj)", typeof(obj))
show("is.list(obj)", is.list(obj))
show("class(obj)", class(obj))
show("identical(names(obj), names(res))", identical(names(obj), names(res)))
show("obj$svg_content == res$svg_content", identical(obj$svg_content, res$svg_content))
show("obj[['pieces']] identical", identical(obj[["pieces"]], res[["pieces"]]))
show("S7_inherits(obj, PuzzleResult)", S7_inherits(obj, PuzzleResult))
show("inherits(obj, 'list')", inherits(obj, "list"))
show("expect_type list passes", { testthat::expect_type(obj, "list"); TRUE })
show("lapply over obj works (length)", length(lapply(obj, class)))
show("obj$x <- 1 keeps class", { o2 <- obj; o2$extra <- 1; class(o2)[1] })
show("obj$canvas_size <- 1:3 then validate()", { o2 <- obj; o2$canvas_size <- 1:3; validate(o2); "no error" })
show("construct with bad canvas_size", RectangularPuzzle(modifyList(res, list(canvas_size = 1))))
show("construct with missing pieces", RectangularPuzzle(res[setdiff(names(res), "pieces")]))
f <- tempfile(fileext = ".rds"); saveRDS(obj, f); back <- readRDS(f)
show("identical(obj, readRDS(saveRDS(obj)))", identical(obj, back))
show("identical(unclass-data) after round trip", identical(unclass(obj)[names(res)], unclass(back)[names(res)]))
gen <- new_generic("describe_puzzle", "x")
method(gen, PuzzleResult) <- function(x) "generic puzzle"
method(gen, RectangularPuzzle) <- function(x) paste("rectangular with", length(x$pieces), "pieces")
show("generic dispatch on subclass", gen(obj))
# The list baseline is a subset copy of the 10 fields, not the construction of a new list.
b1 <- bench::mark(list = res[names(res)], S7 = RectangularPuzzle(res), check = FALSE, iterations = 500)
print(b1[, c("expression", "median")])
b2 <- bench::mark(list = res$svg_content, S7 = obj$svg_content, check = FALSE, iterations = 5000)
print(b2[, c("expression", "median")])
cat("DONE\n")
