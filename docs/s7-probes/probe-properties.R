# S7 probe: a properties-only result class, `$`/`[[` forwarding methods, a class_list parent,
# a saveRDS() round trip, and construction and read costs.
# Object: a real result (rectangular, grid c(3, 4), size c(300, 400), seed 42).
# Run from the package root with the project's renv library (the script calls devtools::load_all()):
#   Rscript docs/s7-probes/probe-properties.R
# Numbers quoted in docs/s7-classes-plan.md: Windows, R 4.6.1, S7 1.0.1, ggplot2 4.0.5.
options(renv.config.auto.snapshot = FALSE)
suppressMessages(devtools::load_all(quiet = TRUE))
library(S7)
cat("R:", R.version.string, " S7:", format(packageVersion("S7")), " ggplot2:", format(packageVersion("ggplot2")), "\n\n")
show <- function(label, expr) {
  r <- tryCatch(expr, error = function(e) paste0("ERROR [", class(e)[1], "]: ", conditionMessage(e)))
  cat(sprintf("%-55s ", label)); if (is.character(r) && length(r) == 1) cat(r, "\n") else { cat("\n"); print(r) }
}

res_list <- suppressMessages(generate_puzzle(type = "rectangular", grid = c(3, 4), size = c(300, 400), seed = 42))
cat("current result: class =", class(res_list), " fields =", paste(names(res_list), collapse = ", "), "\n\n")

# --- P1: properties-only class (untyped, as a first cut; 5 of the result's 10 fields) ---
PuzzleResult <- new_class("PuzzleResult", package = "jigsawR",
  properties = list(type = class_character, svg_content = class_character, pieces = class_list,
                    canvas_size = class_numeric, parameters = class_list),
  validator = function(self) {
    problems <- character()
    if (length(self@type) != 1) problems <- c(problems, "@type must be length 1")
    if (length(self@canvas_size) != 2) problems <- c(problems, "@canvas_size must be c(width, height)")
    problems
  })
obj <- PuzzleResult(type = "rectangular", svg_content = res_list$svg_content, pieces = res_list$pieces,
                    canvas_size = res_list$canvas_size, parameters = res_list$parameters)
cat("== P1 properties-only\n")
show("obj$svg_content (back-compat read)", substr(obj$svg_content, 1, 20))
show("obj[['pieces']]", length(obj[["pieces"]]))
show("names(obj)", names(obj))
show("length(obj)", length(obj))
show("is.list(obj)", is.list(obj))
show("obj@canvas_size", obj@canvas_size)
show("invalid construction (canvas_size length 3)", PuzzleResult(type = "x", canvas_size = c(1, 2, 3)))
show("typed property wrong type", PuzzleResult(type = 1))

# --- P2: same class + `$`/`[[` compat methods forwarding to props ---
cat("\n== P2 `$` compat shim\n")
method(`$`, PuzzleResult) <- function(x, name) {
  if (name %in% prop_names(x)) prop(x, name) else NULL
}
method(`[[`, PuzzleResult) <- function(x, i, ...) {
  if (is.character(i) && i %in% prop_names(x)) prop(x, i) else NULL
}
show("obj$svg_content via shim", substr(obj$svg_content, 1, 20))
show("obj$pieces[[1]]$id via shim", obj$pieces[[1]]$id)
show("obj[['canvas_size']] via shim", obj[["canvas_size"]])
show("obj$nonexistent via shim", obj$nonexistent)

# --- P3: class_list parent (object IS a list) ---
cat("\n== P3 class_list parent\n")
PuzzleResultL <- new_class("PuzzleResultL", package = "jigsawR", parent = class_list,
  properties = list(type = class_character))
objL <- PuzzleResultL(res_list, type = "rectangular")
show("objL$svg_content (list element)", substr(objL$svg_content, 1, 20))
show("objL$type (property via $)", objL$type)
show("objL@type", objL@type)
show("names(objL)", names(objL))

# --- P4: serialization ---
cat("\n== P4 serialization\n")
f <- tempfile(fileext = ".rds"); saveRDS(obj, f); back <- readRDS(f)
show("identical(obj, readRDS(saveRDS(obj)))", identical(obj, back))
show("identical props after round trip", identical(props(obj), props(back)))

# --- P5: cost (bench::mark medians; iterations as given) ---
cat("\n== P5 cost (bench::mark medians)\n")
b1 <- bench::mark(
  list = list(type = "rectangular", svg_content = res_list$svg_content, pieces = res_list$pieces, canvas_size = res_list$canvas_size, parameters = res_list$parameters),
  S7 = PuzzleResult(type = "rectangular", svg_content = res_list$svg_content, pieces = res_list$pieces, canvas_size = res_list$canvas_size, parameters = res_list$parameters),
  check = FALSE, iterations = 500)
print(b1[, c("expression", "median", "mem_alloc")])
b2 <- bench::mark(list_dollar = res_list$svg_content, S7_at = obj@svg_content, S7_shim_dollar = obj$svg_content, check = FALSE, iterations = 5000)
print(b2[, c("expression", "median")])
b3 <- bench::mark(generate = suppressMessages(generate_puzzle(type = "rectangular", grid = c(3, 4), size = c(300, 400), seed = 42)), iterations = 20)
print(b3[, c("expression", "median")])

# --- P6: print / format method ---
cat("\n== P6 print method\n")
method(print, PuzzleResult) <- function(x, ...) { cat(sprintf("<jigsawR puzzle> %s, %d pieces, %g x %g\n", x@type, length(x@pieces), x@canvas_size[1], x@canvas_size[2])); invisible(x) }
print(obj)

# --- P7: S7 1.0 package hooks exist ---
cat("\n== P7 S7_on_build exists:", exists("S7_on_build", envir = asNamespace("S7")), "\n")
cat("== P7 methods_register exists:", exists("methods_register", envir = asNamespace("S7")), "\n")
cat("\nDONE\n")
