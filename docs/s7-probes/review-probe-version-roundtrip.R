# Review probe: save an S7 object under one S7 version and read it under another.
# Arguments: s7_lib mode rds_in rds_out
#   s7_lib  a library that holds the S7 version to test; it is put first on .libPaths()
#   mode    "save" (define a 3-field class_list-parent object and write rds_out) or "read" (read rds_in)
# Example, saving under S7 0.2.2 and reading under S7 1.0.1:
#   Rscript --vanilla review-probe-version-roundtrip.R lib-with-S7-0.2.2 save - old.rds
#   Rscript --vanilla review-probe-version-roundtrip.R lib-with-S7-1.0.1 read old.rds -
# The 1.0.1-saved object in docs/s7-classes-plan.md was obj.rds from review-probe-behaviour.R.
# Numbers quoted in docs/s7-classes-plan.md: Linux, R 4.6.1, S7 1.0.1 and 0.2.2.
args <- commandArgs(trailingOnly = TRUE)
.libPaths(c(args[1], .libPaths()))
show <- function(label, expr) {
  value <- tryCatch(expr, error = function(e) paste0("ERROR: ", conditionMessage(e)))
  cat(sprintf("%-50s %s\n", label, paste(format(value), collapse = " | ")))
}
library(S7)
cat("S7", format(packageVersion("S7")), "| mode:", args[2], "\n")
if (args[2] == "read") {
  back <- readRDS(args[3])
  show("class", class(back))
  show("$canvas_size", back$canvas_size)
  show("validate()", { validate(back); "valid" })
  show("bad$canvas_size <- 1; validate()", { bad <- back; bad$canvas_size <- 1; validate(bad); "valid" })
  show("print first line", capture.output(print(back))[1])
} else {
  PuzzleResult <- new_class("PuzzleResult", package = "jigsawR", parent = class_list,
    validator = function(self) if (length(self$canvas_size) != 2) "canvas_size must have length 2")
  RectangularPuzzle <- new_class("RectangularPuzzle", package = "jigsawR", parent = PuzzleResult)
  obj <- RectangularPuzzle(list(svg_content = "x", canvas_size = c(400, 300), type = "rectangular"))
  show("attributes saved", names(attributes(obj)))
  saveRDS(obj, args[4]); cat("saved", args[4], "\n")
}
