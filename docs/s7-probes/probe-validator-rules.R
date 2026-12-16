# S7 probe: validator rules, comparison after saveRDS(), a class_list fallback method, and option A's `@<-`.
# Objects: SYNTHETIC lists, not real jigsawR results.
# Run with a library that has S7 and testthat (e.g. the project's renv library):
#   Rscript --vanilla probe-validator-rules.R
# Numbers quoted in docs/s7-classes-plan.md: Linux, R 4.6.1, S7 1.0.1, testthat 3.3.2.
library(S7)
cat("R:", R.version.string, "| S7:", format(packageVersion("S7")), "| testthat:", format(packageVersion("testthat")), "\n")
show <- function(label, expr) {
  value <- tryCatch(expr, error = function(e) paste0("ERROR: ", conditionMessage(e)))
  cat(sprintf("%-62s %s\n", label, paste(format(value), collapse = " | ")))
}
expect_equal_ed3 <- function(...) { testthat::local_edition(3); testthat::expect_equal(...); "pass" }

# fusion_data holds an environment, as compute_fused_edges() returns one (fused_edges_set)
fused_edges_set <- new.env(hash = TRUE, parent = emptyenv())
fused_edges_set[["1-E"]] <- TRUE
plain_result <- list(svg_content = "x", pieces = list(list(id = 1)), canvas_size = c(400, 300), type = "rectangular",
                     parameters = list(seed = 1), fusion_data = list(fused_edges = "1-E", fused_edges_set = fused_edges_set))
rds_path <- tempfile(fileext = ".rds")

cat("== V1 a plain list holding an environment, after saveRDS()/readRDS()\n")
saveRDS(plain_result, rds_path); plain_back <- readRDS(rds_path)
show("identical(plain_back, plain_result)", identical(plain_back, plain_result))
show("expect_equal(plain_back, plain_result), edition 3", expect_equal_ed3(plain_back, plain_result))

class_seen_by_parent <- character()
PuzzleResult <- new_class("PuzzleResult", package = "jigsawR", parent = class_list,
  validator = function(self) {
    class_seen_by_parent <<- c(class_seen_by_parent, S7_class(self)@name)
    if (!is.numeric(self$canvas_size) || length(self$canvas_size) != 2) "canvas_size must be numeric of length 2"
  })
RectangularPuzzle <- new_class("RectangularPuzzle", package = "jigsawR", parent = PuzzleResult,
  validator = function(self) if (!identical(self$type, "rectangular")) "$type must be \"rectangular\"")
VoronoiPuzzle <- new_class("VoronoiPuzzle", package = "jigsawR", parent = PuzzleResult)
rect_result <- RectangularPuzzle(plain_result)

cat("== V2 comparing a saved S7 result on its data\n")
saveRDS(rect_result, rds_path); rect_back <- readRDS(rds_path)
show("identical(S7_data(rect_back), plain_result)", identical(S7_data(rect_back), plain_result))
show("expect_equal(S7_data(rect_back), plain_result), edition 3", expect_equal_ed3(S7_data(rect_back), plain_result))

cat("== V3 which class the parent's validator sees\n")
class_seen_by_parent <- character(); invisible(RectangularPuzzle(plain_result))
show("at construction of a RectangularPuzzle", class_seen_by_parent)
class_seen_by_parent <- character(); validate(rect_result)
show("in validate() of a RectangularPuzzle", class_seen_by_parent)
show("RectangularPuzzle with $type 'voronoi' (subclass rule)", { RectangularPuzzle(modifyList(plain_result, list(type = "voronoi"))); "no error" })
show("rect_result$type <- 'voronoi'", { changed <- rect_result; changed$type <- "voronoi"; "no error" })
show("  then validate()", { changed <- rect_result; changed$type <- "voronoi"; validate(changed); "valid" })

cat("== V4 a method for class_list as a fallback\n")
neighbours <- new_generic("neighbours", "x")
method(neighbours, RectangularPuzzle) <- function(x) "RectangularPuzzle method"
method(neighbours, class_list) <- function(x) paste("class_list method, $type =", x$type)
show("neighbours(plain list)", neighbours(plain_result))
show("neighbours(RectangularPuzzle)", neighbours(rect_result))
show("neighbours(VoronoiPuzzle), no method of its own", neighbours(VoronoiPuzzle(modifyList(plain_result, list(type = "voronoi")))))

cat("== V5 option A: `@<-` on a properties class\n")
PropsResult <- new_class("PropsResult", package = "jigsawR",
  properties = list(type = class_character, canvas_size = class_numeric),
  validator = function(self) if (length(self@canvas_size) != 2) "@canvas_size must be numeric of length 2")
props_result <- PropsResult(type = "rectangular", canvas_size = c(400, 300))
show("props_result@canvas_size <- c(1, 2, 3)", { props_result@canvas_size <- c(1, 2, 3); "no error" })
show("props_result@type <- 1", { props_result@type <- 1; "no error" })
show("props_result@canvas_size <- c(300, 400) (swapped)", { props_result@canvas_size <- c(300, 400); "no error" })
cat("DONE\n")
