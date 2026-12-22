# Review probe: plain list vs an S3 class (constructor + validator) vs an S7 class_list subclass
# (as probe-class-list.R): behaviour, dispatch, and costs.
# Object: a SYNTHETIC 10-field list (a different one from review-probe-behaviour.R), not a real result.
# Run with a library that has S7, bench and testthat (e.g. the project's renv library):
#   Rscript --vanilla review-probe-s3-vs-s7.R
# Numbers quoted in docs/s7-classes-plan.md: Linux, R 4.6.1, S7 1.0.1, bench 1.1.4.
library(S7)
cat("R:", R.version.string, "| S7:", format(packageVersion("S7")), "| bench:", format(packageVersion("bench")), "\n")
set.seed(1)
make_piece <- function(i) list(id = i, path = "M 0 0 Z", center = c(i, i), type = "rectangular")
res <- list(svg_content = strrep("x", 50000), pieces = lapply(1:12, make_piece), canvas_size = c(400, 300),
  canvas_offset = c(0, 0), type = "rectangular", parameters = as.list(1:30), files = list(),
  fusion_data = NULL, svg_complete = strrep("x", 50000), puzzle_structure = list(seed = 42))

check_result <- function(x) {
  problems <- character()
  absent <- setdiff(c("svg_content", "pieces", "canvas_size", "type", "parameters"), names(x))
  if (length(absent)) problems <- c(problems, paste("missing fields:", paste(absent, collapse = ", ")))
  if (!is.numeric(x$canvas_size) || length(x$canvas_size) != 2) problems <- c(problems, "canvas_size must be c(width, height)")
  problems
}
# S3: constructor + validator (the new_*() / validate_*() pattern)
new_puzzle_result_s3 <- function(x, type) {
  stopifnot(is.list(x))
  structure(x, class = c(paste0("jigsawR_", type), "jigsawR_puzzle", "list"))
}
validate_puzzle_result_s3 <- function(x) {
  problems <- check_result(x)
  if (length(problems)) stop("Invalid puzzle result:\n- ", paste(problems, collapse = "\n- "), call. = FALSE)
  x
}
puzzle_result_s3 <- function(x) validate_puzzle_result_s3(new_puzzle_result_s3(x, x$type))
# S7: as probe-class-list.R
PuzzleResult <- new_class("PuzzleResult", package = "jigsawR", parent = class_list, validator = function(self) check_result(self))
RectangularPuzzle <- new_class("RectangularPuzzle", package = "jigsawR", parent = PuzzleResult)

s3_obj <- puzzle_result_s3(res)
s7_obj <- RectangularPuzzle(res)

cat("\n== C1 S3 object behaviour\n")
cat("class:", class(s3_obj), "| typeof:", typeof(s3_obj), "| is.list:", is.list(s3_obj), "\n")
cat("S3 bad construction: ", tryCatch({ puzzle_result_s3(modifyList(res, list(canvas_size = 1))); "no error" }, error = conditionMessage), "\n")
cat("class(s3_obj[1:2]):", class(s3_obj[1:2]), "\n")
s3_rds <- tempfile(fileext = ".rds"); saveRDS(s3_obj, s3_rds)
cat("identical(s3_obj, readRDS):", identical(s3_obj, readRDS(s3_rds)), "\n")
describe_s3 <- function(x) UseMethod("describe_s3")
describe_s3.jigsawR_puzzle <- function(x) "generic puzzle"
describe_s3.jigsawR_rectangular <- function(x) "rectangular"
cat("S3 dispatch to subclass:", describe_s3(s3_obj), "\n")
describe_s3_nodefault <- function(x) UseMethod("describe_s3_nodefault")
describe_s3_nodefault.jigsawR_rectangular <- function(x) "rect"
voronoi_s3 <- new_puzzle_result_s3(modifyList(res, list(type = "voronoi")), "voronoi")
cat("S3 missing method:", tryCatch(describe_s3_nodefault(voronoi_s3), error = conditionMessage), "\n")
describe_s7 <- new_generic("describe_s7", "x")
method(describe_s7, RectangularPuzzle) <- function(x) "rect"
VoronoiPuzzle <- new_class("VoronoiPuzzle", package = "jigsawR", parent = PuzzleResult)
cat("S7 missing method:", tryCatch(describe_s7(VoronoiPuzzle(modifyList(res, list(type = "voronoi")))), error = conditionMessage), "\n")
cat("S7 generic on a plain list:", tryCatch(describe_s7(res), error = conditionMessage), "\n")

cat("\n== C2 costs (bench::mark medians)\n")
b_construct <- bench::mark(plain_copy = res[names(res)], s3 = puzzle_result_s3(res), s7 = RectangularPuzzle(res),
  check = FALSE, memory = FALSE, iterations = 2000)
print(b_construct[, c("expression", "median", "n_itr", "n_gc")])
b_dollar <- bench::mark(plain = res$svg_content, s3 = s3_obj$svg_content, s7 = s7_obj$svg_content,
  check = FALSE, memory = FALSE, iterations = 20000)
print(b_dollar[, c("expression", "median", "n_itr")])
b_dbl <- bench::mark(plain = res[["pieces"]], s3 = s3_obj[["pieces"]], s7 = s7_obj[["pieces"]],
  check = FALSE, memory = FALSE, iterations = 20000)
print(b_dbl[, c("expression", "median", "n_itr")])
# Reads per generate_puzzle() call matter more than the cost of one read: 1000 reads
b_thousand <- bench::mark(plain = for (i in 1:1000) res$pieces, s7 = for (i in 1:1000) s7_obj$pieces,
  check = FALSE, memory = FALSE, iterations = 50)
print(b_thousand[, c("expression", "median")])

cat("\n== C3 S3 with validating $<- and [[<- methods\n")
one_line <- function(e) gsub("\n", " ", conditionMessage(e))
`$<-.jigsawR_puzzle` <- function(x, name, value) validate_puzzle_result_s3(NextMethod())
`[[<-.jigsawR_puzzle` <- function(x, i, value) validate_puzzle_result_s3(NextMethod())
cat("S3 s$canvas_size <- 1:3:", tryCatch({ s2 <- s3_obj; s2$canvas_size <- 1:3; "no error" }, error = one_line), "\n")
cat("S3 s[['canvas_size']] <- 'x':", tryCatch({ s2 <- s3_obj; s2[["canvas_size"]] <- "x"; "no error" }, error = one_line), "\n")
cat("S3 s$pieces <- NULL:", tryCatch({ s2 <- s3_obj; s2$pieces <- NULL; "no error" }, error = one_line), "\n")
cat("S3 modifyList(s, list(canvas_size = 1)):", tryCatch({ modifyList(s3_obj, list(canvas_size = 1)); "no error" }, error = one_line), "\n")
cat("S3 nested s$parameters[[1]] <- 'x':", tryCatch({ s2 <- s3_obj; s2$parameters[[1]] <- "x"; paste("ok; class", class(s2)[1]) }, error = one_line), "\n")

cat("\n== C4 user-visible changes that S3 shares with S7\n")
expect_ed3 <- function(f, ...) { testthat::local_edition(3); f(...); "pass" }
cat("class(S3 object):", class(s3_obj), "\n")
cat("expect_equal(S3 object, plain list):", tryCatch(expect_ed3(testthat::expect_equal, s3_obj, res), error = function(e) "fails"), "\n")
cat("expect_equal(unclass(S3 object), plain list):", tryCatch(expect_ed3(testthat::expect_equal, unclass(s3_obj), res), error = function(e) "fails"), "\n")
cat("expect_type(S3 object, 'list'):", tryCatch({ testthat::expect_type(s3_obj, "list"); "pass" }, error = function(e) "fails"), "\n")
cat("DONE\n")
