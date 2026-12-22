# Review probe: behaviour of a class_list-parent S7 result (the classes of probe-class-list.R).
# Object: a SYNTHETIC list with the result's 10 field names, not a real jigsawR result.
# Run outside the package with a library that has S7, testthat, waldo and bench (e.g. the project's renv library):
#   Rscript --vanilla review-probe-behaviour.R [output-dir]
# Writes obj.rds and list.rds to output-dir (default: tempdir()); review-probe-fresh-read.R reads obj.rds.
# Numbers quoted in docs/s7-classes-plan.md: Linux, R 4.6.1, S7 1.0.1, testthat 3.3.2, bench 1.1.4.
library(S7)
output_dir <- commandArgs(trailingOnly = TRUE)[1]
if (is.na(output_dir)) output_dir <- tempdir()
cat("R:", R.version.string, "| S7:", format(packageVersion("S7")), "| testthat:",
    format(packageVersion("testthat")), "| waldo:", format(packageVersion("waldo")), "\n\n")

show <- function(label, expr) {
  value <- tryCatch(expr, error = function(e) paste0("ERROR [", class(e)[1], "]: ", conditionMessage(e)),
                    warning = function(w) paste0("WARNING: ", conditionMessage(w)))
  cat(sprintf("%-58s %s\n", label, paste(format(value), collapse = " | ")))
}
# testthat edition 3 inside a function, so the edition is reset when the function returns
expect_equal_ed3 <- function(...) { testthat::local_edition(3); testthat::expect_equal(...); "pass" }

# Synthetic result with the 10 field names of a rectangular result at offset 0
set.seed(1)
make_piece <- function(i) list(id = i, path = paste(rep("C 1 2 3 4 5 6", 40), collapse = " "),
  parsed_segments = replicate(20, list(type = "C", coordinates = runif(6)), simplify = FALSE),
  center = c(i, i), grid_pos = c(xi = i, yi = i), type = "rectangular", fusion_group = NA,
  fused_edges = list(N = FALSE, E = FALSE, S = FALSE, W = FALSE), fused_neighbor_ids = list())
svg_text <- paste(rep("<path d='M 0 0 C 1 2 3 4 5 6 Z'/>", 400), collapse = "\n")
res <- list(svg_content = svg_text, pieces = lapply(1:12, make_piece), canvas_size = c(400, 300),
  canvas_offset = c(0, 0), type = "rectangular",
  parameters = setNames(as.list(seq_len(30)), paste0("p", seq_len(30))), files = list(),
  fusion_data = NULL, svg_complete = svg_text, puzzle_structure = list(seed = 42, grid = c(3, 4)))
stopifnot(length(res) == 10)

# Same classes as probe-class-list.R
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

cat("== Q1 attributes of the object\n")
show("names(attributes(obj))", names(attributes(obj)))
show("class(obj)", class(obj))
show("class(attr(obj, '_S7_class'))", class(attr(obj, "_S7_class")))

cat("\n== Q2 mutation without validation (each step separate)\n")
show("o$canvas_size <- 1:3 : error?", { o2 <- obj; o2$canvas_size <- 1:3; paste("no error; class", class(o2)[1], "; len", length(o2$canvas_size)) })
show("  then validate(o2)", { validate(o2); "valid" })
show("o[['canvas_size']] <- 'x' : error?", { o3 <- obj; o3[["canvas_size"]] <- "x"; paste("no error; class", class(o3)[1]) })
show("  then validate(o3)", { o3 <- obj; o3[["canvas_size"]] <- "x"; validate(o3); "valid" })
show("o$pieces <- NULL : error?", { o4 <- obj; o4$pieces <- NULL; paste("no error; class", class(o4)[1], "; has pieces:", "pieces" %in% names(o4)) })
show("  then validate(o4)", { validate(o4); "valid" })
show("nested o$parameters$p1 <- 'x' (app.R pattern)", { o5 <- obj; o5$parameters$p1 <- "x"; paste("class", class(o5)[1]) })

cat("\n== Q3 operations that may keep or drop the class\n")
show("class(obj[1:2])", class(obj[1:2]))
show("  validate(obj[1:2])", { validate(obj[1:2]); "valid" })
show("class(obj[c('svg_content','pieces')])", class(obj[c("svg_content", "pieces")]))
show("class(c(obj, list(adjacency = 1)))", class(c(obj, list(adjacency = 1))))
show("class(modifyList(obj, list(canvas_size = 1)))", class(modifyList(obj, list(canvas_size = 1))))
show("  validate(modifyList(obj, list(canvas_size=1)))", { validate(modifyList(obj, list(canvas_size = 1))); "valid" })
show("class(as.list(obj))", class(as.list(obj)))
show("identical(as.list(obj), res)", identical(as.list(obj), res))
show("class(unclass(obj)); attrs", c(class(unclass(obj)), names(attributes(unclass(obj)))))
show("identical(unclass(obj), res)", identical(unclass(obj), res))
show("class(S7_data(obj))", class(S7_data(obj)))
show("identical(S7_data(obj), res)", identical(S7_data(obj), res))
show("class(lapply(obj, identity))", class(lapply(obj, identity)))
show("class(rev(obj))", class(rev(obj)))

cat("\n== Q4 default print() and str() (first 6 lines each)\n")
print_lines <- capture.output(print(obj)); cat("print(obj) lines:", length(print_lines), "\n"); cat(head(substr(print_lines, 1, 100), 6), sep = "\n")
print_lines_list <- capture.output(print(res)); cat("print(plain list) lines:", length(print_lines_list), "\n")
str_lines <- capture.output(str(obj, max.level = 1)); cat("str(obj, max.level=1) lines:", length(str_lines), "\n"); cat(head(substr(str_lines, 1, 100), 6), sep = "\n")
str_lines_list <- capture.output(str(res, max.level = 1)); cat("str(plain list, max.level=1) lines:", length(str_lines_list), "\n")

cat("\n== Q5 equality\n")
obj_b <- RectangularPuzzle(res)
show("identical(obj, obj_b) same session", identical(obj, obj_b))
show("expect_identical(obj, obj_b)", { testthat::expect_identical(obj, obj_b); "pass" })
show("expect_equal(obj, res) object vs plain list", expect_equal_ed3(obj, res))
show("expect_equal(S7_data(obj), res)", expect_equal_ed3(S7_data(obj), res))
show("all.equal(obj, res)", isTRUE(all.equal(obj, res)))

cat("\n== Q6 serialization within session\n")
rds_obj <- file.path(output_dir, "obj.rds"); rds_list <- file.path(output_dir, "list.rds")
saveRDS(obj, rds_obj); saveRDS(res, rds_list)
back <- readRDS(rds_obj)
show("file size obj vs list (bytes)", c(file.size(rds_obj), file.size(rds_list)))
show("length(serialize()) obj vs list (bytes)", c(length(serialize(obj, NULL)), length(serialize(res, NULL))))
show("identical(obj, back)", identical(obj, back))
for (attr_name in names(attributes(obj))) {
  show(paste0("  identical attr '", attr_name, "'"), identical(attr(obj, attr_name), attr(back, attr_name)))
}

cat("\n== Q7 question on naming canvas_size, under testthat edition 3\n")
named_size <- c(width = 300, height = 200)
show("expect_equal(named[1], 300) ed3", expect_equal_ed3(named_size[1], 300))
show("expect_equal(named[1], 300, tolerance = 10) ed3", expect_equal_ed3(named_size[1], 300, tolerance = 10))
show("expect_equal(named[[1]], 300) ed3", expect_equal_ed3(named_size[[1]], 300))
show("identical(named[1], 300)", identical(named_size[1], 300))
show("named[1] == 300", named_size[1] == 300)
show("paste(named) / sprintf", c(paste(named_size), sprintf("%g", named_size[1])))

cat("\n== Q8 properties-only object (option A): typeof and expect_type\n")
PropsOnly <- new_class("PropsOnly", package = "jigsawR", properties = list(svg_content = class_character))
props_obj <- PropsOnly(svg_content = "x")
show("typeof(props-only object)", typeof(props_obj))
show("expect_type(props_obj, 'list')", { testthat::expect_type(props_obj, "list"); "pass" })

cat("\n== Q9 S7 methods that run on $ / [[ / [ / $<- for this object\n")
for (generic_name in c("$", "[[", "[", "$<-", "[[<-", "[<-", "print", "str", "c", "as.list")) {
  method_found <- getS3method(generic_name, "S7_object", optional = TRUE)
  show(paste0("S3 method ", generic_name, ".S7_object exists"), !is.null(method_found))
}
cat("--- body of $.S7_object\n"); print(body(getS3method("$", "S7_object")))
cat("--- body of [.S7_object\n"); m <- getS3method("[", "S7_object", optional = TRUE); if (!is.null(m)) print(body(m))

cat("\n== Q10 legacy name of the load hook\n")
show("identical(S7::methods_register, S7::S7_on_load)", identical(S7::methods_register, S7::S7_on_load))
show("exists S7_on_unload", exists("S7_on_unload", envir = asNamespace("S7")))
cat("\n== Q11 option B with validating $<-, [[<- and [<- methods (the writes of Q2 and Q3)\n")
ValidatedPuzzle <- new_class("ValidatedPuzzle", package = "jigsawR", parent = class_list,
  validator = PuzzleResult@validator)
`$<-.jigsawR::ValidatedPuzzle` <- function(x, name, value) { x <- NextMethod(); validate(x); x }
`[[<-.jigsawR::ValidatedPuzzle` <- function(x, i, value) { x <- NextMethod(); validate(x); x }
vobj <- ValidatedPuzzle(res)
show("v$canvas_size <- 1:3", { v2 <- vobj; v2$canvas_size <- 1:3; "no error" })
show("v[['canvas_size']] <- 'x'", { v2 <- vobj; v2[["canvas_size"]] <- "x"; "no error" })
show("v$pieces <- NULL", { v2 <- vobj; v2$pieces <- NULL; "no error" })
show("modifyList(v, list(canvas_size = 1))", { modifyList(vobj, list(canvas_size = 1)); "no error" })
show("nested v$parameters$p1 <- 'x' (app.R pattern)", { v2 <- vobj; v2$parameters$p1 <- "x"; paste("ok; class", class(v2)[1], "; p1 =", v2$parameters$p1) })
show("v['canvas_size'] <- list(1:3), no [<- method", { v2 <- vobj; v2["canvas_size"] <- list(1:3); paste("no error; length", length(v2$canvas_size)) })
`[<-.jigsawR::ValidatedPuzzle` <- function(x, i, value) { x <- NextMethod(); validate(x); x }
show("v['canvas_size'] <- list(1:3), with a [<- method", { v2 <- vobj; v2["canvas_size"] <- list(1:3); "no error" })
show("names(v)[3] <- 'size'", { v2 <- vobj; names(v2)[3] <- "size"; "no error" })
show("  then validate()", { v2 <- vobj; names(v2)[3] <- "size"; validate(v2); "valid" })
assign_cost <- bench::mark(unvalidated = { o2 <- obj; o2$extra <- 1; o2 }, validated = { v2 <- vobj; v2$extra <- 1; v2 },
  check = FALSE, memory = FALSE, iterations = 2000)
print(assign_cost[, c("expression", "median", "n_itr")])
cat("\n== Q12 option A: assignment through $ with read forwarding only, then with setter forwarding\n")
PropsResult <- new_class("PropsResult", package = "jigsawR",
  properties = list(type = class_character, canvas_size = class_numeric, parameters = class_list),
  validator = function(self) if (length(self@canvas_size) != 2) "@canvas_size must be numeric of length 2")
method(`$`, PropsResult) <- function(x, name) if (name %in% prop_names(x)) prop(x, name) else NULL
method(`[[`, PropsResult) <- function(x, i, ...) if (is.character(i) && i %in% prop_names(x)) prop(x, i) else NULL
props_result <- PropsResult(type = "rectangular", canvas_size = c(400, 300), parameters = list(fusion_style = "none"))
show("reads only: p$parameters$fusion_style <- 'x'", { p2 <- props_result; p2$parameters$fusion_style <- "x"; "no error" })
show("reads only: modifyList(p, list(type = 'x'))", { modifyList(props_result, list(type = "x")); "no error" })
`$<-.jigsawR::PropsResult` <- function(x, name, value) { prop(x, name) <- value; x }
`[[<-.jigsawR::PropsResult` <- function(x, i, value) { prop(x, i) <- value; x }
show("with setters: p$parameters$fusion_style <- 'x'", { p2 <- props_result; p2$parameters$fusion_style <- "x"; paste("ok; now", p2@parameters$fusion_style) })
show("with setters: p$canvas_size <- c(1, 2, 3) (validator)", { p2 <- props_result; p2$canvas_size <- c(1, 2, 3); "no error" })
show("with setters: p[['type']] <- 1 (type check)", { p2 <- props_result; p2[["type"]] <- 1; "no error" })
show("with setters: modifyList(p, list(type = 'x'))", { modifyList(props_result, list(type = "x")); "no error" })
cat("\n== Q13 a str() method that forwards to S7_data()\n")
method(str, PuzzleResult) <- function(object, ...) str(S7_data(object), ...)
cat("str(obj, max.level=1) lines with the method:", length(capture.output(str(obj, max.level = 1))),
    "| plain list:", length(capture.output(str(res, max.level = 1))), "\n")
cat("DONE\n")
