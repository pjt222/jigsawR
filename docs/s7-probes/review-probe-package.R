# Review probe: S7 1.0 package hooks and saved objects, in a throwaway package "s7probe".
# The script writes three versions of the package to tempdir(), installs each into its own library,
# and runs every check in a fresh R session:
#   1. 0.0.1 with only .onLoad(): what method(print, ...) <- leaves in the namespace.
#   2. 0.0.1 with S7_on_load(), S7_on_unload() and S7_on_build(): namespace, saveRDS() round trip, sizes.
#   3. A session without s7probe reads the saved object and validates it.
#   4. 0.0.2 adds a validator rule and a str() method; the object saved by 0.0.1 is read and validated.
# Run with a library that has S7 >= 1.0.0 (e.g. the project's renv library):
#   Rscript --vanilla review-probe-package.R
# Numbers quoted in docs/s7-classes-plan.md: Linux, R 4.6.1, S7 1.0.1.
stopifnot(packageVersion("S7") >= "1.0.0")
work_dir <- tempfile("s7probe-")
dir.create(work_dir)
base_lib_paths <- .libPaths()
r_binary <- file.path(R.home("bin"), "R")
rscript_binary <- file.path(R.home("bin"), "Rscript")

zzz_load_only <- ".onLoad <- function(...) S7::S7_on_load()"
zzz_all_hooks <- c(".onLoad <- function(...) S7::S7_on_load()",
                   ".onUnload <- function(...) S7::S7_on_unload()",
                   "S7::S7_on_build()")
classes_v1 <- c(
  'PuzzleResult <- new_class("PuzzleResult", package = "s7probe", parent = class_list,',
  '  validator = function(self) if (length(self$canvas_size) != 2) "canvas_size must have length 2")',
  'RectangularPuzzle <- new_class("RectangularPuzzle", package = "s7probe", parent = PuzzleResult)',
  'method(print, PuzzleResult) <- function(x, ...) { cat("<puzzle v1 print method>\\n"); invisible(x) }',
  'make_obj <- function() RectangularPuzzle(list(svg_content = "x", canvas_size = c(400, 300), type = "rectangular"))')
classes_v2 <- c(
  'PuzzleResult <- new_class("PuzzleResult", package = "s7probe", parent = class_list,',
  '  validator = function(self) {',
  '    problems <- character()',
  '    if (length(self$canvas_size) != 2) problems <- c(problems, "canvas_size must have length 2")',
  '    if (is.null(self$adjacency)) problems <- c(problems, "v2 rule: adjacency is required")',
  '    problems',
  '  })',
  'RectangularPuzzle <- new_class("RectangularPuzzle", package = "s7probe", parent = PuzzleResult)',
  'method(print, PuzzleResult) <- function(x, ...) { cat("<puzzle v2 print method>\\n"); invisible(x) }',
  'method(str, PuzzleResult) <- function(object, ...) str(S7::S7_data(object), ...)',
  'make_obj <- function() RectangularPuzzle(list(svg_content = "x", canvas_size = c(400, 300), type = "rectangular", adjacency = 1))')

# Write the package source and install it into its own library; returns the library path.
install_probe_package <- function(label, version, zzz_lines, class_lines) {
  source_dir <- file.path(work_dir, paste0("src_", label), "s7probe")
  dir.create(file.path(source_dir, "R"), recursive = TRUE)
  writeLines(c("Package: s7probe", "Title: Probe", paste("Version:", version), "Description: Probe package.",
               "License: MIT", 'Authors@R: person("A", "B", role = c("aut", "cre"), email = "probe@example.org")',
               "Imports: S7", "Encoding: UTF-8"), file.path(source_dir, "DESCRIPTION"))
  writeLines(c("import(S7)", "export(PuzzleResult, RectangularPuzzle, make_obj)"), file.path(source_dir, "NAMESPACE"))
  writeLines(class_lines, file.path(source_dir, "R", "a_class.R"))  # collated before zzz.R
  writeLines(zzz_lines, file.path(source_dir, "R", "zzz.R"))
  library_dir <- file.path(work_dir, paste0("lib_", label))
  dir.create(library_dir)
  Sys.setenv(R_LIBS = paste(base_lib_paths, collapse = .Platform$path.sep))
  install_output <- system2(r_binary, c("CMD", "INSTALL", paste0("--library=", shQuote(library_dir)), shQuote(source_dir)),
                            stdout = TRUE, stderr = TRUE)
  if (!dir.exists(file.path(library_dir, "s7probe"))) stop("install failed:\n", paste(install_output, collapse = "\n"))
  library_dir
}

# Run code in a fresh R session with the given libraries in front of the base libraries.
run_in_fresh_session <- function(title, code_lines, extra_libraries = character(), script_args = character()) {
  cat("\n==", title, "\n")
  script_path <- tempfile(fileext = ".R", tmpdir = work_dir)
  writeLines(code_lines, script_path)
  Sys.setenv(R_LIBS = paste(c(extra_libraries, base_lib_paths), collapse = .Platform$path.sep))
  child_output <- system2(rscript_binary, c("--vanilla", shQuote(script_path), shQuote(script_args)),
                            stdout = TRUE, stderr = TRUE)
  cat(child_output, sep = "\n")
}

lib_load_only <- install_probe_package("load_only", "0.0.1", zzz_load_only, classes_v1)
lib_all_hooks <- install_probe_package("all_hooks", "0.0.1", zzz_all_hooks, classes_v1)
lib_v2 <- install_probe_package("v2", "0.0.2", zzz_all_hooks, classes_v2)
saved_rds <- file.path(work_dir, "obj_v1.rds")

namespace_check <- c(
  'library(s7probe); ns <- asNamespace("s7probe")',
  'cat("objects in namespace:", paste(sort(ls(ns, all.names = TRUE)), collapse = ", "), "\\n")',
  'if (exists("print", envir = ns, inherits = FALSE)) {',
  '  cat("class of the print object in the namespace:", class(get("print", envir = ns)), "\\n")',
  '  cat("do.call(print, list(1)) evaluated in the namespace:",',
  '      tryCatch({ capture.output(eval(quote(do.call(print, list(1))), ns)); "ok" }, error = conditionMessage), "\\n")',
  '} else cat("no print object in the namespace\\n")')
run_in_fresh_session("1. only .onLoad(): namespace", namespace_check, lib_load_only)
run_in_fresh_session("2. all three hooks: namespace, round trip, sizes", c(namespace_check,
  'rds_path <- commandArgs(trailingOnly = TRUE)[1]',
  'obj <- make_obj(); print(obj); saveRDS(obj, rds_path)',
  'cat("identical(obj, readRDS(saveRDS(obj))):", identical(obj, readRDS(rds_path)), "\\n")',
  'cat("length(serialize()) of obj and of S7_data(obj), bytes:", length(serialize(obj, NULL)),',
  '    length(serialize(S7::S7_data(obj), NULL)), "\\n")'), lib_all_hooks, saved_rds)
run_in_fresh_session("3. a session without s7probe reads the saved object", c(
  'back <- readRDS(commandArgs(trailingOnly = TRUE)[1])',
  'cat("s7probe installed:", nzchar(system.file(package = "s7probe")), "| class:", class(back), "\\n")',
  'cat("namespaces loaded:", paste(intersect(c("S7", "s7probe"), loadedNamespaces()), collapse = ","), "\\n")',
  'cat("validate():", tryCatch({ S7::validate(back); "valid" }, error = conditionMessage), "\\n")',
  'bad <- back; bad$canvas_size <- 1',
  'cat("validate(bad):", tryCatch({ S7::validate(bad); "valid" }, error = conditionMessage), "\\n")'),
  character(), saved_rds)
run_in_fresh_session("4. s7probe 0.0.2 reads the object saved by 0.0.1", c(
  'library(s7probe); cat("s7probe", format(packageVersion("s7probe")), "loaded\\n")',
  'old <- readRDS(commandArgs(trailingOnly = TRUE)[1])',
  'cat("old object (no adjacency), validate():", tryCatch({ S7::validate(old); "valid" }, error = conditionMessage), "\\n")',
  'cat("new object without adjacency:", tryCatch({ RectangularPuzzle(list(svg_content = "x", canvas_size = c(1, 2), type = "r")); "valid" },',
  '    error = conditionMessage), "\\n")',
  'cat("print(old):", capture.output(print(old))[1], "\\n")',
  'cat("str(old, max.level = 1) lines with the str() method:", length(capture.output(str(old, max.level = 1))), "\\n")'),
  lib_v2, saved_rds)
cat("\nDONE\n")
