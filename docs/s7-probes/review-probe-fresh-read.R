# Review probe: read obj.rds (written by review-probe-behaviour.R) in a fresh session that does NOT
# define the classes, then validate it and compare str() output.
# Run with a library that has S7 (e.g. the project's renv library):
#   Rscript --vanilla review-probe-fresh-read.R path/to/obj.rds
# Numbers quoted in docs/s7-classes-plan.md: Linux, R 4.6.1, S7 1.0.1.
rds_path <- commandArgs(trailingOnly = TRUE)[1]
stopifnot(!is.na(rds_path), file.exists(rds_path))
show <- function(label, expr) {
  value <- tryCatch(expr, error = function(e) paste0("ERROR [", class(e)[1], "]: ", conditionMessage(e)))
  cat(sprintf("%-58s %s\n", label, paste(format(value), collapse = " | ")))
}
cat("== B1 before library(S7)\n")
show("S7 namespace loaded before readRDS", "S7" %in% loadedNamespaces())
back <- readRDS(rds_path)
show("S7 namespace loaded after readRDS", "S7" %in% loadedNamespaces())
show("class(back)", class(back))
show("back$canvas_size", back$canvas_size)
show("is.list(back)", is.list(back))
show("typeof(attr(back, '_S7_class'))", typeof(attr(back, "_S7_class")))
show("class(attr(back, '_S7_class'))", class(attr(back, "_S7_class")))
library(S7)
cat("== B2 after library(S7), classes NOT defined in this session\n")
show("S7_inherits(back) (is S7)", S7_inherits(back))
show("validate(back) uses the stored validator", { validate(back); "valid" })
show("bad <- back; bad$canvas_size <- 1; validate(bad)", { bad <- back; bad$canvas_size <- 1; validate(bad); "valid" })
show("S7_class(back) name", S7_class(back)@name)
show("print(back) first line", capture.output(print(back))[1])

cat("== B3 str() and max.level\n")
res_plain <- S7_data(back)
show("length(capture.output(str(back, max.level = 1)))", length(capture.output(str(back, max.level = 1))))
show("length(capture.output(str(plain, max.level = 1)))", length(capture.output(str(res_plain, max.level = 1))))
cat("DONE\n")
