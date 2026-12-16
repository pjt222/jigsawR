# S7 probe: cost of converting already-built pieces to one S7 object each, against generate_puzzle().
# The Piece class has 8 properties, mostly class_any, plus an `extra` list, and no validator.
# This measures construction only; reading piece fields through S7 objects is not measured.
# Run from the package root with the project's renv library (the script calls devtools::load_all()):
#   Rscript docs/s7-probes/probe-piece-cost.R
# It calls devtools::clean_dll() first, which deletes the compiled objects in src/, so load_all() recompiles.
# Numbers quoted in docs/s7-classes-plan.md: Windows, R 4.6.1, S7 1.0.1.
options(renv.config.auto.snapshot = FALSE)
devtools::clean_dll()  # forces a fresh compile, as in the measured run
suppressMessages(devtools::load_all(quiet = TRUE))
library(S7)
Piece <- new_class("Piece", package = "jigsawR",
  properties = list(id = class_any, path = class_character, parsed_segments = class_any, center = class_numeric,
                    type = class_character, fusion_group = class_any, fused_edges = class_list, fused_neighbor_ids = class_list,
                    extra = class_list))
to_piece <- function(p) Piece(id = p$id, path = p$path, parsed_segments = p$parsed_segments, center = p$center,
  type = p$type, fusion_group = p$fusion_group, fused_edges = p$fused_edges, fused_neighbor_ids = p$fused_neighbor_ids,
  extra = p[setdiff(names(p), c("id","path","parsed_segments","center","type","fusion_group","fused_edges","fused_neighbor_ids"))])
gp <- function(...) suppressMessages(generate_puzzle(...))
cases <- list(
  rect_3x4   = list(type = "rectangular", grid = c(3, 4), size = c(300, 400), seed = 42),
  rect_10x10 = list(type = "rectangular", grid = c(10, 10), size = c(500, 500), seed = 42),
  hex_6      = list(type = "hexagonal", grid = 6, size = 300, seed = 42),
  voronoi_100= list(type = "voronoi", grid = 100, size = c(500, 500), seed = 42)
)
for (nm in names(cases)) {
  res <- do.call(gp, cases[[nm]])
  n <- length(res$pieces)
  b_gen <- bench::mark(do.call(gp, cases[[nm]]), iterations = 5, check = FALSE)$median
  b_pc  <- bench::mark(lapply(res$pieces, to_piece), iterations = 20, check = FALSE)$median
  cat(sprintf("%-12s pieces=%4d  generate=%8.1f ms  S7 pieces=%7.1f ms  ratio=%5.1f%%\n", nm, n,
              as.numeric(b_gen) * 1e3, as.numeric(b_pc) * 1e3, 100 * as.numeric(b_pc) / as.numeric(b_gen)))
}
cat("DONE\n")
