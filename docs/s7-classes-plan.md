# S7 classes for puzzle results: plan

> Status: **proposal**, 2026-12-15. No package code changes yet. The decision to adopt S7 is made. This document covers:
> - what would become a class;
> - what S7 1.0.1 does with jigsawR's objects (measured);
> - the options for keeping today's list interface;
> - a migration order of one pull request per step.
>
> The questions that decide the scope are at the end.

## Why

`generate_puzzle()` returns a plain list. Its fields depend on the puzzle type, the offset and fusion, and nothing
checks them:

- Some fields are present only conditionally (`svg_complete` or `svg_individual`).
- `canvas_size` is `c(width, height)` for most types but `c(height, width)` for voronoi and random.
- Voronoi, random and snic build `adjacency` and `edge_map` but drop them from the result. The exported adjacency
  functions then find no neighbours.

Code that acts on a result works out the type with `if`/`else` chains: about 25 of them, counted by reading the code. The rectangular branch is
usually the fallback, so a type a site forgets is silently treated as rectangular.

S7 gives:

- a class per result, with a validator that runs at construction;
- per-type subclasses, so behaviour can move from `if`/`else` chains into methods that fail loudly when one is missing.

ggplot2 4.x is built on S7, and S7 is at 1.0.1, its first stable major version.

## Inventory (HEAD 66ee9cf)

| Structure | Built in | Shape today |
|---|---|---|
| Puzzle result | `generate_puzzle()` (`R/jigsawR_clean.R:335-404`) | List of 10 fields: `svg_content`, `pieces`, `canvas_size`, `canvas_offset`, `type`, `parameters`, `files`, `fusion_data`, `svg_complete` or `svg_individual`, `puzzle_structure` |
| Piece | each type's generator, then the positioner | List; common fields `id`, `path`, `parsed_segments`, `center`, `type`, `fusion_group`, `fused_edges`, `fused_neighbor_ids`, plus per-type fields (`grid_pos`, `ring_pos`, `edge_segments`, `voronoi_pos`, `random_pos`, `snic_pos`) |
| Parameters | `generate_puzzle()` | Named list of about 30 entries, some `NULL` unless the type matches |
| Generator parameters | each generator (`puzzle_structure`) | Named list; the piece-count field has a different name per type |
| Fusion data | `compute_fused_edges()` | List holding an environment (`fused_edges_set`) |

How much code reads results with `$` (matches of `$field` on any object, so upper bounds):

| Field | `R/` | `tests/` | `quarto/` | Shiny app | README |
|---|---|---|---|---|---|
| `svg_content` | 3 | 116 | 16 | 4 | 1 |
| `pieces` | 56 | 227 | 6 | 4 | 0 |
| `canvas_size` | 9 | 21 | 5 | 1 | 0 |
| `parameters` | 57 | 75 | 0 | 4 | 0 |
| `fusion_data` | 9 | 17 | 0 | 2 | 0 |

Tests also assert the result's type and names, e.g. `expect_type(result, "list")` (`tests/testthat/test-core-integration.R:21`)
and `"svg_content" %in% names(result)` (`:22`). Package code reads piece fields with `piece$...` or `p$...` about
196 times.

## What S7 1.0.1 does here (measured)

Windows, R 4.6.1, S7 1.0.1, ggplot2 4.0.5; medians from `bench::mark()`. The result is a rectangular puzzle with a
3 × 4 grid, seed 42.

**A class with properties only** (the result's fields as S7 properties):

- `result$svg_content` raises "Can't get S7 properties with `$`. Did you mean `obj@svg_content`?".
  `result[["pieces"]]` raises "S7 objects are not subsettable.". `is.list()` is `FALSE` and `names()` is `NULL`.
- With `method(`$`, PuzzleResult)` and `method(`[[`, PuzzleResult)` that forward to the properties, `$` and `[[`
  reads work again. `typeof()` is no longer `"list"`, so `expect_type(result, "list")` fails.
- Construction costs 550 µs, against 6.3 µs for the list. A `$` read through the forwarding method costs 42 µs,
  against 1.1 µs.

**A class whose parent is `class_list`, with no properties** (the object is still the list, with a class and a
validator):

- `typeof()` is `"list"`. `is.list()`, `names()`, `$`, `[[`, `lapply()` and `expect_type(result, "list")` behave
  as before.
- The validator runs at construction. A wrong `canvas_size` and a missing field are both refused with S7's
  validation error. `validate()` refuses them after `$<-` too, but `$<-` alone does not validate.
- A generic with methods for the parent and for a subclass (`RectangularPuzzle`) dispatches to the subclass.
- Construction costs 638 µs, against 2.9 µs for the list. A `$` read costs 14.8 µs, against 0.7 µs.

**Both kinds:**

- After `saveRDS()` and `readRDS()`, `identical(object, copy)` is `FALSE`, while the data is identical. Tests that
  compare whole objects need `identical()` on the data, not on the object.
- `S7_on_build()` and `methods_register()` exist in S7 1.0.1. S7's documentation asks a package that registers methods to call `S7::methods_register()` in `.onLoad()`.

**Cost against generation:**

| Puzzle | Pieces | `generate_puzzle()` | One S7 object per piece |
|---|---|---|---|
| rectangular 3 × 4 | 12 | 93.5 ms | 6.8 ms (7.2 %) |
| rectangular 10 × 10 | 100 | 927.5 ms | 67.5 ms (7.3 %) |
| hexagonal, 6 rings | 91 | 2936.7 ms | 41.9 ms (1.4 %) |
| voronoi, 100 cells | 100 | 16827.3 ms | 71.6 ms (0.4 %) |

One result object costs under 1 ms, so it is negligible at every size. One object per piece adds up to about 7 %.

## Design options

**Interface of the result**

- **A. Properties, with `$` and `[[` forwarding.** Gives the cleanest S7 object and typed properties. It changes
  `typeof()`, `is.list()` and `names()` for every user, and `$` reads become 40 times slower. The tests above would
  need changing.
- **B. `class_list` parent, no properties (recommended).** The object stays the list everyone reads today: every
  existing `$`, `[[`, `names()` and `lapply()` keeps working, and no test needs changing to pass. The validator
  enforces the contract (required fields, `canvas_size` as `c(width, height)`, per-type fields). Subclasses carry the
  type for method dispatch. What it does not give: typed properties and `@` access. Avoid adding properties that
  duplicate list fields, because then the property and the list element can disagree.
- **C. Properties only, `$` removed.** Breaks user code; it would need a deprecation cycle and a major version.

**Scope**

1. **The result only (recommended first step).** One parent class, `PuzzleResult`, with six subclasses, one per
   type. This fixes the result's contract in one place, where the missing-adjacency and canvas-order bugs live.
2. **The result and the pieces.** Pieces become classes too, at up to 7 % of generation time. It would give the piece
   fields a contract, but it touches the about 196 `piece$` reads in `R/`. Better decided after step 1, with timings.
3. **The result and per-type generics.** Neighbour lookup, edge naming and positioning move from `if`/`else` sites to
   methods on the subclasses, one generic per PR. A missing method then raises an error instead of falling through to
   rectangular.

## Migration order (one PR each, behaviour unchanged unless stated)

1. **Class and constructor.**
   - S7 moves to `Imports`, and `.onLoad()` calls `S7::methods_register()`.
   - `PuzzleResult` and the six subclasses are added, with a validator for the fields every type has.
   - `generate_puzzle()` returns the subclass, and there is a `print()` method.
2. **Complete contract.**
   - The validator checks the per-type fields.
   - Tessellation results carry `adjacency` and `edge_map`, so the exported adjacency functions work on them.
   - `canvas_size` is `c(width, height)` for every type.
   - This PR changes behaviour on purpose: it fixes those two bugs. Its tests show the fixes.
3. **Generics, one per PR,** in this order: neighbour lookup, complementary edge key, fill order in `StatPuzzle`,
   filename prefix. Each one deletes its `if`/`else` site.
4. **Pieces,** only if step 2's timings and the maintainer's answer to question 2 support it.

## What each PR shows

- The full test suite passes, with the same counts, on Windows and Linux R 4.6.1. `R CMD check --as-cran` is clean.
- `svg_content` is byte-identical before and after for a fixed set of seeds, across all six types and with
  `offset = 0` and `offset > 0`. PR 2 is the stated exception for voronoi and random with a non-square size.
- `generate_puzzle()` timings before and after, for the four puzzles in the table above.
- New tests for the class: construction, each validator rule, subclass dispatch, and a `saveRDS()` round trip compared
  on the data.

## Questions for the maintainer

1. **Interface:** B (`class_list` parent, the list stays the interface) or A (properties with `$` forwarding)?
2. **Scope:** result only, then decide on pieces and generics after step 2? Or include per-type generics from the start?
3. **Canvas size:** keep `canvas_size` as an unnamed `c(width, height)`, or name it `c(width = , height = )`? Naming
   it is backward compatible for `[1]`/`[2]` reads.
4. **Plain-list escape hatch:** should `as.list()` on a result return the plain list, so code that relies on exact
   `identical()` comparisons can drop the class?
