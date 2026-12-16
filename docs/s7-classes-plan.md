# S7 classes for puzzle results: plan

> Status: **questions answered** (2026-12-16). The maintainer's answers are in "Decisions" below; where a later
> section differs, the decisions apply. No package code changes yet. Measurements come from the scripts in
> `docs/s7-probes/`; each names its platform, object and, for times, iteration count.

## Decisions (2026-12-16)

1. **S7 or S3 (question 1):** S7. The reason given: S7 is where R's object system is heading, and ggplot2 4.x builds
   on it.
2. **Interface and validation (question 2):** option B, with the validating `$<-` and `[[<-` methods from C2, and a
   `[<-` method as well. The result stays a list. PR 1 adds the methods.
3. **Order (question 3):** the canvas order (#127) and the missing `adjacency` and `edge_map` (#129) are fixed first,
   without a class, in their own PRs. PR 2's code and test changes move to those PRs; its validator rules stay in the
   class series.
4. **Version (question 4):** `S7 (>= 1.0.1)` in `Imports`. Saved results are not a supported format across jigsawR
   versions for now; supporting them is tracked in #146.
5. **Dispatch (question 5):** decided at step 3, after both ways are tried on a few sites. PR 1 adds the result
   subclasses.
6. **Scope (question 6):** the result only. Pieces are decided after the class PRs, with a timing of construction and
   reads; edges and parameters stay lists.
7. **Canvas size (question 7):** named, `c(width = , height = )`, in the fix for #127. The four assertions listed in
   question 7 change, and `NEWS.md` records it.
8. **`as.list()` (question 8):** returns the plain list, through a method that returns `S7_data(result)`. PR 1 adds
   it, with the `print()` and `str()` methods.

## Why

`generate_puzzle()` returns a plain list. Its fields depend on the puzzle type, the offset and fusion, and nothing
checks them. Found by reading the code at 66ee9cf:

- Some fields are present only conditionally (`svg_complete` or `svg_individual`).
- At offset 0, `canvas_size` is `c(width, height)` for most types but `c(height, width)` for voronoi and random,
  which return `canvas_size = size` (`R/voronoi_puzzle.R:124`, `R/random_puzzle.R:130`). Snic converts it
  (`R/snic_puzzle.R:225`).
- At offset > 0, the tessellation positioner (voronoi, random, snic) takes the canvas centre as `size / 2`, with
  `size` in `c(height, width)` order (`R/piece_positioning.R:357`). For a non-square puzzle, pieces move away from a
  point whose x and y are swapped. `canvas_size` there comes from the piece bounds and is in the right order.
- Voronoi, random and snic build `adjacency` and `edge_map` but drop them from the result. The exported adjacency
  functions then find no neighbours: the tessellation lookup returns an empty data frame (`R/adjacency_api.R:447-456`).

Code that acts on a result works out the type with `if`/`else` chains: about 25 of them, counted by reading the code.
Of the chains that end in a catch-all branch, 7 treat any other type as rectangular (`R/unified_piece_generation.R:145`
and `:979`, `R/piece_positioning.R:49`, `R/renderer_edge_splitting.R:564` and `:594`, `R/jigsawR_clean.R:218`,
`R/stat_puzzle.R:323`), 3 call `stop()` (`R/jigsawR_clean.R:150`, `R/adjacency_api.R:58`, `R/stat_puzzle.R:162`) and
1 returns `NA` (`R/adjacency_api.R:864`). A new type that one of the 7 sites misses is silently treated as rectangular.

S7 would give a class per result, with a validator that runs at construction and in `validate()`, and per-type
subclasses, so behaviour can move from `if`/`else` chains into methods. A missing method raises an error only when no
ancestor class has a method for that generic. ggplot2 4.x imports S7 (with no minimum version), so S7 is installed
wherever jigsawR runs with ggplot2 4.x; results do not reach ggplot2 (`StatPuzzle` turns `result$pieces` into a data
frame). S7's release dates are in C4.

## Inventory (HEAD 66ee9cf)

| Structure | Built in | Shape today |
|---|---|---|
| Puzzle result | `generate_puzzle()` (`R/jigsawR_clean.R:335-404`) | List of 10 fields: `svg_content`, `pieces`, `canvas_size`, `canvas_offset`, `type`, `parameters`, `files`, `fusion_data`, `svg_complete` or `svg_individual`, `puzzle_structure` |
| Piece | each type's generator, then the positioner | List; common fields `id`, `path`, `center`, `type`, `fusion_group`, `fused_edges`, `fused_neighbor_ids`, plus per-type fields (`grid_pos`, `ring_pos`, `edge_segments`, `voronoi_pos`, `random_pos`, `snic_pos`). `parsed_segments` is on every piece at offset 0; at offset > 0 the rectangular, hexagonal and concentric positioners drop it (`R/piece_positioning.R:107-116, 508-521`) |
| Parameters | `generate_puzzle()` | Named list of 30 entries, some `NULL` unless the type matches |
| Generator parameters | each generator (`puzzle_structure`) | Named list. The piece count is `num_pieces` (hexagonal, concentric), `n_cells` (voronoi), `n_pieces` (random) or `actual_n_cells` (snic); rectangular has none |
| Fusion data | `compute_fused_edges()` | List holding an environment (`fused_edges_set`, `R/adjacency_api.R:979`) |

How much code reads results with `$`: lines that contain `$field` on any object, so upper bounds, in top-level
`R/*.R` (not `R/scripts_archive`), `tests/testthat`, the `.qmd` files plus `quarto/_setup.R`, `inst/shiny-app` and
`README.md`. Matches instead of lines give more, e.g. 133 for `svg_content` and 247 for `pieces` in tests.

| Field | `R/` | `tests/` | `quarto/` | Shiny app | README |
|---|---|---|---|---|---|
| `svg_content` | 3 | 116 | 16 | 4 | 1 |
| `pieces` | 56 | 227 | 6 | 4 | 0 |
| `canvas_size` | 9 | 21 | 5 | 1 | 0 |
| `parameters` | 57 | 75 | 0 | 4 | 0 |
| `fusion_data` | 9 | 17 | 0 | 2 | 0 |

Tests also assert the result's type and names (`tests/testthat/test-core-integration.R:21-22`). In `R/`, 196 lines
read `piece$...` or `p$...`; a few of those `p` are not pieces (`p$w`, `p$l`), and other piece variable names are
not counted.

## What S7 1.0.1 does here (measured)

Two sets of probes, from different platforms and objects; compare numbers only within a set. **Windows** (the first
draft): R 4.6.1, S7 1.0.1 (a binary built under R 4.6.2), ggplot2 4.0.5, `devtools::load_all()` at 66ee9cf, a real
result (rectangular, grid `c(3, 4)`, size `c(300, 400)`, seed 42), `bench::mark()` medians. **Linux** (the review,
re-run here): R 4.6.1, S7 1.0.1, testthat 3.3.2; synthetic lists with the result's 10 field names, and a throwaway
three-file package.

**Option A: properties only** (Windows, `probe-properties.R`; 5 of the 10 fields: `type`, `svg_content`, `pieces`,
`canvas_size`, `parameters`).

- `result$svg_content` raises "Can't get S7 properties with `$`. Did you mean `obj@svg_content`?".
  `result[["pieces"]]` raises "S7 objects are not subsettable.". `is.list()` is `FALSE` and `names()` is `NULL`.
- With ``method(`$`, PuzzleResult)`` and ``method(`[[`, PuzzleResult)`` forwarding to the properties, `$` and `[[`
  work again. `typeof()` is `"object"`, so `expect_type(result, "list")` fails (Linux, `review-probe-behaviour.R`).
- `@<-` runs the validator and the property's type check: `@canvas_size <- c(1, 2, 3)` and `@type <- 1` are refused.
  A swapped `c(300, 400)` is accepted (Linux, `probe-validator-rules.R`).
- Construction costs 550 µs against 6.3 µs for building the same 5-field list (500 iterations). A `$` read through
  the forwarding method costs 42 µs against 1.1 µs for the list, 38 times as much; `@` costs 6.9 µs (5,000 iterations).

**Option B: a class whose parent is `class_list`, with no properties** (Windows, `probe-class-list.R`): the object is
still the list, with a class and a validator that requires five fields and a numeric `canvas_size` of length 2.

- `typeof()` is `"list"`. `is.list()`, `names()`, `$`, `[[`, `lapply()` and `expect_type(result, "list")` behave as
  before. A generic with methods for the parent and for `RectangularPuzzle` dispatches to the subclass.
- The validator runs at construction: a `canvas_size` of length 1 and a missing `pieces` are refused. It cannot detect
  a swapped order: `c(h, w)` and `c(w, h)` are both numeric of length 2, and equal for a square puzzle. With names
  (question 7) it could check that both values are labelled, not that the labels are right. The order is fixed in the
  generators (#127, before the class PRs).
- `$<-`, `[[<-`, `modifyList()` and `result$pieces <- NULL` keep the class and do not validate; `validate()` called
  afterwards refuses the result in all four cases (Linux, `review-probe-behaviour.R`, each step run on its own).
- At construction the parent's validator sees a `PuzzleResult`, not the subclass; only a later `validate()` shows it
  the subclass. So a rule that `$type` matches the subclass belongs in each subclass's validator (Linux,
  `probe-validator-rules.R`).
- Construction costs 638 µs against 2.9 µs for `res[names(res)]`, a subset copy rather than a new list (500
  iterations). A `$` read costs 14.8 µs against 0.7 µs, 21 times as much (5,000 iterations); it goes through
  `$.S7_object`, which checks `typeof()` and then calls `NextMethod()`. On Linux, 1,000 `$` reads took 6.3 to 8.1 ms
  against 1.4 to 2.5 ms for the plain list (`review-probe-s3-vs-s7.R`, 50 iterations, seven runs): small for one
  result, larger for pieces.
- `as.list(result)` returns the classed object unchanged, and `unclass()` keeps the attributes `_S7_class` and
  `_S7_version`. `S7_data(result)` returns the plain list (Linux, `review-probe-behaviour.R`).

**Saved results (both options).**

- A saved result carries its class definition, including the validator of the version that saved it: the attribute
  `_S7_class`, an environment serialized by value. After `saveRDS()` and `readRDS()`, `identical(object, copy)` is
  `FALSE` (Windows, both probes); on Linux `_S7_class` is the only attribute that differs. Serialized (Linux), the
  10-field synthetic list grows from 72,121 to 92,033 bytes (`review-probe-behaviour.R`), and a 3-field object in
  the throwaway package from 182 to 9,075 bytes.
- A session that does not define the classes loads S7 on `readRDS()`, and `validate()` uses the stored validator
  (Linux, `review-probe-fresh-read.R`); the same holds for a class defined in a package (`review-probe-package.R`).
  After an upgrade of that package that adds a validator rule, `validate()` on the old file still passes while a new
  object fails the rule; `print()` reaches the new method. So results saved after PR 1 are not checked against PR 2's
  rules. Across S7 versions, see C4.
- Compare results on their data with `expect_equal(S7_data(result), expected)`, not `identical()`: a plain list
  holding an environment, as `fusion_data` does, is not `identical()` to its own RDS copy, while `expect_equal()`
  passes (Linux, `probe-validator-rules.R`).

**Package hooks.** S7 1.0 asks a package to call `S7::S7_on_load()` in `.onLoad()`, `S7::S7_on_unload()` in
`.onUnload()`, and `S7::S7_on_build()` at the top level of `zzz.R`, after all method registrations (S7 1.0.0 NEWS;
`vignette("packages", package = "S7")`); `methods_register()` is the old name of `S7_on_load()`. Without
`S7_on_build()`, `method(print, PuzzleResult) <- ...` leaves a non-function `print` of class `S7_generic_sentinel` in
the namespace, and `do.call(print, list(1))` evaluated there fails; with it, the object is gone (Linux,
`review-probe-package.R`). jigsawR has no `zzz.R` and, in `R/`, no `do.call(print, ...)` or other use of `print` as a
value today.

**One S7 object per piece** (Windows, `probe-piece-cost.R`, real results): built pieces converted to a properties
class (8 properties, mostly `class_any`, plus an `extra` list; no validator), so construction only, no reads.
`generate_puzzle()` ran 5 iterations, the conversion 20; `bench::mark()` warned that some expressions had a garbage
collection in every iteration.

| Puzzle | Pieces | `generate_puzzle()` | Converting the pieces |
|---|---|---|---|
| rectangular 3 × 4 | 12 | 93.5 ms | 6.8 ms (7.2 %) |
| rectangular 10 × 10 | 100 | 927.5 ms | 67.5 ms (7.3 %) |
| hexagonal, 6 rings | 91 | 2936.7 ms | 41.9 ms (1.4 %) |
| voronoi, 100 cells | 100 | 16827.3 ms | 71.6 ms (0.4 %) |

Construction alone adds about 7 % to rectangular puzzles and less to the slower types. The one result object costs
under 1 ms (638 µs above), measured only at 3 × 4 with a two-rule validator.

## Design options

- **A. Properties, with `$` and `[[` forwarding.** Typed properties; every `@<-` is validated. It changes `typeof()`,
  `is.list()` and `names()` for every user, its `$` reads cost more than B's (38 and 21 times a list read, Windows),
  and `expect_type(result, "list")` tests fail. Forwarding `$` and `[[` covers reads only:
  `result$parameters$fusion_style <- x`, as the app does (`inst/shiny-app/app.R:1913-1914`), raises "Can't set S7
  properties with `$`" unless `$<-` and `[[<-` forward to `prop<-` as well; with them, it works and is validated.
  `modifyList(result, ...)` fails either way, since the object is not a list (Linux, `review-probe-behaviour.R`). On R
  < 4.3, `@` needs `importFrom("S7", "@")` (S7's packages vignette), and jigsawR would support R 4.2.
- **B. `class_list` parent, no properties (the first draft's recommendation).** The object stays the list. No existing
  test should need changing to pass (inferred; the suite has not been run against a classed result). As probed, the
  validator checks the contract at construction and in `validate()`, not after `$<-` (C2 gives methods that would);
  subclasses carry the type. No typed properties, no `@`. Avoid properties that duplicate list fields: they can
  disagree, as `$type` and the subclass can.
- **C. Properties only, `$` removed.** Breaks user code; it would need a deprecation cycle and a major version.

Scope: (1) **the result only**, first: `PuzzleResult` and six subclasses give the result's contract one written-down
place; the bugs are fixed first (#127, #129), then PR 2's validator can require `adjacency` for tessellations. (2)
**The pieces too**: about 7 % of generation time for construction alone, plus reads through 196 lines, unmeasured;
decide after the class PRs, with a timing of construction and reads (decision 6). (3) **Per-type generics**: the
step-3 sites move to methods, one per PR; under step 3's way (b), the filename prefix keeps its chain.

## Alternatives to weigh before PR 1

Weighed on 2026-12-16; the outcome is in "Decisions".

These come from the review. Measurements: Linux, R 4.6.1, S7 1.0.1, bench 1.1.4, synthetic 10-field lists
(`review-probe-s3-vs-s7.R`; for C2's assignment times, `review-probe-behaviour.R`); ranges span the medians of seven
runs.

- **C1. A plain S3 constructor and validator.** An S3 class built by `new_*()` and `validate_*()` functions did what
  the probes show for option B: it refused the bad `canvas_size`, dispatched to the subclass with `UseMethod()`,
  raised an error for a missing method (no default method defined) and kept `typeof()` `"list"`. It was also
  `identical()` after an RDS round trip (on a list without an environment; with `fusion_data`, neither is).
  Construction: 50 to 82 µs, against 215 to 293 µs for S7 and about 1.0 µs for a subset copy (2,000 iterations). A `$`
  read: 1.1 to 1.2 µs, against 4.8 to 5.5 µs for S7 and 0.27 to 0.29 µs for the list (20,000 iterations). Both change
  `class()` and make `expect_equal(result, plain_list)` fail; under S3, `unclass()` gives the plain list back
  (`review-probe-s3-vs-s7.R`). S3 needs no load hooks and no `str()` method, and stores no validator in saved files;
  neither validates after `$<-` without the methods in C2. S3 itself needs no R version bump, but S7 is already an
  indirect dependency through ggplot2 4.x, which imports it with no minimum version; S7 1.0.0 and later need R 4.2
  (installing jigsawR on R 4.1 was not tried). What S7 adds for B: `validate()` across all ancestors, generics that
  can be inspected, and the same class names if the package later moves to option A.
- **C2. Validation after creation.** Under B as probed, `$<-`, `[[<-`, `modifyList()` and removing a required field
  all passed silently (`review-probe-behaviour.R`). Methods for `$<-` and `[[<-` that call `validate()` refused those
  four writes, while the app's nested `pos$parameters$... <-` still worked, at 93 to 110 µs per assignment against
  about 8 µs without the methods (2,000 iterations); `[<-` needs a third method, and `names<-` still passes (Linux,
  synthetic, `review-probe-behaviour.R`). The same `$<-` and `[[<-` methods work under S3 (tried for the four writes
  and the nested write, `review-probe-s3-vs-s7.R`). Under A, every `@<-` runs the validator and also checks each
  property's type (`probe-validator-rules.R`). A swapped order passes under all of them, and A costs the list
  interface.
- **C3. Fix the bugs first, without a class.** Both canvas swaps can be fixed in the generators and the positioner,
  as commit 53c10af did for snic's `canvas_size`, and `adjacency` and `edge_map` added to the result. Doing this
  first ships the fixes whatever is decided about S7, and gives PR 1 a baseline in which only the class changes.
- **C4. S7 1.0's age.** 1.0.0 was published on 2026-11-19 and 1.0.1 on 2026-12-04. 1.0.0's breaking changes include
  `method<-()`, which now leaves placeholders that `S7_on_build()` removes, and the default constructor of subclasses
  whose parent has a custom constructor (the probed classes have none). 1.0.0 also renamed the stored class attribute
  to `_S7_class`; its NEWS says objects saved by older versions remain supported. An object saved under 1.0.1 and read
  under 0.2.2 keeps `$` but fails `validate()`; the reverse works (`review-probe-version-roundtrip.R`). If S7 is
  adopted: pin it (a minimum in `DESCRIPTION`, the exact version in `renv.lock`), and treat saved results as a format
  that may change.
- **C5. What to dispatch on.** Most step-3 sites hold an intermediate list or only the type string. A small per-type
  object built from the string could reach more `if`/`else` sites than result subclasses, leaving the result as it is
  (inferred from the step-3 table, not tried).

## Migration order (one PR each)

1. **PR 1: class and constructor.** Output is unchanged apart from the intended changes listed at the end of this step.
   - `DESCRIPTION`: add `S7 (>= 1.0.1)` to `Imports` (S7 is not in `DESCRIPTION` today), and raise `Depends` from
     `R (>= 4.1.0)` to `R (>= 4.2.0)`, which S7 1.0.1 requires. `NAMESPACE`: `import(S7)`, through roxygen's
     `@import S7`. `R/` defines no `validate`, `convert`, `method` or `prop` and uses no `:=`, so nothing is masked.
   - A new `R/zzz.R` with the three hooks above. `PuzzleResult` and the six subclasses go in new files; `DESCRIPTION`
     has an explicit `Collate` field, so they need `@include` tags: parents before subclasses, methods after classes.
     `zzz.R` must come after every file that registers a method, so it goes last in `Collate`.
   - The parent's validator checks the fields every type has; each subclass's validator checks `$type`. `print()`,
     `str()` and `as.list()` methods; `str()` calls `str(S7_data(object), ...)`, and `as.list()` returns
     `S7_data(object)`. `$<-`, `[[<-` and `[<-` methods call `validate()` after the write (C2, decision 2).
   - `generate_puzzle()` returns the subclass. Its `@return` (`R/jigsawR_clean.R:67`, "List with ...") is updated, the
     classes get an Rd page, and `NEWS.md` gets an entry.
   - Intended changes for users (Linux, synthetic list, `review-probe-behaviour.R` unless stated):
     - `class(result)` becomes `c("jigsawR::RectangularPuzzle", "jigsawR::PuzzleResult", "list", "S7_object")`.
     - S7's default `str()` ignores `max.level`: `str(result, max.level = 1)` printed 943 lines against 11 for the
       same plain list. The `str()` method restores it (11 lines for the 10-field object, as for the plain list;
       Linux, `review-probe-behaviour.R`).
     - `expect_equal(result, plain_list)` fails; `expect_equal(S7_data(result), plain_list)` passes.
     - A write through `$<-`, `[[<-` or `[<-` is validated: the probe's four bad writes, `modifyList()` among them,
       were refused, while the app's nested `pos$parameters$fusion_style <- ...` (`inst/shiny-app/app.R:1913-1914`)
       still worked, at 93 to 110 µs per assignment against about 8 µs (C2). `names<-` still passes.
     - `as.list(result)` returns the plain list, through a method that returns `S7_data(result)` (the method was not
       probed).
     - Saved results are larger and carry the validator of the version that saved them ("Saved results" above).
2. **PR 2: complete contract.** The validators check the per-type fields, and the tessellation subclasses require
   `adjacency` and `edge_map`.
   - The behaviour changes come before PR 1, in the fixes for #127 and #129: every type returns `canvas_size` as
     `c(width = , height = )` (decision 7), and voronoi and random return it in that order at offset 0; the
     tessellation positioner takes the canvas centre in `c(x, y)` order at offset > 0; tessellation results carry
     `adjacency` and `edge_map`, so the exported adjacency functions work on them; and tests that assert the old order
     or an unnamed value change: `tests/testthat/test-tessellation-puzzles.R:642-643` (`c(300, 200)`) and
     `tests/testthat/test-utilities.R:279-280`. Those fixes change output on purpose: every result's `canvas_size`
     gains the names `width` and `height`; for non-square voronoi and random at offset 0, its values and `svg_content`
     differ; for non-square voronoi, random and snic at offset > 0, `pieces`, `canvas_size`, `canvas_offset` and
     `svg_content` differ; and every tessellation result gains `adjacency` and `edge_map`.
3. **Generics, one per PR.** An S7 generic called with a plain list fails with "Can't find method for
   `describe_s7(<list>)`" (Linux, `review-probe-s3-vs-s7.R`). Most of the sites hold no `PuzzleResult`:

   | Site | What the site holds |
   |---|---|
   | Neighbour lookup, `get_piece_neighbors()` (`R/adjacency_api.R:42-61`) | results from users; inside `generate_puzzle()`, the plain list `temp_puzzle_result` (`R/jigsawR_clean.R:270-282`), which has no `svg_content` and would fail the validator |
   | Complementary edge key, `get_complementary_edge_key()` (`R/adjacency_api.R:802-865`) | the same lists, through `compute_fused_edges()` |
   | Positioning, `apply_piece_positioning()` (`R/piece_positioning.R:43-51`) | the generator's intermediate list |
   | Filename prefix (`R/jigsawR_clean.R:202-220`) | the type string only; no result exists yet |
   | Fill order in `StatPuzzle` (`R/stat_puzzle.R:316-326`) | a real result (`:166`) |

   Five more plain lists stand in for a result (`R/voronoi_puzzle.R:112`, `R/random_puzzle.R:118`,
   `R/snic_puzzle.R:211`, `R/unified_piece_generation.R:210` and `:565`). They lack required fields, so they cannot
   become a `PuzzleResult` (construction refuses a missing field, `probe-class-list.R`). Two ways: (a) dispatch on a
   small type object built from the type string (C5), which every site has, the filename prefix included; or (b)
   exported functions keep their signatures and call an internal generic whose `class_list` method handles plain
   lists by switching on `$type`: the chain moves into that method, and the filename prefix stays out of reach. A
   `class_list` method also catches any subclass without a method of its own (Linux, `probe-validator-rules.R`), so
   it must stop on an argument that is already a `PuzzleResult`, and type-specific generics get no method on
   `PuzzleResult`. Exported functions such as `get_piece_neighbors()` keep accepting plain lists, such as results
   saved before PR 1.
4. **Pieces,** decided after the class PRs, with a timing of construction and reads (decision 6).

## What each PR shows

- Existing tests pass unchanged on Windows and Linux R 4.6.1; counts grow only by new tests.
- `R CMD check --as-cran` adds no NOTE to main's in the same environment (Windows R 4.6.1, `--no-manual --no-tests`:
  2 NOTEs, CRAN incoming feasibility, including `Remotes` and RCDT, which is not on CRAN, and pandoc not installed).
- For all six types at offset 0 and offset > 0, fixed seeds, one platform: `svg_content` is byte-identical to main at
  the merge base, and `S7_data(result)` passes `expect_equal()` against main's list; the fixes for #127 and #129 land
  before PR 1, so the class PRs have no exceptions. Voronoi needs deldir, random RCDT, and snic the snic package; a
  run states which types it skipped.
- `generate_puzzle()` timings before and after for the four puzzles in the per-piece table, one platform, with counts.
- New tests: construction, each validator rule including `$type`, subclass dispatch, `str()` output, the validating
  `$<-`, `[[<-` and `[<-` methods, `as.list()`, and a `saveRDS()` round trip compared with
  `expect_equal(S7_data(...))`.

## Questions for the maintainer

Answered on 2026-12-16; the answers are in "Decisions". Questions 1–5 came from the alternatives above.

1. **S7 or S3 (C1)?** If S7, which S7-only feature is the reason: `validate()` across ancestors, generics that can be
   inspected, a later move to properties, or another reason?
2. **Interface and validation (C2):** B (the list stays the interface; checked at construction and by `validate()`,
   and after `$<-` and `[[<-` only with the methods in C2) or A (properties with `$` and `$<-` forwarding; every `@<-`
   checked; the list interface changes)?
3. **Order (C3):** fix the canvas order and the dropped adjacency first, without a class?
4. **Version (C4):** which minimum S7 version, and are saved results a supported format across jigsawR versions?
5. **Dispatch (C5):** result subclasses, or a small type object, for step 3?
6. **Scope:** result only, then decide on pieces and generics after PR 2? Or per-type generics from the start?
7. **Canvas size:** keep `canvas_size` unnamed, or name it `c(width = , height = )`? `[1]` keeps the name, so
   `expect_equal(result$canvas_size[1], 300)` fails under testthat 3e, even with `tolerance = 10`: four assertions in
   `test-tessellation-puzzles.R:642-643` and `test-utilities.R:279-280`. `[[1]]` drops the name; `==`, arithmetic,
   `paste()` and `sprintf()` are unaffected (Linux, `review-probe-behaviour.R`).
8. **`as.list()`:** `S7_data()` already returns the plain list. Should `as.list()` on a result do the same?
