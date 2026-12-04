# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working
with code in this repository.

## Package overview

**siera** is an R package that ingests CDISC Analysis Results Standard
(ARS) metadata (JSON; `.xlsx` input is deprecated, \#179) and
auto-generates R scripts that produce Analysis Results Datasets (ARDs)
from ADaM datasets. The only exported user-facing function is
[`readARS()`](https://clymbclinical.github.io/siera/reference/readARS.md).

## CRAN readiness

The package must always be kept in a CRAN-submittable state. Every
change merged to `main` should pass `R CMD check` with 0 errors and 0
warnings. Avoid adding dependencies, exported symbols, or behaviours
that would violate CRAN policies. Long-running or environment-specific
tests must be guarded with `skip_on_cran()`.

## Development commands

All commands use R 4.5.1 at `C:\Program Files\R\R-4.5.1\bin\Rscript.exe`
(default since 2026-10-06). Packages live in the per-user library
`C:/Users/mbosm/AppData/Local/R/win-library/4.5` (the system library is
not writable): devtools, roxygen2, rcmdcheck, testthat, covr, cards
0.9.0 / cardx 0.3.4 and the rest of Imports/Suggests. Rtools 4.5 is
installed at `C:\rtools45`. `devtools::check()` needs it even though
siera is pure R: it aborts with “Could not find tools necessary to
compile a package” when
[`pkgbuild::has_build_tools()`](https://pkgbuild.r-lib.org/reference/has_build_tools.html)
is FALSE. R 4.4.1 (with the old cards 0.8.1 / cardx 0.2.4 that broke
`ard_stats_aov`’s `fmt_fun`) is still installed but no longer used.

``` r

devtools::document()          # Regenerate man/ from Roxygen
devtools::load_all()          # Load package for interactive dev
devtools::check(vignettes = FALSE)  # Full R CMD check (Pandoc unavailable locally)
devtools::test()              # Run all tests
```

Run a single test file or filter by name:

``` r

devtools::test(filter = "readARS")                       # test-readARS.R only
devtools::test(filter = "^(AnalysisSet|metadata)$")      # several files (regex on the file stem)
```

`devtools::test_file()` is defunct in devtools \>= 2.5; use
`test(filter =)`.
[`covr::file_coverage()`](https://covr.r-lib.org/reference/file_coverage.html)
gives meaningless all-zero results here because the tests call
`siera:::` internals, so measure with
`covr::package_coverage(type = "none", code = "testthat::test_dir(..., filter = ..., load_package = 'installed')")` +
[`covr::zero_coverage()`](https://covr.r-lib.org/reference/zero_coverage.html).

**Before every PR**: run `document()`, `load_all()`, and
`check(vignettes = FALSE)` — all must pass with 0 errors, 0 warnings.
The “unable to verify current time” NOTE is a known environment artefact
and can be ignored.

**Test coverage**: cover every new/changed line and branch with tests
*as part of the change*, so the `codecov/patch` check (effectively 100%
patch target) is already green when you push — treat codecov as a
backstop, not a TODO generator. Deliberately exercise the easy-to-miss
paths: default-argument branches (a `function(x = NULL)` whose default
body is bypassed when every test passes the arg — add a no-arg test),
error/guard branches
([`cli::cli_abort()`](https://cli.r-lib.org/reference/cli_abort.html) →
`expect_error`), and each arm of `if`/`switch`/`case_when`. Remove
dead/untestable code rather than shipping it uncovered. Verify locally
when unsure with
[`covr::file_coverage()`](https://covr.r-lib.org/reference/file_coverage.html)
(a few files) or
[`covr::package_coverage()`](https://covr.r-lib.org/reference/package_coverage.html) +
[`covr::zero_coverage()`](https://covr.r-lib.org/reference/zero_coverage.html).
(gh CLI is unavailable; if you do need to read codecov status, use the
GitHub REST check-runs endpoint and the Codecov PR comment.)

## Key files

| File | Purpose |
|----|----|
| `R/readARS.R` | Main entry point — [`readARS()`](https://clymbclinical.github.io/siera/reference/readARS.md) orchestrates the full pipeline |
| `R/metadata.R` | Parses ARS JSON into flat R data frames (a deprecated `.xlsx` is converted to JSON in memory first, [`.read_ars_xlsx_via_json()`](https://clymbclinical.github.io/siera/reference/dot-read_ars_xlsx_via_json.md)) |
| `R/ars_xlsx_to_json.R` | [`ars_xlsx_to_json()`](https://clymbclinical.github.io/siera/reference/ars_xlsx_to_json.md) — faithful ARS Excel-to-JSON converter (R port of CDISC `excel2ars.py`); deprecated (#179), its `.x2a_build()` also backs the deprecated xlsx input path |
| `R/AnalysisSet.R` | Generates analysis set (population) filter code |
| `R/DataSubsets.R` | Generates data subset filter code |
| `R/DerivedGrouping.R` | Pre-defined groupings as ARS-ordered factors (#203): eligibility plan + the `df2_<id>` rewrite block |
| `R/AnalysisMethods.R` | Resolves method code templates and valueSource parameters |
| `R/ars_stamp.R` | Exported [`ars_stamp()`](https://clymbclinical.github.io/siera/reference/ars_stamp.md) / [`ars_grouping()`](https://clymbclinical.github.io/siera/reference/ars_grouping.md) — the ID-linking step that wrapped-style generated scripts call (#206) |
| `R/loadADaM.R` | Generates ADaM dataset loading code (CSV via [`readr::read_csv()`](https://readr.tidyverse.org/reference/read_delim.html), XPT via [`haven::read_xpt()`](https://haven.tidyverse.org/reference/read_xpt.html), or Dataset-JSON via [`datasetjson::read_dataset_json()`](https://atorus-research.github.io/datasetjson/reference/read_dataset_json.html), chosen per dataset by file extension) |
| `R/DatasetJSON.R` | Generates the optional CDISC Dataset-JSON export block appended to ARD scripts (`output_format = "datasetjson"`) |
| `R/libraries.R` | Generates [`library()`](https://rdrr.io/r/base/library.html) calls for generated scripts |
| `R/program_header.R` | Generates programme header comments |
| `inst/extdata/` | Example ARS files (JSON; the remaining `.xlsx` twins exist only for the deprecated xlsx path and go in \#179 Phase 2) used in tests and examples |
| `inst/script/` | Example generated ARD scripts |

## Architecture and data flow

`readARS(ARS_path, output_path, adam_path)` is the single entry point:

1.  **Parse metadata** (`metadata.R`) —
    [`.read_ars_metadata()`](https://clymbclinical.github.io/siera/reference/dot-read_ars_metadata.md)
    sends `.json` to
    [`.read_ars_json_metadata()`](https://clymbclinical.github.io/siera/reference/dot-read_ars_json_metadata.md)
    (the single ARS parser) and a deprecated `.xlsx` to
    [`.read_ars_xlsx_via_json()`](https://clymbclinical.github.io/siera/reference/dot-read_ars_xlsx_via_json.md)
    (warns, then converts in memory via `.x2a_build()` and calls the
    JSON reader with `json_from=`); any other extension aborts. Returns
    a normalised list of tibbles:
    - `Lopo` — list of planned outputs
    - `Lopa` — list of planned analyses (maps analyses → outputs)
    - `DataSubsets`, `AnalysisSets`, `AnalysisGroupings`
    - `Analyses`, `AnalysisMethods`, `AnalysisMethodCodeTemplate`,
      `AnalysisMethodCodeParameters`
2.  **Generate one R script per output** (`readARS.R`) — loops over
    `Lopo`, collects the analyses for that output from `Lopa`, then
    assembles code fragments by calling:
    - [`.generate_library_code()`](https://clymbclinical.github.io/siera/reference/dot-generate_library_code.md)
      — static [`library()`](https://rdrr.io/r/base/library.html) calls
    - [`.generate_program_header()`](https://clymbclinical.github.io/siera/reference/dot-generate_program_header.md)
      — script banner
    - [`.generate_adam_loading_code()`](https://clymbclinical.github.io/siera/reference/dot-generate_adam_loading_code.md)
      —
      [`readr::read_csv()`](https://readr.tidyverse.org/reference/read_delim.html)
      calls for required ADaM datasets
    - [`.generate_population_code()`](https://clymbclinical.github.io/siera/reference/dot-generate_population_code.md)
      (`R/AnalysisSet.R`) — called **once per output, before the
      analysis loop**; builds every analysis-set population frame and
      returns per-analysis frame lookups (see “Population frames (#197)”
      below)
    - [`.generate_data_subset_code()`](https://clymbclinical.github.io/siera/reference/dot-generate_data_subset_code.md)
      — WHERE clause filters; supports ARS comparators (EQ, NE, IN,
      NOTIN, CONTAINS, …) and multi-level AND/OR nesting
    - [`.generate_analysis_method_section()`](https://clymbclinical.github.io/siera/reference/dot-generate_analysis_method_section.md)
      — substitutes parameters into method code templates; uses
      [`assign()`](https://rdrr.io/r/base/assign.html)/[`get()`](https://rdrr.io/r/base/get.html)
      in a caller `envir` to pass operation IDs back
    - `.generate_stamp_code()` — (default `code_style = "wrapped"`)
      emits the closing
      [`siera::ars_stamp()`](https://clymbclinical.github.io/siera/reference/ars_stamp.md)
      call that links the ARD to the ARS metadata; the `"expanded"`
      style instead inlines `.generate_groupid_code()` + the `_level`
      coercion
3.  **Write script** — fragments are concatenated and written to
    `ARD_<OutputId>.R` in `output_path`.

## Key implementation details

- **JSON-only ARS input (#179)**: siera has ONE ARS parser,
  [`.read_ars_json_metadata()`](https://clymbclinical.github.io/siera/reference/dot-read_ars_json_metadata.md).
  Code generation never branches on the input format (the old `file_ext`
  threading and every xlsx-only split were removed), so write and test
  new features against JSON fixtures only. A `.xlsx` workbook still
  works for one deprecation release:
  [`.read_ars_xlsx_via_json()`](https://clymbclinical.github.io/siera/reference/dot-read_ars_xlsx_via_json.md)
  warns (class `siera_deprecated_xlsx`, every call), keeps the old
  missing-sheet contract (warn + `NULL`), converts with `.x2a_build()`
  and round-trips through JSON text so the parsed object has jsonlite’s
  exact shape. Tests that must touch xlsx muffle ONLY that class via
  `.quiet_xlsx_deprecation()` (`tests/testthat/helper-xlsx.R`);
  `test-xlsx-deprecation.R` holds the readARS(xlsx) == readARS(twin)
  script-parity gate. Multi-value cells reach the generators already
  unnested (one row per value), exactly like JSON. Phase 2 (owner-timed)
  aborts on `.xlsx` and deletes the converter, all xlsx fixtures and
  `readxl`/`openxlsx`. *Pre-#179 rule, kept for reference in case xlsx
  is ever restored: “JSON/XLSX parity is required: every code-generation
  change must work identically regardless of whether the ARS input file
  is `.json` or `.xlsx`.”* If xlsx is ever restored, do it as an `.xlsx`
  arm that converts then calls the JSON reader — never a second parser.
- **Code generation is string-based**: method templates contain literal
  placeholder strings (e.g. `"analysisidhere"`, `"methodidhere"`)
  replaced with [`gsub()`](https://rdrr.io/r/base/grep.html). Don’t
  confuse these with R variables.
- **jsonlite produces nested data frames** (not list columns) when
  `simplifyDataFrame = TRUE`. The recursive helper
  [`.extract_lopa_ids()`](https://clymbclinical.github.io/siera/reference/dot-extract_lopa_ids.md)
  in `metadata.R` relies on this structure to traverse arbitrary-depth
  `sublist` nesting in `mainListOfContents`.
- **Empty JSON arrays mean “none”** — jsonlite reads `[]` as an empty
  [`list()`](https://rdrr.io/r/base/list.html), which passes an
  `!is.null()` guard and then breaks `dplyr`/`tidyr` steps. The
  `referencedAnalysisOperations` and `referencedOperationRelationships`
  loops in
  [`.read_ars_json_metadata()`](https://clymbclinical.github.io/siera/reference/dot-read_ars_json_metadata.md)
  therefore guard with `NROW(x) > 0` (#230); use the same guard for any
  other optional ARS array you start reading.
- **`analysisId` must be coerced to `character`** when binding rows from
  JSON because JSON `null` parses as logical `NA`, causing type
  conflicts in
  [`dplyr::bind_rows`](https://dplyr.tidyverse.org/reference/bind_rows.html).
- **Dynamic grouping** (`AG_vars`, `AG_var1/2/3…`) supports 1–N grouping
  factors; the code generation branches on how many `resultsBy`
  groupings are present in `AnalysisGroupings`.
- **`n_group_cols` determination** — the number of `group[n]` columns a
  method produces differs from `num_grp` when the last grouping goes to
  `variables=` instead of `by=`. This is determined by
  `.n_group_cols_from_template()` in `readARS.R`, which checks which
  valueSource types (`by_vars`, `strata_vars`, `by_listc`) appear in
  parameters whose placeholder tokens are actually present in the
  method’s code template. Never check the parameter table alone — it can
  contain spurious rows whose placeholder tokens are absent from the
  template (false positives). Never check the generated code string —
  the runtime-resolved values won’t match the placeholder names.
  **Practical consequence**: `by_stmt` resolves to `n_group_cols = 0`
  (no group stamping, no `group1_groupingId` etc. in the ARD). Any
  method that must emit CDISC-compliant group metadata columns must use
  `by_listc` (or `by_vars`/`strata_vars`) — not `by_stmt`.
- **xlsx multi-value cells (#213)** — the xlsx representation keeps an
  `IN`/`NOTIN` value list in ONE cell separated by `" | "` (TFL Designer
  / `excel2ars.py`;
  [`ars_xlsx_to_json()`](https://clymbclinical.github.io/siera/reference/ars_xlsx_to_json.md)
  splits on `" | "` too). Always split with `.split_xlsx_values()`
  (`R/DataSubsets.R`), which trims each value; a hand-rolled
  `strsplit(gsub("\|", ",", x), ",\s*")` keeps the blank BEFORE the
  separator (`"POSSIBLE "`) and silently matches nothing (shipped
  `ARD_Out14-3-1-1.R` under-counted related TEAEs 23/50/49 vs 43/70/72).
  Used by the data-subset IN/NOTIN branches, `.generate_groupid_code()`
  and `.ag_group_conditions()`. Tests must use the real `" | "`
  convention, not `"A|B"` (the old tests did, which is why it slipped
  through).
- **`group_condition_value` in JSON is a list-column** — jsonlite always
  returns `condition.value` as a list, even for single-element EQ
  arrays. The JSON parser must call
  `tidyr::unnest(tmp_AG, cols = "group_condition_value")` after building
  `tmp_AG` to expand IN/NOTIN multi-value conditions (one row per value,
  `group_id` repeated) and collapse single-value list elements to plain
  character. Use a quoted string in `cols=` to avoid R CMD check “no
  visible binding” NOTE. The same holds for
  **`DataSubsets$condition_value`** (not unnested): any code that
  touches it must work per element —
  [`unlist()`](https://rdrr.io/r/base/unlist.html) it before string ops.
  Calling
  [`stringr::str_trim()`](https://stringr.tidyverse.org/reference/str_trim.html)
  (or
  [`as.character()`](https://rdrr.io/r/base/character.html)/[`paste()`](https://rdrr.io/r/base/paste.html))
  on the list element deparses a multi-value IN/NOTIN into one
  `'c("A", "B")'` string, so the filter silently matches nothing (#211:
  the single-row branch of
  [`.generate_data_subset_code()`](https://clymbclinical.github.io/siera/reference/dot-generate_data_subset_code.md);
  live in eTFL t06 `Dss_67`/An_47, now asserted against an independent
  recount — its reference is the first-record-per-subject defect).
- **`_level` columns and `bind_rows` type conflicts** — cards returns
  `variable_level` as a list-of-NULLs for continuous analyses and as
  character for categorical ones. When combined with `bind_rows`, this
  creates list-type columns containing “NULL” strings. Fix: generate a
  per-df
  `mutate(across(matches("_level$"), vapply(..., function(v) if(is.null(v)) NA_character_ else as.character(v), character(1L))))`
  block before the final `bind_rows`. Do NOT use
  `across(where(is.list), as.character)` — that converts the numeric
  `stat` list column to character, breaking downstream
  [`round()`](https://rdrr.io/r/base/Round.html) calls.
- **CDISC ARD compliance** — each ARD row must carry: `AnalysisId`,
  `operationid`, and per-resultGroup: `group[n]_groupingId` + either
  `group[n]_groupId` (pre-defined groups, via `case_when` on
  `group[n]_level`) or `group[n]_groupValue` (data-driven groupings).
  See `.generate_groupid_code()` in `readARS.R`.
- **Population frames (#197)** —
  [`.generate_population_code()`](https://clymbclinical.github.io/siera/reference/dot-generate_population_code.md)
  derives populations from metadata, never from an analysis’s position
  in the output (the old code gave only `j == 1` a population and picked
  the merge partner via `anas[3, ]`, so analyses 2..n ignored their own
  `analysisSetId` and outputs with \<3 analyses aborted). Rules:
  - **One frame pair per distinct `analysisSetId`** in the output.
  - **Subject-level vs record-level:** an analysis reads the
    subject-level `df_poptot` iff every dataset it *touches* equals the
    set’s `condition_dataset`. Touched datasets are its groupings’
    `groupingDataset`, its subset’s `condition_dataset`, and its own
    `dataset` **unless `variable == "USUBJID"`**. That exception is
    essential: every eTFL AE/LB/VS bigN declares
    `dataset = ADAE/ADLB/ADVS` with `USUBJID`. Otherwise the analysis
    reads the merged record-level `df_pop`, built on its own single
    foreign dataset; two foreign datasets → `cli_abort`.
  - **Naming:** a single set keeps `df_pop`/`df_poptot`. With multiple
    sets the frames become `df_poptot__<setId>`, and when one set merges
    onto several datasets the merged frames become `df_pop__<DS>`.
  - **Templates:**
    `.generate_analysis_method_section(population_frame =)` rewrites
    `\bdf_poptot\b` in population-based templates
    (RD/Fisher/predefined-group) to the analysis’s own set frame.

  Verified against all 318 analyses in the eTFL + bundled fixtures:
  merge outputs are byte-identical to pre-#197. ADSL-only outputs only
  rename `df2_X <- df_pop` → `df_poptot`; that is identical data, and
  the owner accepted the churn. Out of scope / still open: analysis sets
  defined by `compoundExpression` or IN/NOTIN are not parsed (Atlas B3).
- **Filter-less analysis sets (#200)** — an `analysisSets` entry with
  neither `condition` nor `compoundExpression` (e.g. “All Subjects”) is
  valid ARS and means “every subject, unfiltered”. Previously jsonlite
  dropped the `condition.*` columns entirely when **no** set had a
  condition, and the resolver aborted with “object ‘condition_dataset’
  not found”. Now:
  - **Metadata:** `R/metadata.R` always pads
    `condition_dataset/variable/comparator` (NA), `condition_value`
    (`list(NULL)`) and `compoundExpression_logicalOperator` (NA) via a
    `set_filter_col()` helper (base `%||%` is avoided — Depends is R \>=
    4.1).
  - **Resolver:**
    [`.resolve_analysis_set()`](https://clymbclinical.github.io/siera/reference/dot-resolve_analysis_set.md)
    returns `filter = ""` (not `NULL`) for a filter-less set. **`NULL` =
    unfiltered fallback, never merged; `""` = filter-less but
    merge-capable** —
    [`.generate_population_code()`](https://clymbclinical.github.io/siera/reference/dot-generate_population_code.md)
    emits `df_pop <- ADSL |> merge(...)` / `df_poptot = ADSL` with no
    [`dplyr::filter()`](https://dplyr.tidyverse.org/reference/filter.html).
    Partial conditions keep the “missing condition …” warning, and a set
    with a `compoundExpression_logicalOperator` is **not** treated as
    filter-less (compound sets are still unparsed, Atlas B3).
  - **Dataset choice:** ADSL when any of the set’s analyses
    (`set_datasets`) is on ADSL, else the first analysis’s dataset; if
    that non-ADSL dataset must then be merged onto others, a `cli_warn`
    (“none of its analyses is on ADSL”) flags it.
- **Pre-defined groupings as ARS-ordered factors (#203, default
  `readARS(predefined_zero_fill = TRUE)`, one-release opt-out)** — for
  `dataDriven: false` groupings the ARS determines the ARD row set.
  Right after the data-subset code, `.generate_derived_grouping_code()`
  (`R/DerivedGrouping.R`) rewrites each eligible grouping variable **in
  place** on `df2_<id>`:
  `VAR = factor(case_when(<conditions>), levels = c(<declared, ARS order>))`
  then `filter(!is.na(VAR))`. {cards} completes unobserved factor levels
  in `by=`/`variables=` (NOT `strata=` — known gap), giving zero rows.
  It reuses `.ag_group_conditions(level_fun = .derived_group_level)`.
  **Level = the condition value of a single-value EQ group** (so
  treatment `group1_level` stays `Placebo`, not the display name
  `"Placebo \n(N=XX)\nn (%)"`); **an IN group collapses to its group
  name**. The rewrite is in place, not to a new `_grp` column, on
  purpose: the denominator analysis’ `df2_<DEN>` and `df_poptot` keep
  joining on the same column names. Eligibility
  (`.derived_grouping_plan()`): active grouping (`k <= num_grp`),
  pre-defined with groups, template uses a generic token
  (`by_vars/strata_vars/by_listc/by_list/distinct_list/by_stmt`),
  template NOT population-based (`df_poptot`), template not already
  using `AG_var<k>_group_*`, grouping variable neither in the analysis’
  own data-subset conditions (`.data_subset_variables()`) nor in its
  analysis set’s condition (`.analysis_set_variables()`; a population
  restricted on the grouping variable, e.g. “treated subjects”, excludes
  groups on purpose and must not get them back as zero rows). Blocked
  groupings (any group not EQ/IN, a condition on another variable,
  duplicate levels, or **overlapping value sets** — a `Total` group
  defined as `IN` over the arms passes the comparator and level checks
  but a first-match `case_when` would leave it at zero, so
  `.derived_grouping_blocker()` rejects any value shared by two groups)
  come back in `attr(, "blocked")` and are warned **once per grouping
  per readARS() call** (`.warn_blocked_groupings()`); fixtures trigger
  it a lot (overlapping `Overall`/`Total` `NE ''` arm groups in
  exampleARS_1/2/7, TRTDURM `GT`/`LE` bands, AGEGR1N groupings
  conditioned on AGEGR1). Stamping: `stamp_derived` is threaded to both
  generators → `.grouping_stamp_spec(derived = TRUE)` maps the factor
  levels to group ids. **Factor-code gotcha fixed here:** cards returns
  `group[n]_level` as a list of factors and
  [`as.character()`](https://rdrr.io/r/base/character.html) on that list
  gives the integer codes; this only “worked” because `TRT01AN` 1/2/3
  equal their codes. Fixes: `.level_labels()` in
  [`ars_stamp()`](https://clymbclinical.github.io/siera/reference/ars_stamp.md),
  and `code_listcoerce` before `code_groupid` in the expanded style.
  **Fixture/data mismatches surface as stubs:** exampleARS_4 declares
  ASEX `Male/Female` (data `F/M`) and exampleARS_2 declares paediatric
  age bands, so every record is undeclared → empty df2 → empty-data
  stub; those value tests pass `predefined_zero_fill = FALSE`.
  **Templates must keep the factor:** every eTFL `n (%)` template
  (`Mth_03`/`03a`/`03b`) originally ran
  `across(everything(), as.character)` on its input (and on the
  `count()`ed denominator), which silently turned the factor back into
  text, so those tables got no zero rows and no ARS order (an earlier
  version of this note wrongly said eTFL rows were unchanged “because
  all arms are observed”). The coercions were removed from the 9
  `testdata/etfl/metadata/*-siera.json` files (raw-text edit, one line
  per method); t06 An_31/35/37/45, t07 An_73-76, t09 An_66/68 and t12
  An_59/61 now match the reference row-for-row, asserted by
  `.expect_npct_rows_match()` (helper-etfl.R) - `.cmp_n_pct()`
  inner-joins and never noticed missing rows. **Empty subsets zero-fill
  too (always_compute):** an analysis with any derived grouping drops
  the empty-data guard:
  `.generate_analysis_method_section(always_compute = any(derived))`
  wraps the template as
  `df3 <- NULL; df3 <- tryCatch({<template>; df3}, error = function(e) { if (nrow(df2) != 0) stop(e); NULL }); if (nrow(df2) == 0 && NROW(df3) == 0) df3 <- NULL` -
  so an empty subset yields declared zero rows, a template that cannot
  compute on 0 rows (or returns none, e.g. the eTFL templates’ own
  tryCatch) falls back to the stub, and errors WITH data still
  propagate. The swallowed error is re-signalled as a base
  [`warning()`](https://rdrr.io/r/base/warning.html) naming the
  analysis, method and
  [`conditionMessage()`](https://rdrr.io/r/base/conditions.html), so a
  defective template (missing package, typo, unresolved
  `df2_denomanaidhere`) cannot pass silently as a stub; tests that
  source generated scripts already
  [`suppressWarnings()`](https://rdrr.io/r/base/warning.html). The
  message is the same whether the template genuinely cannot run on 0
  rows or is broken — the
  [`conditionMessage()`](https://rdrr.io/r/base/conditions.html) is what
  tells them apart — so the bundled exampleARS\_\* fixtures (character
  `dummy`, empty subsets from their fixture/data mismatches) now warn
  once per empty analysis when sourced; an exampleARS run with every
  analysis stubbed is exactly the situation that should be loud. The
  blocker also rejects a group with no condition value (the resolver
  would skip it), so plan and resolver agree. The generated factor block
  records `nrec_<id> <- nrow(df2_<id>)` before the rewrite and warns
  (base [`warning()`](https://rdrr.io/r/base/warning.html), naming the
  analysis and groupings) when a NON-empty subset is left with 0
  records: dropping some records is expected (values outside the
  declared groups), dropping all of them means the declared values do
  not match the data (exampleARS_4’s `Male`/`Female` vs `F`/`M`, \#239)
  and the zero rows that follow would otherwise be silent.
  `.group_value_condition()` treats the literal string `"NA"` (a blank
  xlsx cell) as a blank, like
  [`.generate_data_subset_condition()`](https://clymbclinical.github.io/siera/reference/dot-generate_data_subset_condition.md)
  does. Expanded style stamps ids with `if (!is.null(df3))` and the
  group stamp with `if ('group1_level' %in% names(df3))`
  (`.generate_groupid_code(always_compute =)`). Population-based
  templates are unaffected (already unguarded; `always_compute` is
  forced FALSE for them). **Gotcha:** `dummy`-pattern templates fail
  inside cards on 0 rows with “Column "dummy" is all missing and cannot
  be tabulated” (only factor/logical columns may be all-missing), so the
  counting column must be `dummy = factor('dummyvar')` - done in library
  `02_categorical_summary` (+ METHODS.md/method-library.json
  regenerated, demo re-synced via its data-raw script, a one-line diff)
  and in the eTFL `Mth_00_1`/`Mth_03`/`Mth_03b` metadata. The bundled
  exampleARS\_\* fixtures keep the character dummy (unchanged: they stub
  on empty subsets, as before). Result: t06 An_33/39/41/43, t07 An_77
  and ex-t05 An_28_5 (empty subsets) now match the reference zero rows
  too; the demo AE output grows 31 -\> 51 rows. Tests:
  `test-derived-grouping.R` (plan/blocker/codegen units + an end-to-end
  run on a jsonlite-modified exampleARS_4 with an absent group, an IN
  sex group and an IN treatment group, compared across both code
  styles).
- **Empty-data guard** — generated method code is wrapped in
  `if(nrow(df2_<analysisid>) != 0){ ... } else { df3_<analysisid> = data.frame(AnalysisId, MethodId, OutputId) }`
  (see
  [`.generate_analysis_method_section()`](https://clymbclinical.github.io/siera/reference/dot-generate_analysis_method_section.md)
  in `AnalysisMethods.R` ~L94/L135 and `.generate_groupid_code()` in
  `readARS.R` ~L495). When a data subset is empty the cards call is
  skipped and only a stub row (no statistics) is emitted. This is
  correct for n/continuous (“no data → no stats”). **\#156 fix
  (population-based bypass):** methods whose template references
  `df_poptot` compute over the full population (e.g. risk differences
  via `prop.test` on a flag joined onto `df_poptot`) and stay valid on
  an empty `df2` — a 0-event RD must yield `RD = 0`, `CI = [0, 0]`, not
  a stub/NA.
  [`.generate_analysis_method_section()`](https://clymbclinical.github.io/siera/reference/dot-generate_analysis_method_section.md)
  sets
  `population_based <- grepl("df_poptot", template_code, fixed = TRUE)`
  and, when true, drops all three `nrow(df2)!=0` guards (the body wrap,
  the df3 identifier-stamp `if/else`, and — via the `population_based`
  arg threaded into `.generate_groupid_code()` — the group-stamp wrap).
  `population_based` is returned in the method-section result list. The
  non-empty path is unchanged: the guard only ever affected the empty
  case. `prop.test(c(0,0), c(n1,n2), correct = FALSE)` returns
  estimate/CI all `0`, matching the CDISC `fda-ae-t06 An_34` reference.
- **Dataset-JSON export** (`output_format = "datasetjson"`, issue \#160)
  — appends a self-contained block (built by
  `.generate_datasetjson_code()` in `R/DatasetJSON.R`) to each generated
  `ARD_<Output>.R`. The block runs *at script runtime* (not generation
  time) because the ARD’s column set is only known after sourcing; it
  introspects `names(ARD)`, derives Dataset-JSON column metadata, and
  writes `ARD_<Output>.json` beside the script via the optional
  [datasetjson](https://atorus-research.github.io/datasetjson/) package
  (Suggests, guarded with
  [`requireNamespace()`](https://rdrr.io/r/base/ns-load.html) in the
  emitted code — absent package → message, not error). Two runtime
  gotchas it handles: (a) the ARD carries **four
  [cards](https://github.com/pharmaverse/cards) list-columns** (`stat`,
  `fmt_fun`, `warning`, `error`) that must be flattened to atomic —
  `stat`→numeric, the rest→character; (b) variable **labels** use a
  built-in dictionary for siera +
  [cards](https://github.com/pharmaverse/cards) vocabulary plus a
  `group[n]_(groupingId|groupId|groupValue|level)` regex, falling back
  to the raw name for data-driven ADaM columns
  (incl. `res`/`pattern`/`disp` from the formatted-result block, which
  runs *before* this one so `fmt_fun`/`fmt_fn` never reach the JSON).
  **Label overrides (#165):**
  `readARS(column_labels = c(<col> = "<label>"))` is shape-validated at
  generation time by `.check_column_labels()` (named, non-empty, unique
  names, no NA → `cli_abort`; supplied without
  `output_format = "datasetjson"` → `cli_warn` + ignored), then
  [`deparse()`](https://rdrr.io/r/base/deparse.html)’d into the block as
  `.ds_label_overrides`, consulted *first* in `.ds_label_for()` (before
  the dictionary, so built-in labels can be reworded). Whether a name is
  a real ARD column can only be known at runtime, so the emitted block
  issues a base [`warning()`](https://rdrr.io/r/base/warning.html) for
  unmatched names and still writes the file. With no overrides nothing
  extra is emitted, so the default block is byte-identical to pre-#165.
  User guide: vignette `datasetjson-export.Rmd` (#164). **Gotcha:** in
  this environment, Bash heredocs (`cat <<'EOF'`, even quoted) collapse
  `\\` to `\`, so R test code with regex escapes like `"\\.R$"` gets
  corrupted — write/edit such code with the Write/Edit tools.
- **Formatted results (`res`/`pattern`/`disp`, issue \#167)** — every
  generated script ends with a self-contained “Format results per ARS
  resultPattern” block built by `.generate_formatted_result_code()` in
  `R/FormattedResult.R` (appended in `readARS.R` right after the
  `bind_rows` combine, *before* the optional Dataset-JSON block; this
  replaced the old dead `code_pattern` block, \#191). At runtime it adds
  `res` (the `stat` list-column flattened to numeric — also handles a
  plain numeric `stat`), `pattern` (via `left_join` on an `.op_patterns`
  lookup embedded at generation time from
  `AnalysisMethods$operation_id`/`operation_resultPattern` — deduped,
  NA/blank patterns dropped) and `disp` (formatted by
  `.format_ars_result(value, pattern)`, which is
  [`deparse()`](https://rdrr.io/r/base/deparse.html)’d into the script
  so the package function stays the single source of truth and the
  formatting block itself needs no siera at runtime; note wrapped-style
  scripts do call
  [`siera::ars_stamp()`](https://clymbclinical.github.io/siera/reference/ars_stamp.md)
  elsewhere, \#206). Formatting rules: decimals = count of `X` after the
  `.`; the X-run is replaced preserving prefix/suffix (`(N=XX)`,
  `( XX.X)`); a no-X pattern like `(N=)` gets the number inserted before
  the trailing `)`; [cards](https://github.com/pharmaverse/cards)
  proportions (`stat_name == "p"`, 0–1 scale) are ×100 before formatting
  (p-values `"p.value"` are not); `res` itself stays the raw stat.
  **Rounding = half-away-from-zero (SAS `ROUND()` convention), NOT R’s
  default round-half-to-even** —
  `sign(v) * trunc(abs(v)*10^dec + 0.5 + sqrt(.Machine$double.eps)) / 10^dec`
  (the `+ sqrt(eps)` fuzz fixes unrepresentable exact halves like
  `1.005`→`1.01`). Owner-mandated (post-merge direct-to-main) so `disp`
  matches the SAS-generated reference tables siera is validated against;
  `res` (raw numeric) is untouched. Changing `.format_ars_result` means
  **regenerating the two `inst/script/` examples** (the function is
  [`deparse()`](https://rdrr.io/r/base/deparse.html)’d into each
  script). Stub rows / ARDs without `stat`/`operationid`/`stat_name`
  columns are guarded (NA results). `fmt_fun`/`fmt_fn` are dropped via
  `select(-any_of(...))`. Tests: `test-formatted-result.R` (formatter
  units, generator branches, runtime eval on stub ARDs, sourced-script
  integration).
- **ADaM input format (CSV, XPT or Dataset-JSON; issues \#161, \#192)**
  — `adam_path` may hold CSV (`.csv`), SAS transport (`.xpt`) or CDISC
  Dataset-JSON (`.json`) ADaM files; siera picks the reader **per
  dataset at generation time** from the extension found on disk (no
  [`readARS()`](https://clymbclinical.github.io/siera/reference/readARS.md)
  argument).
  [`.generate_one_adam_read()`](https://clymbclinical.github.io/siera/reference/dot-generate_one_adam_read.md)
  in `R/loadADaM.R` resolves the file: it prefers an exact-case match,
  else does a **case-insensitive**
  [`list.files()`](https://rdrr.io/r/base/list.files.html) lookup (real
  submission files are lower-case like `adsl.xpt` while ARS names
  datasets upper-case `ADSL`), and emits the real on-disk path.
  `.csv`→[`readr::read_csv()`](https://readr.tidyverse.org/reference/read_delim.html),
  `.xpt`→[`haven::read_xpt()`](https://haven.tidyverse.org/reference/read_xpt.html),
  `.json`→[`datasetjson::read_dataset_json()`](https://atorus-research.github.io/datasetjson/reference/read_dataset_json.html);
  **precedence is CSV \> XPT \> JSON when several exist**; when none
  exists it falls back to the conventional `<dataset>.csv` path (so
  example/placeholder
  [`tempdir()`](https://rdrr.io/r/base/tempfile.html) folders still
  generate csv code, keeping old tests/examples green). `haven` and
  `datasetjson` are in Suggests and the emitted calls are
  namespace-qualified — no
  [`library()`](https://rdrr.io/r/base/library.html) call is generated
  for either, so scripts that don’t use those formats don’t require the
  packages. Dataset-JSON content is validated by
  [`datasetjson::read_dataset_json()`](https://atorus-research.github.io/datasetjson/reference/read_dataset_json.html)
  when the generated script runs, not at generation time. The object on
  the LHS is always the metadata dataset name regardless of the file’s
  case. No collision with the `output_format = "datasetjson"` ARD
  export: resolution only looks for `<dataset>.json`, while exports are
  named `ARD_<OutputId>.json`.
- **`code_style` /
  [`ars_stamp()`](https://clymbclinical.github.io/siera/reference/ars_stamp.md)
  (issue \#206, PR1)** —
  `readARS(code_style = c("wrapped","expanded"))`, default `"wrapped"`
  (strict validation like `output_format`: NULL→default, length 1, exact
  match). In *wrapped* style each analysis ends with one
  `siera::ars_stamp(df3_<id>, analysis_id=, method_id=, output_id=, groupings = list(siera::ars_grouping(...)))`
  call (one arg per line, trailing ARS-JSON-path comments) replacing the
  identifier `mutate`, the per-grouping `case_when` and the `_level`
  `vapply` coercion; the method body becomes
  `df3_<id> <- NULL; if (nrow(df2_<id>) != 0) {<template>}`
  (population-based templates drop the guard) and `ars_stamp(NULL, …)`
  returns the same `data.frame` stub row the old `else` branch built.
  *Expanded* style is the previous generator, byte-identical, kept for
  readers who want plain dplyr / no runtime siera dependency.
  **Generated wrapped scripts therefore call `siera::` at runtime.**
  Pieces: `R/ars_stamp.R` (exports + `.stamp_grouping_cols()`),
  `.grouping_stamp_spec()` + `.escape_single_quote()` in `R/readARS.R`
  (shared by BOTH generators so group-id lookups agree by construction;
  its former `file_ext` xlsx `IN`-cell split was removed in \#179 —
  multi-value `IN` now always arrives unnested, and the converter’s
  tolerant pipe split + trim replaced the old trimming —
  `Common_Safety_Displays_cards.xlsx` writes `"65-80 | >80"`, and the
  `",\\s*"` split used elsewhere would keep `"65-80 "` and never match.
  This split moved here from \#204’s `.generate_groupid_code()` when
  \#209 was merged with main), `.generate_stamp_code()` (uses
  `n_group_cols` from `.n_group_cols_from_template()` unchanged — so
  Big-N with one `by_vars` grouping still stamps **no** group columns,
  in both styles; known gap, candidate follow-up), and a `code_style`
  arg on
  [`.generate_analysis_method_section()`](https://clymbclinical.github.io/siera/reference/dot-generate_analysis_method_section.md)
  (default `"expanded"` so unit tests of the expanded internals stay
  valid;
  [`readARS()`](https://clymbclinical.github.io/siera/reference/readARS.md)
  passes its value). **Acceptance gate = parity:**
  `test-code-style-parity.R` generates every runnable `inst/extdata`
  JSON example in both styles (incl. the documentRef variant), sources
  them and `expect_identical()`s the final `ARD` and each `df3_*` (after
  dropping the cards `fmt_fun` closure column — closures differ per run,
  so even two *expanded* runs are not
  [`identical()`](https://rdrr.io/r/base/identical.html) on it); eTFL
  t06 + t13 parity via the `code_style` arg of `.run_etfl_pipeline()`
  (which defaults to wrapped, so the whole 12-table eTFL regression
  validates wrapped style). An output whose *expanded* script cannot run
  locally (missing ADaM such as `ADLB.csv`, or the local cards
  0.8.1/cardx 0.2.4 mismatch breaking `ard_stats_aov` in Out14-1-1) is
  skipped rather than compared. A method with no R template yields a
  stub in wrapped style (expanded errors). Regenerating the two
  `inst/script/` examples after changing the stamp/method layout is
  required. PR2/PR3 (stat wrappers
  `ars_count/ars_categorical/ars_summary`, cardx/risk-difference
  wrappers + library template rewrite) are planned in the same issue.
- **Internal functions** are prefixed with `.`
  (e.g. `.read_ars_metadata`). Only eight symbols are exported:
  `readARS`, `ARS_example`, `ARD_script_example`, `ars_xlsx_to_json`,
  `method_library` (accessor for the bundled `inst/method-library`
  templates), `ars_stamp`, `ars_grouping` (runtime helpers called by
  generated scripts, \#206), `%>%`.
- **[`ars_xlsx_to_json()`](https://clymbclinical.github.io/siera/reference/ars_xlsx_to_json.md)
  (issue \#178)** — R-native reimplementation of CDISC’s Python
  `excel2ars.py`; a faithful *whole-workbook* Excel→JSON converter (all
  ARS sheets, not just the ~9 siera consumes: `about`/`studyInfo`,
  content lists, categorizations, terminology/reference docs,
  sets/groupings/subsets/methods/analyses, global display sections,
  outputs/displays, plus `AnalysisResults`, document refs + pageRefs,
  and controlled-vs-sponsor term dispatch). Lives entirely in the
  **metadata/serialisation layer** (`R/ars_xlsx_to_json.R`) — no change
  to `readARS.R`/`AnalysisMethods.R`. Serialises with
  `jsonlite::toJSON(auto_unbox=TRUE)` via `.x2a_json_text()`; the
  workbook-to-list builder is `.x2a_build()` (shared with the deprecated
  readARS xlsx path); internal builders prefixed `.x2a_*`. **Multivalued
  ARS slots are ALWAYS JSON arrays** (`.x2a_split()` returns a list even
  for one value): a scalar-for-one/array-for-many mix made jsonlite
  simplify the same field to different column types and broke the JSON
  reader on `Common_Safety_Displays_cards`. The JSON reader also
  tolerates that mix from other tools: `.as_value_list()`
  (`R/metadata.R`) makes every data-subset `condition_value` a
  list-column at all three binding points (#217). `.x2a_split()` splits
  on `|` with optional surrounding whitespace and trims each value
  (never on commas) — this fixes \#213. `OutputFiles` falls back to an
  `id` owner column (older TFL Designer layout) and skips ownerless
  rows. **Detail standard = match excel2ars.py** (its fidelity is the
  ceiling); the one deliberate extra is reading `About`/`StudyInfo`
  (excel2ars.py skips them). **Controlled-term enums** (`.x2a_enums`:
  OperationRole/AnalysisReason/AnalysisPurpose/OutputFileType) are
  mirrored from the ARS LinkML model and must be re-synced on ARS
  version bumps. **Test oracle** (`test-ars-xlsx-to-json.R`): converted
  JSON generates the same ARD scripts as the committed JSON twin
  (exampleARS_2/3/5/6, Common_Safety_Displays_cards) after normalising
  timestamp/blank lines; exampleARS_2 differs only in the “Overall”
  group literal (blank xlsx cell gives `'NA'` vs the hand-written twin’s
  `''`). `exampleARS_3.json` and `Common_Safety_Displays_cards.json` ARE
  converter output (#179); the old, different `exampleARS_3.json`
  (dynamic opid templates) now lives at `exampleARS_7.json`. A
  denominator `analysisId` with no relationship id is dropped, as
  excel2ars.py does; the one fixture row like that (exampleARS_3 An_14)
  was repaired in \#179 (NUM = An_14, DEN = An_02), because dropping it
  left `df2_denomanaidhere` in the generated script. **Deprecated
  (#179)**: warns class `siera_deprecated_xlsx` on every call; removed
  together with xlsx input in Phase 2. Advanced branches
  (results/docrefs/sponsor terms/output files/DocumentRef code) are
  covered by a synthetic `openxlsx`-built workbook (openxlsx added to
  Suggests). NEWS entry deferred to next version bump.
- **`opidNhere` tokens are declared as `operation_N` parameters in every
  method-library method (issue \#183)** — the `opidNhere` token family
  (which stamps the ARD `operationid` column) is resolved only by the
  declared-parameter loop in
  [`.generate_analysis_method_section()`](https://clymbclinical.github.io/siera/reference/dot-generate_analysis_method_section.md);
  there is no pattern/fallback substitution. Originally the bundled
  `method-library.json` methods declared no `operation_N` parameters
  (the family was meant to be derived implicitly from each method’s
  `operations`), so documentRef-resolved library methods leaked literal
  `opid1here`… into generated scripts/ARDs. **Fix (owner decision: keep
  the library standalone/explicit rather than add an implicit
  derivation):** every source `inst/method-library/<NN_key>/method.json`
  now declares one parameter per `opidNhere` token used in its
  `template.R`, mapping `opidNhere → operation_N` (label `op id N`,
  description referencing the operation). `operation_N` resolves to the
  method’s own operation ids (in `order`) via
  `all_value_sources <- c(operations_named, value_sources)`, so the
  existing declared loop substitutes real ids. The generated catalog
  (`method-library.json`) and `METHODS.md` carry the params (renderer
  copies `m$parameters` verbatim — regenerate both after editing any
  `method.json`). **Drift guard:** `test-method-library.R` asserts (a)
  every `opidNhere` token in a template has a matching declared param
  (via the “no unknown tokens” test — `opidNhere` is no longer treated
  as an internal token) and (b) the declared opid params are exactly the
  tokens present, each mapping `opidNhere → operation_N` (dedicated
  “every opidNhere token is declared” test). So adding an operation/opid
  token without its parameter fails CI. Manifest valueSource validation
  accepts the `operation_N` family via
  [`.operation_value_source_pattern()`](https://clymbclinical.github.io/siera/reference/dot-operation_value_source_pattern.md)
  (`R/value_sources.R`). eTFL-style metadata and `exampleARS_5`’s
  manifest already declared these params, so they were unaffected all
  along.

## Coding standards (pharmaverse / admiral style)

- **Tidyverse over base R**: use `dplyr`, `tidyr`, `stringr`; pipe with
  `|>` (prefer native pipe over `%>%`).
- **cli for output**:
  [`cli::cli_abort()`](https://cli.r-lib.org/reference/cli_abort.html)
  not [`stop()`](https://rdrr.io/r/base/stop.html),
  [`cli::cli_warn()`](https://cli.r-lib.org/reference/cli_abort.html)
  not [`warning()`](https://rdrr.io/r/base/warning.html),
  [`cli::cli_inform()`](https://cli.r-lib.org/reference/cli_abort.html)
  not [`message()`](https://rdrr.io/r/base/message.html).
- **Fail fast**: check arguments early with
  [`is.na()`](https://rdrr.io/r/base/NA.html),
  [`nchar()`](https://rdrr.io/r/base/nchar.html),
  [`is.null()`](https://rdrr.io/r/base/NULL.html) guards; emit errors
  pointing at the bad input.
- **No global state**: all inputs must be explicit arguments; no reads
  from or writes to global objects.
- **Function naming**: internal helpers prefixed with `.`
  (e.g. [`.generate_population_code()`](https://clymbclinical.github.io/siera/reference/dot-generate_population_code.md));
  exported functions in camelCase
  (e.g. [`readARS()`](https://clymbclinical.github.io/siera/reference/readARS.md),
  [`ARS_example()`](https://clymbclinical.github.io/siera/reference/ARS_example.md)).
- **Comments**: explain the *why*, not the *what*; section markers end
  with `----` for RStudio outline (e.g. `# Load ADaMs ----`).

## ADaM dataset conventions

siera reads ADaM datasets to generate loading code and resolve variable
references.

### Common datasets

| Dataset   | Contents                                                 |
|-----------|----------------------------------------------------------|
| `ADSL`    | One row per subject; demographics, treatment arms, flags |
| `ADAE`    | Adverse events (one row per event)                       |
| `ADVS`    | Vital signs parameters                                   |
| `ADLB`    | Laboratory parameters                                    |
| `ADEX`    | Exposure                                                 |
| `ADEXSUM` | Exposure summary                                         |

### Key variable conventions

| Variable                   | Meaning                                      |
|----------------------------|----------------------------------------------|
| `STUDYID` / `USUBJID`      | Study and unique subject identifiers         |
| `PARAMCD` / `PARAM`        | Parameter code / label (long datasets)       |
| `AVAL` / `AVALC`           | Analysis value (numeric / character)         |
| `TRT01P` / `TRT01A`        | Planned / actual treatment (period 1)        |
| `AVISIT` / `AVISITN`       | Analysis visit (character / numeric)         |
| `SAFFL` / `ITTFL`          | Safety / ITT population flags (`"Y"` / `""`) |
| `--FL` suffix              | Flag variables (Y/blank pattern)             |
| `--DT` / `--DTM` / `--DTC` | Date / datetime / character date variables   |

ARS `analysisSets` map to ADaM flag variables
(e.g. `ADSL.SAFFL EQ "Y"`); siera translates these into
[`dplyr::filter()`](https://dplyr.tidyverse.org/reference/filter.html)
calls. When `dataDriven: true`, groups are discovered from ADaM data at
runtime.

## Pharmaverse ecosystem context

| Package | Role |
|----|----|
| [admiral](https://pharmaverse.github.io/admiral/) | ADaM dataset creation (upstream of siera) |
| [cards](https://github.com/pharmaverse/cards) | ARD computation (`ard_tabulate()`, `ard_summary()`, etc.) |
| [cardx](https://github.com/pharmaverse/cardx) | Extended ARD statistics (models, tests) |
| [gtsummary](https://github.com/ddsjoberg/gtsummary) | TFL rendering from ARDs |
| [admiraldev](https://pharmaverse.github.io/admiraldev/) | Development utilities for pharmaverse packages |

siera sits between ARS metadata and
[cards](https://github.com/pharmaverse/cards) — it generates the
`cards`-based R code a statistician would otherwise write by hand.

## GitHub API access

`gh` CLI is **not installed** on this machine. Use the GitHub REST API
directly via PowerShell instead.

**Step 1 — retrieve the stored token** (Git Credential Manager holds a
GitKraken OAuth token):

``` powershell
$token = (printf "protocol=https\nhost=github.com\n" | git credential fill | Select-String "^password=").ToString().Replace("password=","").Trim()
```

Or retrieve it once and reuse in the session:

``` bash
# in Bash tool
printf "protocol=https\nhost=github.com\n" | git credential fill
# copy the password= line value
```

**Step 2 — set up headers**:

``` powershell
$token   = "gho_..."   # from step 1
$headers = @{ Authorization = "token $token"; Accept = "application/vnd.github.v3+json" }
$repo    = "clymbclinical/siera"
```

**Common operations:**

``` powershell
# Create an issue
$body = @{ title = "..."; body = "..." } | ConvertTo-Json
Invoke-RestMethod -Uri "https://api.github.com/repos/$repo/issues" -Method Post -Headers $headers -Body $body -ContentType "application/json"

# Create a PR
$body = @{ title = "..."; head = "branch-name"; base = "main"; body = "..." } | ConvertTo-Json
Invoke-RestMethod -Uri "https://api.github.com/repos/$repo/pulls" -Method Post -Headers $headers -Body $body -ContentType "application/json"

# List open issues
Invoke-RestMethod -Uri "https://api.github.com/repos/$repo/issues?state=open" -Headers $headers

# Get a specific issue
Invoke-RestMethod -Uri "https://api.github.com/repos/$repo/issues/139" -Headers $headers
```

The token is an OAuth token (`gho_` prefix) stored in Windows Credential
Manager by GitKraken. It has repo scope and works for all standard
issue/PR/label operations.

**Authoring PR/issue body files — do NOT use `/tmp` heredocs.** In the
Bash tool a `cat > /tmp/pr.md <<'EOF' … EOF` heredoc followed by reading
that file in the *same* compound command intermittently fails with
`FileNotFoundError: /tmp/pr.md` (the Git Bash `/tmp` mount is unreliable
across the tool boundary), which then 422s the GitHub API with an
empty/`nil` body. **Robust pattern:** write the body with the **Write
tool** to the session scratchpad (an absolute Windows path), then pass
that path to `python`/`curl`/PowerShell. Build the JSON payload with
`python -c "import json; print(json.dumps({...,'body':open(r'<abs path>',encoding='utf-8').read()}))"`
and POST with `curl`. To **create** a PR send
`title`/`head`/`base`/`body`; if the branch already has an open PR the
create call 422s with “A pull request already exists” — fetch it via
`GET /pulls?head=clymbclinical:<branch>&state=open` and **PATCH**
`/pulls/<num>` to set the body instead.

**Non-ASCII bodies (issue/PR markdown):** Windows PowerShell 5.1 sends
`Invoke-RestMethod -Body` using the console ANSI codepage, which mangles
any non-ASCII (em-dashes, arrows `→`/`←`, box-drawing `└─├─►`) — GitHub
then 400s with `Problems parsing JSON` or
`Invalid request … properties/body`. Fixes that work: (1) read the body
file with `[System.IO.File]::ReadAllText($p,[Text.Encoding]::UTF8)` (NOT
`Get-Content -Raw`, which reads ANSI), (2) `ConvertTo-Json -Depth 5`,
then send `[Text.Encoding]::UTF8.GetBytes($payload)` as `-Body` with
`-ContentType "application/json; charset=utf-8"`. Simplest robust
option: pre-sanitise the body to ASCII first
(`-replace [char]0x2014,'-'` etc.; note `String.Replace(char,char)`
rejects multi-char targets like `->`, so use the `-replace` operator for
those). Authoring issue bodies in ASCII from the start avoids the whole
problem.

## Git / branch workflow

- Branch naming: `<issue-number>-short-description`
  (e.g. `137-fix-windows-adam-paths`).
- All work goes to feature branches; PRs target `main`. Never push
  directly to `main`.
- Commit messages: imperative mood, short
  (e.g. `Fix #139: update cards_constructs.xlsx`).
- Every PR must be linked to a GitHub issue. Inform the user when
  editing siera source files if no issue exists yet.

### Parallel work / multiple sessions (use git worktrees)

More than one Claude session may be active on this repo at once
(typically one per issue). Sessions that share a single working tree
also share **one index and one HEAD**, so any `git checkout`,
`git stash`, `git reset`, or `git commit` in one session silently
corrupts the other (e.g. a `git stash -u` to start a branch will drag a
parallel session’s uncommitted WIP onto your branch, and your commit can
land on their branch).

- **Before stashing or switching branches, check
  `git branch --show-current` and whether a parallel session is
  mid-edit.** If the working tree has untracked/modified files you did
  not create, a parallel session is likely active — stop and use a
  worktree instead.
- **For genuinely parallel work, give each line of work its own checkout
  with `git worktree`** (branches, commits, and pushes are shared via
  the common `.git`; only the working files are isolated):
  - New branch:
    `git worktree add -b <issue>-<slug> ../siera-<issue> origin/main`
  - Existing branch:
    `git worktree add ../siera-<issue> <existing-branch>`
  - Run that session with its working directory pointed at the new
    folder; edit/commit/push there.
  - Clean up after merge: `git worktree remove ../siera-<issue>`.
  - A branch can be checked out in only one worktree at a time (git
    enforces this). Stagger `devtools::check()`/`install()` across
    worktrees — they share the same installed-package library.
- **Never `git stash` in a shared tree, and never `git add -A`** — stage
  only your own explicit paths.
- **Never `git reset --hard` to undo a misplaced commit in a shared
  tree** — it destroys a parallel session’s modified tracked files. To
  extract a commit onto its own branch without touching the working
  tree: `git branch -f <target-branch> <commit>`;
  `git reset --soft origin/main`;
  `git restore --source=origin/main --staged --worktree -- <only your files>`.

## cards / cardx API alignment

The generated R scripts and example scripts in `inst/script/` must
always use the current `cards` API. Key function renames from cards ≥
0.7.0:

- `ard_categorical()` → `ard_tabulate()`
- `ard_continuous()` → `ard_summary()`
- `ard_complex()` → `ard_mvsummary()`

When updating example scripts or code templates, check the cards
changelog for any further deprecations. The `strata` argument exists in
`ard_tabulate()` (unlike the old `ard_categorical()`) for computing
percentages over observed combinations only — see cards docs for the
`by` vs `strata` distinction.

**`ard_tabulate()` denominator pattern:** For categorical n(%) analyses
with a pre-computed denominator, the correct structure is
`by = 'group_var', variables = 'analysis_var'` with a pre-counted
denominator data frame that has the count column renamed to
`...ard_N...`. The old pattern of
`by = c('group_var', 'analysis_var'), variables = 'dummy_var'` with a
raw data frame as denominator is no longer correct. Example:

``` r

denom <- df_pop |> dplyr::count(TRT01A) |> dplyr::rename(`...ard_N...` = n)
cards::ard_tabulate(data = in_data, by = 'TRT01A', variables = 'AGEGR1', denominator = denom)
```

**Where the cards API in generated output actually comes from:** the
`cards`/`cardx` function names and argument patterns in generated (and
`inst/script/`) ARDs are copied verbatim from the ARS metadata’s
`AnalysisMethodCodeTemplate.templateCode` — siera only substitutes the
placeholder parameters, it does not rewrite the cards calls.
**Consequence:** you cannot bring generated scripts onto a newer cards
API by editing siera’s R code or the vignettes alone; the example
metadata’s `templateCode` must be updated. The bundled
`Common_Safety_Displays_cards.json` carries the templates in
`methods[].codeTemplate.code` (its deprecated `.xlsx` twin in the
`AnalysisMethodCodeTemplate` sheet). A name-only swap
(`ard_categorical`→`ard_tabulate`, `ard_continuous`→`ard_summary`) runs
fine on current cards — `ard_tabulate()` still accepts the legacy
`by = c('grp','var'), variables = 'dummy', denominator = raw_df`
pattern, so the “old” denominator pattern above still executes and
yields identical results even though the `...ard_N...` form is preferred
for new templates.

Do not modify the test fixture files in `inst/extdata/` without explicit
owner authorisation (the owner authorised adding/removing fixtures for
\#179) — the package owner normally updates those separately. (In PR
\#162 the owner did authorise renaming the cards functions in
`templateCode`; that edit was made with
[`openxlsx::loadWorkbook()`](https://rdrr.io/pkg/openxlsx/man/loadWorkbook.html)
→ `writeData()` on the single column → `saveWorkbook()`, which preserves
all 24 sheets — verify the sheet count and re-run
[`readARS()`](https://clymbclinical.github.io/siera/reference/readARS.md)
afterwards.) The example R scripts in `inst/script/` are pre-generated
and committed; regenerate them manually with
`readARS(ARS_example("Common_Safety_Displays_cards.json"), <dir>, system.file("extdata", package = "siera"))`
after the templates are updated, then
[`gsub()`](https://rdrr.io/r/base/grep.html) the ADaM-loading
`readr::read_csv('…/<DS>.csv'` lines to
`readr::read_csv(siera::ARS_example("<DS>.csv")`.

## Test conventions

- **Every code change must be accompanied by a test.** If you add a
  feature, add a test that would fail without it. If you fix a bug, add
  a test that reproduces the bug. Do not submit a PR without new or
  updated tests covering the change.
- Integration tests source the generated `.R` script into an isolated
  `new.env(parent = baseenv())` and inspect the resulting `ARD` object.
- Long-running tests (those that source generated scripts against real
  ADaM data) are guarded with `skip_on_cran()`.
- Temp directories use
  [`withr::local_tempdir()`](https://withr.r-lib.org/reference/with_tempfile.html)
  for automatic cleanup. **Never use bare
  [`tempdir()`](https://rdrr.io/r/base/tempfile.html) for an output
  dir** — it is one shared, session-wide directory, so `.R`/`.json`
  files written by other tests accumulate in it. A test that asserts on
  the *contents* of an output dir
  (e.g. `expect_equal(length(list.files(..., "\\.R$")), 1)`) will then
  pass in isolation but fail under the full suite from cross-file
  pollution (this bit `test-readARS.R` “spec_output generates only
  specified script”; fixed to
  [`withr::local_tempdir()`](https://withr.r-lib.org/reference/with_tempfile.html)
  in \#167).
- Example ARS files live in `inst/extdata/` (`exampleARS_1` –
  `exampleARS_7`, `test_cards`, `Common_Safety_Displays_cards`, all
  `.json`; `.xlsx` twins of 2/3/5/6 and Common_Safety plus the broken
  `exampleARS_2a.xlsx` remain only for the deprecated xlsx path until
  \#179 Phase 2). Retrieve them in tests via
  `ARS_example("exampleARS_6.json")`. Write new tests against JSON.
  **`Common_Safety_Displays_cards.json` is no longer a pure conversion
  of its xlsx twin (#216):** `data-raw/Common_Safety_Displays_cards.R`
  (build-ignored; edits the JSON in place, idempotent) adds
  `Mth01_CatVar_Summ_ByPreGrp` (library
  `categorical_summary_per_predefined_group`) for the four demographic n
  (%) analyses and gives `Mth03_CatVar_Comp_PChiSq` the
  `chisq_per_predefined_group` template; \#231 gives the adverse-event
  method `Mth01_CatVar_Summ_ByGrp` the library `categorical_summary`
  template. The deprecated xlsx was deliberately left as is, so the
  xlsx-vs-JSON parity tests drop `ARD_Out14-1-1.R`, `ARD_Out14-3-1-1.R`
  and the event-wide `.op_patterns` lookup block for this demo via
  `.drop_demo_json_methods()` (`helper-xlsx.R`). Edit the demo by
  changing that script and re-running it, then regenerate
  `inst/script/`.
- **eTFL Portal integration testing** — `tests/testthat/testdata/etfl/`
  holds the CDISC eTFL Portal fixtures unzipped into three subfolders
  (no `.zip` files are committed): `metadata/<table>-siera.json` (ARS
  metadata enriched with `codeTemplate` + `parameters` so siera emits
  runnable scripts), `adam/<table>/*.xpt` (the ADaM data for that
  table), and `reference/<table>-ard.json` (the published reference
  ARD). `test-etfl-regression.R` runs the full pipeline for each of the
  12 tables and compares the computed statistics against the reference
  ARD; the machinery lives in `helper-etfl.R` (`.run_etfl_pipeline()`
  reads XPT via
  [`haven::read_xpt()`](https://haven.tidyverse.org/reference/read_xpt.html)
  → CSV →
  [`readARS()`](https://clymbclinical.github.io/siera/reference/readARS.md)
  → sources the script; `.load_etfl_reference()`; the
  `.cmp_bigN/.cmp_n_pct/.cmp_n_pct_2level/.cmp_continuous/.cmp_rd`
  comparators; and `.expect_all_match()`). Reference ARDs are
  Dataset-JSON; load with
  `jsonlite::fromJSON(..., simplifyDataFrame=FALSE, simplifyVector=FALSE)`
  to avoid row-parsing failures. `fda-ds-t04` derives `DISCONFL` from
  `DCTREAS` via the `adsl_transform` hook. The
  `.cmp_pergroup_rd()`/`.etfl_pergroup_rd_truth()` helpers assert
  per-category RD (#157/#171, see below). The per-(SOC × PT) RD
  (fda-ae-t36 An_57/An_57_1) is asserted via `.cmp_perpair_rd()` (#172).
  The raw XPT/JSON is ~28 MB in the working tree but git-packs and
  tarball-gzips to ~2 MB, so it ships fine for CRAN.
  - **\#158 — fda-ae-t13 An_80 arm × PT counts (resolved: reference
    defect, not a siera bug).** The published reference ARD for An_80
    was generated **without** the treatment-emergent filter
    (`TRTEMFL == "Y"`) that the analysis’s own ARS metadata mandates via
    `Dss_04`, so its per-term distinct-subject counts are inflated for
    the cells whose extra subjects have only non-treatment-emergent
    occurrences of a PT (concretely: subject `01-701-1192`’s sole COUGH
    event is `TRTEMFL` blank, yet the reference counts it). siera
    applies `Dss_04` correctly. Proof: an independent ground truth
    computed from the raw ADaM **with** the TE filter matches siera
    exactly on all 354 non-zero arm × PT cells / 230 terms; **without**
    the filter it matches the reference exactly. The sister TEAE table
    fda-ae-t12 (whose subset includes `TRTEMFL == "Y"`) matches its
    reference, confirming the reference tool normally applies the filter
    — t13 An_80 is the anomaly. So An_80 is now **asserted** against
    this independent TE ground truth (helpers `.etfl_ae_pt_te_truth()` /
    `.cmp_ae_pt_te()`), not against the defective reference ARD. The
    earlier “siera under-counts” framing was the reference
    over-counting.
  - **\#157 — per-category risk difference (resolved via new method
    `Mth_03_1a`).** The single-RD method `Mth_03_1` collapses an
    analysis to one overall risk difference; tables needing one RD per
    data-driven inner category (fda-ae-t13 An_81/An_81_1 per PT;
    fda-ae-t36 An_55/An_55_1 per SOC) need a variant that loops the
    inner grouping. `Mth_03_1a` (added to the t13 + t36 `-siera.json`
    metadata, and as a sheet in the owner master workbook
    `R(siera)_codes_*.xlsx`) loops
    `sort(unique(as.character(df2$AG_var2)))`, builds a 0/1 `FL` on
    `df_poptot`, and calls
    **`cardx::ard_stats_prop_test(by = AG_var1, variables = FL, correct = FALSE)`**
    per category (`estimate`/`conf.low`/`conf.high` × 100, with
    `group2_level` stamped). It uses only existing valueSources
    (`AG_var1`, `AG_var2`, `ana_var`, `operation_1..3`) — **no
    `R/readARS.R` change needed**. The two comparison arms are
    self-derived from `df2` (`utils::head(sort(unique(...)), 2)`), so no
    arm-filter construct (`trt_filter_stm`) is required; referencing
    `df_poptot` makes it `population_based`. **Both references are
    unsafe oracles for RD**: t13’s omits the TE filter (the \#158 defect
    — e.g. DIARRHOEA Low-vs-Placebo reference -4.5 vs spec-correct
    -5.7), and t36’s rounds component percentages before differencing.
    So per-category RD is asserted against an **independent**
    `stats::prop.test(correct = FALSE)` recomputation on
    distinct-subject counts (`.etfl_pergroup_rd_truth()` /
    `.cmp_pergroup_rd()`), full-join matching every category × statistic
    — siera (cardx) matched it exactly on all 180/187 PTs and 22 SOCs.
    The last gap in this family — fda-ae-t36 An_57 per-(SOC × PT) RD —
    was closed by the 3-grouping variant `Mth_03_1b` (#172, see below).
    The owner master code-template library is git-tracked at
    `inst/extdata/R_siera_codes.xlsx` (one sheet per method,
    e.g. `Risk Difference (per grp)`, plus a `Constructs` registry) —
    add new methods there too. It is **excluded from the CRAN tarball**
    via `.Rbuildignore` (`^inst/extdata/R_siera_codes`), so it never
    ships; edit it with `openpyxl` (load → `create_sheet` → save) to
    preserve the other sheets. To author further methods see the
    `siera-author-method` skill.
  - **\#171 — per-category RD for PRE-DEFINED inner groupings (resolved
    via new method `Mth_03_1p` / library
    `risk_difference_per_predefined_group`; second reference-defect
    finding).** t06’s inner groupings are `dataDriven: false` with
    explicit `AEACN EQ`/`AESEV EQ` group conditions (the issue text
    wrongly called them data-driven; PR \#176’s plain repoint to
    `Mth_03_1a` was closed for ignoring them). The new method loops the
    groups DEFINED in the metadata rather than observed values: every
    defined group is emitted (a 0-event group yields RD 0 / CI \[0,0\]
    via base
    [`stats::prop.test`](https://rdrr.io/r/stats/prop.test.html) — base,
    not cardx, because a fully degenerate 2x2 is involved, same
    rationale as method 04), and data values matching no defined group
    (DRUG WITHDRAWN; the `NOT APPLICALE` ADAE typo that survives
    `Dss_68/69`’s correctly-spelt NOTIN) are excluded. Driven by a new
    valueSource **`AG_var2_group_values`** (quoted list of Group2’s
    group condition values in group order; single-value EQ only, non-EQ
    groups skipped with a warning; resolver `.ag_group_values()` in
    `R/readARS.R`). Because resolution can warn, `value_sources` entries
    may now be **zero-argument functions resolved lazily** in
    [`.generate_analysis_method_section()`](https://clymbclinical.github.io/siera/reference/dot-generate_analysis_method_section.md)
    — only methods whose parameter table references the valueSource
    trigger evaluation. An_48_2/3 (per action taken) + An_50_2/3 (per
    severity) repointed to `Mth_03_1p`; shape now matches the reference
    exactly (12/12/9/9 rows). **Reference-defect finding:** the t06
    reference’s non-zero per-category RD values are reproduced exactly
    by collapsing ADAE to ONE row per subject (the first row, file
    order) BEFORE applying subset/group conditions (proof: brute-forced
    the unique prop.test (x1,x2) behind every reference estimate/CI
    triple; e.g. An_50_2 arm-1 partition 45 MILD/30 MODERATE/2 SEVERE =
    the first-row severity split, summing to the 77 any-AE subjects; INT
    26/15/15, RED 18/19/11). Event-level ARS conditions cannot yield
    first-row-only counting, so values are asserted against the
    independent all-events ground truth
    (`.cmp_pergroup_rd(..., cats = <defined groups>)`) — all 22 non-zero
    and 12 zero cells match; the zero groups coincide with the
    reference. Tests: `test-ag-group-values.R` (resolver branches + lazy
    function units), t06 block in `test-etfl-regression.R` (shape
    parity + value assertions).
  - **\#172 — per-(SOC × PT) RD (resolved via 3-grouping method
    `Mth_03_1b` / library `10_risk_difference_per_group_pair`; third t36
    reference inconsistency found).** fda-ae-t36 An_57/An_57_1 carry arm
    (resultsByGroup=false) + two data-driven inner groupings (AEBODSYS,
    AEDECOD) on the first-occurrence-of-PT subset (`AOCCPFL EQ 'Y'` +
    arm pair, Dss_77/78). `Mth_03_1b` loops
    `dplyr::distinct(df2, AG_var2, AG_var3)` via
    [`Map()`](https://rdrr.io/r/base/funprog.html), builds the 0/1 `FL`
    per combination on `df_poptot`, calls
    `cardx::ard_stats_prop_test(correct = FALSE)` (safe: observed combos
    are never 0-event in both arms), and stamps `group2_level` +
    `group3_level`. Reuses existing valueSources (`AG_var1/2/3`,
    `ana_var`, `operation_1..3`) — **no R/ change**; the method lives
    only in the library + the t36 `-siera.json`. siera matched an
    independent per-pair prop.test recomputation on all 180 (arms 1v3) +
    187 (arms 2v3) observed combinations
    (`.etfl_perpair_rd_truth()`/`.cmp_perpair_rd()` in helper-etfl.R).
    **Reference row sets intentionally differ** (siera 540/561 rows vs
    reference 690/690): the reference pads to the table-wide union of
    230 combos, and its filler rows are internally inconsistent — An_57
    pads with zeros (correct) but 43 of An_57_1’s fillers carry
    **An_57’s Low-vs-Placebo estimates verbatim** (e.g. 1.2 = 1/84 for
    PTs with zero events in arms 2/3, whose true RD is 0). So the
    reference is unusable as oracle on values (rounds before
    differencing, like An_55) AND on shape; siera omits only
    all-zero/corrupted filler rows.
  - **\#187 — categorical n(%) per PRE-DEFINED group condition (resolved
    via new method `Mth_03p` / library
    `11_categorical_summary_per_predefined_group`; two new
    valueSources).** `categorical_summary` (and the eTFL `Mth_03a`)
    tabulates the raw data values of the analysis variable and then
    stamps group ids by matching them, which on a `dataDriven: false`
    inner grouping (fda-ae-t06 An_47_1, `AnlsGrouping_24_Aeacn`) (a)
    emits rows with NA group ids for values outside the defined groups
    (`DRUG WITHDRAWN`, the `NOT APPLICALE` typo), (b) drops
    defined-but-absent groups instead of zero-filling them
    (`DOSE DELAY`, `OTHER`), and (c) cannot represent a multi-value `IN`
    group at all. The new method aggregates **per group condition**
    instead: **`AG_var2_group_conditions`** resolves to a
    [`dplyr::case_when()`](https://dplyr.tidyverse.org/reference/case-and-replace-when.html)
    body mapping data values onto the defined groups (built by
    `.group_value_condition()` in `R/readARS.R`: `==` for EQ, `%in%` for
    IN, blank EQ = missing-value test; a value that is the canonical
    text of a number (`'3'`) is written as that number (matches numeric
    and, by R’s coercion, character data); a non-canonical numeric text
    (`'01'`, `'1.10'`) is written as BOTH its text and its number,
    `VAR %in% c('01', 1)`, so it matches a character `'01'` and a
    numeric `1`; other values are quoted and a mixed `IN` list keeps
    every member — unlike
    [`.generate_data_subset_condition()`](https://clymbclinical.github.io/siera/reference/dot-generate_data_subset_condition.md),
    which turns `'01'` into `1` and silently drops the non-numeric
    members of a mixed `IN` list; with \#203’s `filter(!is.na(VAR))`
    that would delete every record of a character-coded grouping
    variable. The data-subset helper was deliberately left alone: its
    semantics are a separate decision) and **`AG_var2_group_levels`** to
    the same levels as factor levels — handing those to
    `cards::ard_tabulate(by = arm, variables = <cat>, denominator = <count>)`
    makes cards zero-fill **both** dimensions (verified: an entirely
    absent `by` level is zero-filled too, as long as BOTH data and
    denominator carry the factor). A group’s level was its first
    condition value; since **\#232 it is the ARS group NAME**
    (`.group_level()`: name, else first condition value). Because names
    are not data values, the group-id stamp of a grouping whose levels
    come from `AG_var<n>_group_conditions`/`_levels` maps names to ids:
    [`readARS()`](https://clymbclinical.github.io/siera/reference/readARS.md)
    computes `stamp_by_name` per grouping via `.stamp_by_name()` (from
    `.template_value_sources()`, the same active-valueSource scan
    `.n_group_cols_from_template()` uses) and passes it to both
    generators, which call `.grouping_stamp_spec(by_name = TRUE)`; all
    other groupings keep stamping by condition value, so their scripts
    are unchanged. Names are often display text (eTFL treatment groups
    are named `"Placebo \n(N=XX)\nn (%)"`, the demo age group
    `"≥ 65 years"`), so `.escape_single_quote()` writes generated
    literals portably: backslash, quote, line breaks/tabs, and non-ASCII
    as `\uXXXX`. Only `EQ`/`IN` define a group as a value set, so other
    comparators are skipped with a warning (same posture as \#171). Both
    sources come from one resolver `.ag_group_conditions()`
    (R/readARS.R) via two lazy wrappers; its empty fallback is
    `conditions = "FALSE ~ NA_character_"` (a case_when arm that still
    **parses** where the template embeds it) + `levels = ""`, and the
    template branches on `length(levels) > 0`.
    **`.n_group_cols_from_template()` gained a branch**:
    `AG_var2_group_conditions` → `num_grp` (the template puts the inner
    grouping in `variables=` like `by_vars` but renames `variable_level`
    → `group2_level` itself, so it does produce a full set of group
    columns) — this is why An_47_1 now carries
    `group2_groupingId`/`group2_groupId`, which `Mth_03a` did not.
    **Gotcha:** cards returns the levels as list-columns of **factors**,
    and `as.character(list(factor))` yields the integer CODE — the
    template must flatten `_level` columns to labels itself. (Since
    \#203 siera’s own stamp also compares labels:
    [`ars_stamp()`](https://clymbclinical.github.io/siera/reference/ars_stamp.md)
    flattens via `.level_labels()`, and the expanded style runs
    `code_listcoerce` BEFORE `code_groupid`.) Values asserted against an
    independent distinct-subject recomputation
    (`.etfl_predefined_npct_truth()`/`.cmp_predefined_npct()`): 45/36,
    46/38, 23/23 over denominators 84/84/86 — the t06 reference matches
    on row set (24 rows) but its counts are the same
    first-record-per-subject artefact as \#171 (26/15/15, 18/19/11), so
    shape is asserted against the reference and values are not.
  - **\#215 — chi-square per PRE-DEFINED group (library
    `12_chisq_per_predefined_group`, id `chisq_per_predefined_group`; no
    R change).** `07_chisq` tests the raw values of the analysis
    variable, which on a pre-defined grouping with merged values
    (Common_Safety_Displays `AnlsGrouping_03_AgeGp`: `<65` /
    `IN (65-80, >80)`) gives the wrong p (0.1439 vs 0.4239). The new
    template maps values onto the defined groups with
    `case_when(<AG_var2_group_conditions>)` (shared with \#187’s method
    11), drops values in no group, then
    `cardx::ard_stats_chisq_test(by = AG_var1, variables = ars_group)`.
    Empty defined groups simply drop out (chi-square over an all-zero
    column is undefined). `n_group_cols` already maps
    `AG_var2_group_conditions` to `num_grp`, which is 0 for the usual
    `resultsByGroup: false` test analyses, so no group stamping. Tests
    in `test-chisq-predefined-group.R` render the template the way
    readARS() substitutes it and run it on ADSL against
    [`stats::chisq.test()`](https://rdrr.io/r/stats/chisq.test.html)
    (helpers `.render_library_template()`/`.run_template()` — reusable
    for other library-method runtime tests).
  - **\#173 — method-template library formalised as plain text
    (supersedes the xlsx as source of truth).** The owner xlsx workbooks
    (`inst/extdata/R_siera_codes.xlsx`, `cards_constructs.xlsx`) are
    reference-only (siera never reads them at runtime) and had silently
    drifted: the single `Risk Difference` and `Fisher's Exact test`
    sheets referenced the **unsupported** valueSource `trt_filter_stm`
    and carried a `case_when` copy-paste bug (`conf.low` mapped twice,
    `conf.high` dropped), and `Total N`/`Categorical`/`Continuous` used
    the deprecated `ard_categorical`/`ard_continuous` names. The new
    **source of truth** is `inst/method-library/` — one folder per
    method (`<NN_key>/method.json` + `template.R`), a reconciled
    `constructs.json` (only valueSources siera actually resolves; legacy
    `num_grp_any`/`anset_cond_stm`/`fisher_cond_stm`/`AG_ds1`/`trt_filter_stm`
    are intentionally absent, `by_list` added), and a **generated**
    `METHODS.md` catalog. siera’s authoritative valueSource list is
    declared in `R/value_sources.R`
    ([`.supported_value_sources()`](https://clymbclinical.github.io/siera/reference/dot-supported_value_sources.md)),
    kept in sync with the `value_sources` assembly in `R/readARS.R`. The
    catalog is produced by
    [`.render_method_library_md()`](https://clymbclinical.github.io/siera/reference/dot-render_method_library_md.md)
    in `R/render_method_library.R`; regenerate with
    `writeLines(siera:::.render_method_library_md(), "inst/method-library/METHODS.md")`.
    `tests/testthat/test-method-library.R` is the contract test
    (templates parse after dummy substitution, only supported
    valueSources, no orphan/unknown `…here` tokens, no duplicated
    `case_when` LHS, `opidN` ≤ declared operations, `constructs.json` ==
    [`.supported_value_sources()`](https://clymbclinical.github.io/siera/reference/dot-supported_value_sources.md),
    and `METHODS.md` not stale). The legacy xlsx files are left
    untouched. **Intended future direction:** ARS metadata references a
    library method by its `id` instead of embedding `templateCode`
    inline. Add new methods here (not the xlsx); there is intentionally
    no generated xlsx.
  - **\#175 — external method-template references (resolve
    `codeTemplate.documentRef`).** Delivered the “reference a library
    method by id” direction \#173 named. When an ARS method’s
    `codeTemplate` has no inline `code` but carries a `documentRef`,
    siera follows the ARS chain `documentRef.referenceDocumentId` →
    `referenceDocuments[].location` → file, and resolves the template
    (and, when the method has no inline `parameters`, its parameters
    too). Two formats: **Option B** a siera *method manifest* `.json`
    (superset of `method.json` with
    `templateCode`+`parameters`+`operations`; method chosen by
    `pageRefs` `refType:"NamedDestination"` `pageNames:["<id>"]`, or the
    sole method if single-method), and **Option A** a bare `.R`/`.txt`
    code file (params stay inline). Resolution lives in the **metadata
    layer** (`R/method_reference.R`
    [`.resolve_method_documentref()`](https://clymbclinical.github.io/siera/reference/dot-resolve_method_documentref.md) +
    extraction helpers; wired into `R/metadata.R` JSON path ~L400 and
    XLSX path after the AnalysisMethodCodeTemplate read) so
    `R/AnalysisMethods.R`/`readARS.R` are untouched — a `documentRef`
    ARS generates a byte-identical script to its inline twin (JSON path
    exact; XLSX path identical modulo the pre-existing quirk that the
    **inline xlsx reader does not strip `\r`/`_x000D_`** from
    `templateCode`, leaving cosmetic blank lines — the manifest path is
    clean, so the parity test compares blank-line-stripped). v1 is
    **local paths only** (relative to the ARS file dir, or absolute);
    remote URIs are rejected via
    [`.is_remote_uri()`](https://clymbclinical.github.io/siera/reference/dot-is_remote_uri.md).
    Manifest valueSources are validated against
    [`.supported_value_sources()`](https://clymbclinical.github.io/siera/reference/dot-supported_value_sources.md).
    The whole library now also ships as a referenceable catalog
    `inst/method-library/method-library.json` — generated by
    [`.render_method_library_json()`](https://clymbclinical.github.io/siera/reference/dot-render_method_library_json.md)
    (regenerate:
    `writeLines(siera:::.render_method_library_json(), "inst/method-library/method-library.json")`),
    held to a freshness contract test like `METHODS.md`. XLSX parity
    uses the canonical ARS sheets `ReferenceDocuments`
    (id,name,location) + `AnalysisMethodDocumentRefs` (method_id,
    refDocumentId, pageRef_pages) — both already present (empty) in
    TFL-Designer xlsx exports. Bundled runnable examples:
    `inst/extdata/exampleARS_5_documentref.{json,xlsx}` referencing
    `inst/extdata/exampleARS_methods.json` (manifest keyed by
    Mth_01/02/03). Tests in `tests/testthat/test-method-reference.R`
    (resolver units, error paths, both-format parity) + catalog
    freshness in `test-method-library.R`. Two latent robustness fixes
    landed too: (1) an all-blank xlsx `AnalysisMethodCodeParameters`
    sheet reads back as logical columns, so the XLSX path re-types it
    before `bind_rows`; (2) the downstream template filter in
    `AnalysisMethods.R` requires
    `context %in% c("R","R (siera)","siera")`, so the resolver returns a
    `context` (manifest method’s, else manifest-level, else
    `"R (siera)"`) and metadata uses it — the XLSX **add-row** branch
    (documentRef method with no `AnalysisMethodCodeTemplate` sheet row)
    and a JSON documentRef method that omits `codeTemplate.context`
    would otherwise get `context = NA` and be silently dropped.
    **\#214:** the xlsx `AnalysisMethodDocumentRefs` sheet mixes the ARS
    `method.documentRefs` (documentation,
    `referenceType = "Documentation"`, e.g. SAP p. 9 in
    `Common_Safety_Displays_cards.xlsx`) with the code-template
    reference (`codeTemplate.documentRef`; the fixture uses
    `referenceType = "ExternalCode"`). `metadata.R` drops
    `Documentation` rows before resolving (a sheet without the column
    resolves every row); the JSON path reads `codeTemplate.documentRef`
    only and was never affected. The shipped
    `exampleARS_5_documentref.xlsx` fixture keeps one blanked template
    row (update branch) and omits the other two (add-row branch) so both
    are covered. **\#179 update:** the XLSX reader described here is
    gone, and so are the siera-specific xlsx documentRef wiring
    (`referenceType = "ExternalCode"` with a blank `Code` template) and
    its `exampleARS_5_documentref.xlsx` fixture. Deprecated xlsx input
    is converted to JSON first, so it resolves documentRefs only via the
    CDISC excel2ars convention (`specifiedAs = "DocumentRef"` + a
    `ProgrammingCode` row in `AnalysisMethodDocumentRefs`);
    test-method-reference.R builds such a workbook with openxlsx.
    \#214’s `Documentation`-row filter went with the old reader: the
    converter sends `Documentation` rows to `methods[].documentRefs` and
    only `ProgrammingCode` rows to `codeTemplate.documentRef`, so
    documentation references are never resolved as code
    (test-method-reference.R keeps a \#214 regression test on a
    CDISC-convention workbook). A docref sheet without a `referenceType`
    column no longer resolves anything, matching excel2ars.py.

## Documentation and vignettes

- **Always review the full documentation set after any change — every
  time, before opening a PR.** Do not only update the docs you assume
  are affected. Walk the whole set and check each for needed updates:
  all five vignettes, `README.md`/`README.Rmd`, `NEWS.md`,
  `_pkgdown.yml`, `CLAUDE.md`, `man/` (via `document()`), and any
  relevant `.claude/skills/`. Stale docs that merely *mention* a file or
  workflow you changed (e.g. a vignette pointing at a now-superseded
  reference) count as needed updates. Treat this documentation review as
  a required, non-skippable pre-PR step.
- **Keep documentation and functionality in sync.** Any user-visible
  change — a new feature, a behaviour change, a change to
  generated-script or ARD output, or a new capability the user should
  know about — must be reflected in the documentation (vignettes,
  README, and `NEWS.md`) as part of the same change, not deferred. Treat
  user-facing docs as part of the definition of done. When in doubt
  about whether a change is user-visible, assume it is and update the
  docs. The `siera-docs-refresh` skill automates a full documentation
  pass.
- Six vignettes, ordered via the number prefix in
  `%\VignetteIndexEntry{}`: 1. `Getting_started`, 2. `concepts`
  (Concepts and conventions), 3. `using-cards`, 4.
  `ARD_script_structure`, 5. `apply-ARD`, 6. `datasetjson-export`
  (Exporting ARDs as Dataset-JSON; its chunks that source the generated
  script are guarded with `eval = has_deps` =
  [cards](https://github.com/pharmaverse/cards) +
  [datasetjson](https://atorus-research.github.io/datasetjson/)
  installed). Keep the prefixes in sync with `_pkgdown.yml` if
  reordering.
- `_pkgdown.yml` groups the Articles navbar (Get started / Concepts /
  Guides / Next steps). The reference index is intentionally left
  ungrouped.
- The pipeline diagram is a hand-authored static **SVG** (CRAN-safe, no
  new dependency), committed twice:
  `vignettes/figures/siera-pipeline.svg` (used by `concepts.Rmd` via
  [`knitr::include_graphics()`](https://rdrr.io/pkg/knitr/man/include_graphics.html))
  and `man/figures/siera-pipeline.svg` (used by the README / pkgdown
  home). Update both copies together.
- **Verifying vignettes without Pandoc:** full
  [`rmarkdown::render()`](https://pkgs.rstudio.com/rmarkdown/reference/render.html)
  / `build_vignettes()` needs Pandoc (unavailable locally), but
  `knitr::knit(vig, output = tempfile())` executes all chunks without
  Pandoc — use it to confirm chunks run. `Getting_started.Rmd` has a
  **live** chunk that [`source()`](https://rdrr.io/r/base/source.html)s
  an `inst/script/` example and prints `head(ARD)`, so it requires
  `cards`/`cardx` installed and the example scripts to be current.
- Tone is conversational, second-person, tutorial-style with
  inline-commented chunks; match it when editing docs. Audience is
  clinical-trial practitioners, not R developers.
- `README.Rmd`’s install chunks lack `eval=FALSE`, so re-knitting would
  actually run
  [`install.packages()`](https://rdrr.io/r/utils/install.packages.html)/`install_github()`.
  For small static edits, change `README.Rmd` and `README.md` by hand in
  sync rather than re-knitting.

## Notes:

- Always delete code or datasets used for temporary testing once done
  (keep the repo clean).
- After a reasonable development milestone, capture learnings and update
  CLAUDE.md with anything useful for future sessions.
- Notify the user when there are strong candidates for creating a Claude
  skill — repeated prompts or processes that would benefit from
  automation.
- Target audience are clinical trial industry members; whenever logic or
  usage changes, suggest education material or a vignette idea.
- Inform the user before editing siera source files if there is no
  linked GitHub issue — all changes should be traceable to an issue and
  land on a feature branch.
- Suggest documentation updates when features are added or functionality
  changes (this is a public-facing CRAN package).
- Add tests for all new code; ensure every new branch has test coverage
  for its changes.
- Ask clarifying questions and check for understanding when there is
  uncertainty about a request or approach. Rather ask than guess.
- when making a PR, ensure the updates to claude.md are pushed with it.
- ensure the package structure is in line with best practices for CRAN R
  Packages, and comparable to pharmaverse R packages.
