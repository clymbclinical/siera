# Changelog

## siera 0.5.6

CRAN release: 2026-06-17

- Fixed generated scripts failing with `object 'df2_' not found` when a
  percentage method’s denominator analysis is not part of the reporting
  event. TFL Designer exports an empty `analysisId` for the DENOMINATOR
  reference, and an `operationId` of `<'Total N' information missing>`,
  when the Total N analysis was not drawn, and
  [`readARS()`](https://clymbclinical.github.io/siera/reference/readARS.md)
  substituted that empty id into the template’s `df2_denomanaidhere`.
  [`readARS()`](https://clymbclinical.github.io/siera/reference/readARS.md)
  now recognises a denominator reference that names no analysis of the
  reporting event (empty, or an id no analysis carries) and stands in
  the analysis-set population as the denominator: the generated script
  defines `df2_<analysis>_denom` from the analysis’ subject-level
  population frame, carrying the first grouping as the numerator carries
  it (the ARS-ordered factor of
  [\#203](https://github.com/clymbclinical/siera/issues/203) when the
  numerator derives it), and the percentage template divides by that
  frame. The percentages equal those a Total N analysis over the same
  population would give. The substitution is reported as a warning per
  analysis at generation time, with the fix to make in the ARS.

- Changed generated scripts so that, for **pre-defined**
  (`dataDriven: false`) groupings, the ARS rather than the data decides
  which rows the ARD contains. Before a method runs, the script now
  turns each such grouping variable into a factor of the groups the ARS
  declares, in the declared order. Every declared group gets a row, with
  a zero count when no record falls in it. Values that match no declared
  group are left out, and rows follow the ARS group `order` instead of
  alphabetical data order: the bundled demo now lists Placebo,
  Xanomeline Low Dose, Xanomeline High Dose. A group defined by a
  multi-value `IN` condition becomes one row, labelled with its ARS
  group name. This applies to any method template that reaches a
  grouping through the generic grouping valueSources (`by_vars`,
  `strata_vars`, `by_listc`, `by_list`, `distinct_list`, `by_stmt`), so
  a declared shell row is populated whichever method the ARS references.
  Groupings that a template already handles per declared group
  ([\#187](https://github.com/clymbclinical/siera/issues/187)),
  population-based templates such as risk differences, and groupings the
  analysis’s own data subset or analysis set filters on (for instance a
  “treated subjects” population) are left alone, because that slice
  excludes groups on purpose. A pre-defined grouping whose groups are
  not all `EQ`/`IN` conditions on the grouping variable, or whose groups
  overlap, keeps its observed values, with one warning per grouping.
  Examples are a “Total” group defined as `NE ''` or as `IN` over all
  the arms, and range conditions such as treatment-duration bands;
  zero-fill for range and `compoundExpression` groups, and for groupings
  a template passes to `strata=`, are known gaps. Statistics of an empty
  group stay missing; they are never filled with zeros. Zero rows need
  the method template to keep the grouping columns as they arrive: a
  template that converts them to character loses the zero rows and the
  declared order. An analysis with such a grouping now runs its method
  even when its data subset is empty, so every declared group reads
  `0 (0.0)` instead of the analysis reporting one row without
  statistics; if the method cannot compute on zero rows, the analysis
  falls back to that row and the script warns with the analysis id,
  method id and error, so a broken template does not pass unnoticed.
  Group condition values match the data whether the ADaM variable is
  numeric or character: a value such as `"01"` matches both the text
  `01` and the number 1, and a mixed `IN` list keeps every member. If
  the declared groups match no record of a non-empty data subset at all
  (declared `Male`/`Female` against data coded `M`/`F`), the script
  warns rather than reporting zeros for every group. The library
  template `categorical_summary` (and the demo’s adverse-event method
  that uses it) now makes its counting column a factor so it can compute
  on zero rows. In the demo, the adverse-event output gains zero rows
  for its empty analyses (31 to 51 rows).
  `readARS(predefined_zero_fill = FALSE)` restores the previous
  behaviour for one release. This also closes the pre-defined half of
  [\#100](https://github.com/clymbclinical/siera/issues/100) for code
  templates
  ([\#203](https://github.com/clymbclinical/siera/issues/203)).

- Fixed group ids missing from ARD rows whose `group[n]_level` comes
  from a factor. [cards](https://github.com/pharmaverse/cards) returns
  the levels as a list of factors, and the group-id lookup compared
  their integer codes (`"1"`, `"2"`, …) instead of their labels, so a
  pre-defined group matched only when its value happened to equal its
  position. Both
  [`ars_stamp()`](https://clymbclinical.github.io/siera/reference/ars_stamp.md)
  and the expanded code style now compare labels
  ([\#203](https://github.com/clymbclinical/siera/issues/203)).

- Fixed analyses using the wrong population.
  [`readARS()`](https://clymbclinical.github.io/siera/reference/readARS.md)
  used to apply only the first analysis’s analysis set to a whole
  output, and picked the dataset to merge the population onto from the
  third analysis. Now every analysis uses the population its own
  `analysisSetId` declares, and the merge dataset comes from the
  analysis’s own metadata. In the eTFL disposition table (fda-ds-t04),
  the per-protocol row now reports 81 / 74 / 79 subjects instead of the
  All Subjects counts 84 / 84 / 86. Outputs with fewer than three
  analyses (e.g. a big N plus one content analysis), which used to stop
  with “invalid ‘replacement’ argument”, now generate normally. Big N
  analyses still count every subject in the population, wherever they
  sit in the output, including a second big N for a Total column.
  Generated scripts change in two visible ways. In outputs drawn only
  from ADSL, analyses now start from `df_poptot` rather than `df_pop`
  (identical data, so the results are unchanged). An output with several
  analysis sets names each population after its set
  (e.g. `df_poptot__AnalysisSet_07`), and method templates that refer to
  `df_poptot`, such as risk differences, use their own analysis’s
  population
  ([\#197](https://github.com/clymbclinical/siera/issues/197)).

- Fixed
  [`readARS()`](https://clymbclinical.github.io/siera/reference/readARS.md)
  aborting with “object ‘condition_dataset’ not found” when an analysis
  set has no `condition`, such as an “All Subjects” population. A set
  without a condition is valid ARS and is now read as the whole dataset,
  unfiltered: ADSL when any of the set’s analyses uses ADSL (otherwise
  the first analysis’s dataset, with a warning if it must be merged onto
  other datasets), merged onto content datasets like any other
  population. Analysis sets defined by a `compoundExpression` are still
  not supported and keep their existing warning
  ([\#200](https://github.com/clymbclinical/siera/issues/200)).

- Added CDISC Dataset-JSON (v1.1) export of generated ARDs.
  `readARS(..., output_format = "datasetjson")` appends a section to
  each generated `ARD_<OutputId>.R` script that, when the script runs,
  writes the ARD to `ARD_<OutputId>.json` beside the script. `cards`
  list-columns are flattened (`stat` to numeric, `warning`/`error` to
  text) and each column gets a variable label from a built-in dictionary
  of siera and `cards` columns, falling back to the column name. The
  optional `datasetjson` package must be installed where the script
  runs; without it the export is skipped with a message
  ([\#160](https://github.com/clymbclinical/siera/issues/160)). A new
  `column_labels` argument lets you supply your own labels as a named
  character vector, e.g. `c(TRT01A = "Actual Treatment")`; these take
  precedence over the built-in labels, and a name that matches no ARD
  column triggers a warning when the script runs
  ([\#165](https://github.com/clymbclinical/siera/issues/165)). A new
  vignette, “Exporting ARDs as Dataset-JSON”, walks through the feature
  ([\#164](https://github.com/clymbclinical/siera/issues/164)).

- Added formatted results to generated ARDs. Each ARD row now carries
  `res` (the raw statistic flattened to numeric), `pattern` (the ARS
  `resultPattern` for the row’s operation) and `disp` (the printable,
  table-ready formatted value, e.g. `(N=86)`, honouring the pattern’s
  decimal count and prefix/suffix). `cards` proportions
  (`stat_name == "p"`) are multiplied by 100 before formatting, matching
  the percentage semantics of result patterns. Rounding follows the
  clinical-reporting norm of rounding halves away from zero (the SAS
  `ROUND()` convention, e.g. `1.369` becomes `1.4` and `2.5` becomes
  `3`) rather than R’s default round-half-to-even, so `disp` aligns with
  SAS-generated reference tables; the raw `res` value is left unrounded.
  The `cards`-internal `fmt_fun`/`fmt_fn` format-function list-columns,
  which previously surfaced as unprintable values, are dropped from the
  final ARD
  ([\#167](https://github.com/clymbclinical/siera/issues/167)).

- Added support for resolving a method’s code template from an
  **external reference** instead of inline ARS metadata. When a method’s
  `codeTemplate` carries a `documentRef` (rather than inline `code`),
  [`readARS()`](https://clymbclinical.github.io/siera/reference/readARS.md)
  now follows the ARS `referenceDocuments` chain to load the template -
  and, where the method declares none inline, its parameters - from
  either a siera *method manifest* (a `.json` superset of `method.json`
  carrying `templateCode` + `parameters`, with a method selected by a
  `pageRefs` named destination = the method `id`) or a bare `.R`/`.txt`
  code file. Resolution is transparent: a `documentRef` ARS generates
  the same script as its inline equivalent. The whole method library now
  also ships as one referenceable catalog,
  `inst/method-library/method-library.json`, and new bundled examples
  (`exampleARS_5_documentref.json`/`.xlsx` + `exampleARS_methods.json`)
  demonstrate the mechanism. v1 resolves local paths only (relative to
  the ARS file, or absolute); remote URLs are rejected. JSON and XLSX
  inputs are supported with parity (via the XLSX `ReferenceDocuments`
  and `AnalysisMethodDocumentRefs` sheets)
  ([\#175](https://github.com/clymbclinical/siera/issues/175)).

- Added
  [`method_library()`](https://clymbclinical.github.io/siera/reference/method_library.md),
  an exported accessor that lists the bundled analysis-method templates
  and resolves a method’s files on disk (parallel to
  [`ARS_example()`](https://clymbclinical.github.io/siera/reference/ARS_example.md)).

- Added a plain-text, testable analysis-method template library under
  `inst/method-library/` (one `method.json` + `template.R` per method,
  plus a reconciled `constructs.json` valueSource registry and a
  generated `METHODS.md` catalog). This becomes the reviewable,
  diff-able source of truth for the code-template recipes that drive ARD
  generation; its method `id`s are intended as stable keys an ARS file
  can reference. A contract test validates every recipe on each run
  (templates parse, only supported valueSources are referenced, no
  orphan tokens, no duplicated `case_when` mappings, and the
  human-readable catalog stays in sync). Introduced an internal
  [`.supported_value_sources()`](https://clymbclinical.github.io/siera/reference/dot-supported_value_sources.md)
  helper as the declared valueSource contract. The legacy
  `inst/extdata/R_siera_codes.xlsx` and `cards_constructs.xlsx` are left
  untouched
  ([\#173](https://github.com/clymbclinical/siera/issues/173)).

- Added support for per-category risk differences. A new method template
  computes one risk difference and 95% confidence interval for each
  data-driven inner category (e.g. one per preferred term or system
  organ class) by looping over the second grouping and calling
  [`cardx::ard_stats_prop_test()`](https://pharmaverse.github.io/cardx/reference/ard_stats_prop_test.html)
  within each, instead of collapsing the analysis to a single overall
  risk difference
  ([\#157](https://github.com/clymbclinical/siera/issues/157)).

- Added per-category risk differences for **pre-defined**
  (non-data-driven) inner groupings. A new method template,
  `risk_difference_per_predefined_group`, honours the groups declared in
  the ARS metadata instead of looping observed data values: every
  defined group is emitted - a group whose condition matches no events
  yields a risk difference of `0` with a `[0, 0]` confidence interval -
  and data values matching no defined group are excluded. It is driven
  by a new `AG_var2_group_values` valueSource that resolves the second
  grouping’s group condition values, in group order (single-value `EQ`
  conditions; other comparators are skipped with a warning). Validated
  on the eTFL “Overview of Adverse Events” table (one risk difference
  per action taken and per severity) against an independent
  [`stats::prop.test()`](https://rdrr.io/r/stats/prop.test.html)
  recomputation; the published reference matches on category shape and
  empty groups, but its non-zero values were found to be computed from
  only the first adverse-event record per subject rather than from all
  qualifying events, so they are not used as the value oracle
  ([\#171](https://github.com/clymbclinical/siera/issues/171)).

- Added categorical `n (%)` summaries that aggregate per **pre-defined**
  group condition. A new method template,
  `categorical_summary_per_predefined_group`, reports the groups an ARS
  `analysisGrouping` declares rather than the values the data happens to
  contain: every defined group is emitted for every treatment arm - a
  group no subject reaches is reported as `0 (0.0)` instead of being
  dropped - and data values satisfying no defined group are excluded
  instead of appearing as rows with missing group identifiers. Because
  it matches on the group’s *condition*, a group defined by a
  multi-value `IN` condition is now one row rather than being
  unrepresentable. It is driven by two new valueSources,
  `AG_var2_group_conditions` and `AG_var2_group_levels` (`EQ` and `IN`
  conditions; other comparators are skipped with a warning). Use it
  where the inner grouping is `dataDriven: false`; `categorical_summary`
  remains correct for data-driven groupings, where the data is the
  category list. Validated on the eTFL “Overview of Adverse Events”
  table (subjects by treatment and action taken) against an independent
  distinct-subject recomputation, matching the published reference’s row
  set exactly
  ([\#187](https://github.com/clymbclinical/siera/issues/187), and the
  pre-defined half of
  [\#100](https://github.com/clymbclinical/siera/issues/100)).

- Added a chi-square test over **pre-defined** group conditions. A new
  method template, `chisq_per_predefined_group`, compares treatment arms
  over the groups an ARS `analysisGrouping` defines rather than over the
  raw values of the variable, so the p-value belongs to the same
  categories the `n (%)` rows of
  `categorical_summary_per_predefined_group` report. A group defined by
  a multi-value `IN` condition is one category - e.g. age `< 65` vs
  `>= 65` (AGEGR1 `IN ("65-80", ">80")`) gives p = 0.4239, where testing
  the three AGEGR1 values gives 0.1439 - and values satisfying no
  defined group are excluded. It reuses the `AG_var2_group_conditions`
  valueSource; for groupings whose groups are one-to-one with data
  values it equals `chisq`
  ([\#215](https://github.com/clymbclinical/siera/issues/215)).

- Added per-(category x category) risk differences for analyses with two
  data-driven inner groupings, such as one risk difference per system
  organ class and preferred term combination. A new method template,
  `risk_difference_per_group_pair`, loops the distinct combinations of
  the second and third grouping variables observed in the analysis
  subset, computes each risk difference with
  [`cardx::ard_stats_prop_test()`](https://pharmaverse.github.io/cardx/reference/ard_stats_prop_test.html),
  and stamps both category levels onto the ARD rows. It reuses the
  existing `AG_var3` valueSource, so no change to
  [`readARS()`](https://clymbclinical.github.io/siera/reference/readARS.md)
  was required. Validated on the eTFL “Adverse Events by System Organ
  Class and Preferred Term” table against an independent
  [`stats::prop.test()`](https://rdrr.io/r/stats/prop.test.html)
  recomputation over every observed combination
  ([\#172](https://github.com/clymbclinical/siera/issues/172)).

- Fixed data subsets whose single top-level condition is a multi-value
  `IN` or `NOTIN` silently filtering on the wrong values when read from
  JSON. The value list was collapsed into one string, so an `IN` subset
  selected no records and a `NOTIN` subset excluded none (e.g. “AEs
  leading to dose modification”,
  `AEACN NOTIN ["NOT APPLICABLE", "DOSE NOT CHANGED"]`, counted every
  subject with any AE). The JSON path now matches the XLSX path, which
  was unaffected
  ([\#211](https://github.com/clymbclinical/siera/issues/211)).

- Fixed multi-value `IN` and `NOTIN` conditions read from **xlsx** ARS
  files silently dropping records. A cell such as `POSSIBLE | PROBABLE`
  (the `" | "` separator used by TFL Designer and CDISC’s
  `excel2ars.py`) was split into `"POSSIBLE "` (with a trailing blank)
  and `"PROBABLE"`, so every value but the last matched nothing. This
  affected data subsets and pre-defined group conditions: in the bundled
  Common Safety Displays example, subjects with a drug-related
  treatment-emergent adverse event were counted as 23/50/49 instead of
  43/70/72. Each value is now trimmed; JSON input was not affected
  ([\#213](https://github.com/clymbclinical/siera/issues/213)).

- Fixed
  [`readARS()`](https://clymbclinical.github.io/siera/reference/readARS.md)
  aborting on **xlsx** ARS files whose methods carry documentation
  references. The `AnalysisMethodDocumentRefs` sheet holds a method’s
  documentation references (e.g. a SAP section) as well as its
  code-template reference, and every row was resolved as a code
  template - so a method resolved from a method library failed with
  “location does not exist: ./sap.pdf” whenever its documentation row
  came first. Rows with `referenceType` `Documentation` are now ignored
  by code generation
  ([\#214](https://github.com/clymbclinical/siera/issues/214)).

- Fixed
  [`readARS()`](https://clymbclinical.github.io/siera/reference/readARS.md)
  failing on ARS JSON that writes some condition values as a single
  value (`"value": "Y"`) and others as an array (`"value": ["A", "B"]`).
  jsonlite read the two forms into different column types and combining
  the data subsets aborted; both forms are now read, whichever tool
  wrote the file
  ([\#217](https://github.com/clymbclinical/siera/issues/217)).

- Fixed
  [`readARS()`](https://clymbclinical.github.io/siera/reference/readARS.md)
  aborting on ARS JSON that writes an empty array for an operation’s
  `referencedOperationRelationships` or an analysis’s
  `referencedAnalysisOperations`. Both are valid ARS, and `[]` is now
  read as “no relationships”, exactly like an absent field
  ([\#230](https://github.com/clymbclinical/siera/issues/230)).

- Changed the bundled demo reporting event
  `Common_Safety_Displays_cards.json` (used by the README, the vignettes
  and `ARD_script_example("ARD_Out14-1-1.R")`) so its demographics
  output follows its own ARS groupings. The age group, sex, ethnicity
  and race n (%) analyses use a new method,
  `Mth01_CatVar_Summ_ByPreGrp`, with the
  `categorical_summary_per_predefined_group` template, and the
  chi-square tests use `chisq_per_predefined_group`. The ARD now reports
  the defined age groups `< 65` and `>= 65` (`AGEGR1` IN `65-80`, `>80`:
  72 / 73 / 76 subjects, previously the three `AGEGR1` categories), all
  nine defined race groups (zero-filled where no subject has that race,
  previously only the three observed), a group id on every row, and the
  age-group chi-square over the two defined groups (p = 0.4239,
  previously 0.1439 over the three categories). The deprecated xlsx twin
  is unchanged
  ([\#216](https://github.com/clymbclinical/siera/issues/216)).

- Changed the categorical n (%) template (`categorical_summary` in the
  method library, and the demo reporting event’s adverse-event analyses)
  so its result rows carry the ARS analysis variable in `variable`
  (e.g. `USUBJID`, with `variable_level` NA) instead of the internal
  counting column `dummy` / `dummyvar`. Statistic values are unchanged
  ([\#231](https://github.com/clymbclinical/siera/issues/231)).

- Changed the level of a pre-defined group in the per-group-condition
  templates (`categorical_summary_per_predefined_group`, its overall
  variant and `chisq_per_predefined_group`) from the group’s first
  condition value to its ARS group **name**. A group covering several
  values now reads as one category: the demo’s age group
  `AGEGR1 IN ("65-80", ">80")` is labelled `≥ 65 years` rather than
  `65-80`, and single-value groups carry their names too (`Male` rather
  than `M`). Group ids and statistics are unchanged. Generated scripts
  write such names as portable string literals, with line breaks and
  non-ASCII characters escaped
  ([\#232](https://github.com/clymbclinical/siera/issues/232)).

- Fixed zero-event risk-difference analyses returning `NA` instead of
  `0`. Methods that compute over the full population (templates
  referencing `df_poptot`, e.g. risk differences) now bypass the
  empty-data subset guard, so an analysis with no events emits the
  conventional risk difference of `0` with a `[0, 0]` confidence
  interval ([\#156](https://github.com/clymbclinical/siera/issues/156)).

- Accepted SAS transport (`.xpt`) ADaM datasets in addition to CSV.
  [`readARS()`](https://clymbclinical.github.io/siera/reference/readARS.md)
  chooses the reader for each ADaM dataset from its file extension
  (`.csv` via
  [`readr::read_csv()`](https://readr.tidyverse.org/reference/read_delim.html),
  `.xpt` via
  [`haven::read_xpt()`](https://haven.tidyverse.org/reference/read_xpt.html)),
  with no new argument; the file lookup is case-insensitive so
  lower-case submission file names (e.g. `adsl.xpt`) match upper-case
  ARS dataset names. Reading `.xpt` requires the `haven` package.

- Fixed
  [`readARS()`](https://clymbclinical.github.io/siera/reference/readARS.md)
  crash when ARS metadata contains no `referencedAnalysisOperations`
  (continuous-only tables such as shift tables) by ensuring accumulator
  frames are initialised with their merge key columns.

- Normalised Windows backslashes in ADaM file paths to forward slashes
  so generated scripts run correctly on both Windows and Unix systems.

- Added CDISC ARD-compliant column stamping: generated scripts now write
  `group[n]_groupingId`, `group[n]_groupId` (for pre-defined groups) and
  `group[n]_groupValue` (for data-driven groupings) onto each ARD row.

- Supported arbitrarily deep nesting in `mainListOfContents` via a
  recursive LOPA extraction helper, removing the previous three-level
  hard limit.

- Expanded support for multi-value ARS group conditions (`IN`/`NOTIN`)
  by unnesting `condition.value` list columns in the JSON parser.

- Coerced `*_level` columns to character on each individual ARD frame
  before `bind_rows`, preventing type conflicts between continuous and
  categorical analyses.

- Allowed more than three grouping factors per analysis.

- Updated bundled `cards_constructs.xlsx` example file and extended test
  coverage across metadata parsing, ADaM loading, and ARD script
  generation.

## siera 0.5.5

CRAN release: 2025-12-01

- Strengthened analysis method validation with clear errors for missing
  or undefined `MethodId` values and warnings when method templates or
  parameter value sources cannot be resolved.
- Added guardrails for analysis set generation that warn on missing or
  incomplete metadata and fall back to the unfiltered analysis dataset
  when needed.
- Tightened ARS metadata ingestion by requiring `analysisSets`
  definitions in JSON and the analysis code template sheets in Excel
  workbooks.
- Expanded test coverage for analysis methods, analysis sets, and data
  subset condition handling to capture more metadata edge cases.

## siera 0.5.4

CRAN release: 2025-09-25

- Comprehensive testing added: checking generated ARD result values
- added warning messages with cli()
- cover scenarios for bigN vs table-level subsetting

## siera 0.5.3

CRAN release: 2025-08-28

- Cover scenario of multi-value DataSubsets
- Cover scenario of overlapping variables in ADSL merge

## siera 0.5.2

CRAN release: 2025-08-25

- Added conditional operators to cover EQ, NE, GE, GT, LE, LT

## siera 0.5.0

CRAN release: 2025-07-29

- readARS function to ingest xlsx, json and CDISC example

## siera 0.4.0

CRAN release: 2025-07-18

- addition of readARS_xl function
- example added of {cards} in AnalysisMethodCodeTemplate

## siera 0.3.0

CRAN release: 2025-03-03

- dynamic recognition of ADaMs

## siera 0.1.0

CRAN release: 2025-02-10

- Initial CRAN submission.
