# Tests for .generate_population_code() / .resolve_analysis_set() (#197):
# populations are derived per analysis from metadata, never from the position
# of an analysis within its output.

pop_code <- function(...) {
  siera:::`.generate_population_code`(...)
}

expect_code_lines <- function(code, expected) {
  lines <- strsplit(code, "\n", fixed = TRUE)[[1]]
  if (length(lines) > 0 && lines[[1]] == "") {
    lines <- lines[-1]
  }
  testthat::expect_equal(lines, expected)
}

saf_set <- function(id = "AS1", dataset = "ADSL", variable = "SAFFL",
                    comparator = "EQ", value = "Y", name = "Safety") {
  tibble::tibble(
    id = id,
    condition_dataset = dataset,
    condition_variable = variable,
    condition_comparator = comparator,
    condition_value = value,
    name = name
  )
}

trt_grouping <- tibble::tibble(
  id = c("AG_TRT", "AG_SOC", "AG_PARAM"),
  groupingDataset = c("ADSL", "ADAE", "ADLB")
)

subsets <- tibble::tibble(
  id = c("DS_TEAE", "DS_LB"),
  condition_dataset = c("ADAE", "ADLB")
)

anas_for <- function(ids) tibble::tibble(listItem_analysisId = ids)

test_that("single set on the analysis dataset: one filter, subject-level frames", {
  analyses <- tibble::tibble(
    id = c("AN1", "AN2"),
    dataset = c("ADSL", "ADSL"),
    variable = c("USUBJID", "AGE"),
    analysisSetId = "AS1",
    groupingId1 = "AG_TRT",
    dataSubsetId = NA_character_
  )

  res <- pop_code(anas_for(c("AN1", "AN2")), analyses, saf_set(), trt_grouping, subsets)

  expect_code_lines(res$code, c(
    "# Apply Analysis Set ---",
    "df_pop <- dplyr::filter(ADSL,",
    "            SAFFL == 'Y')",
    "df_poptot <- df_pop"
  ))
  expect_equal(res$frames, c(AN1 = "df_poptot", AN2 = "df_poptot"))
  expect_equal(res$poptot, c(AN1 = "df_poptot", AN2 = "df_poptot"))
})

test_that("content analyses merge, while a bigN declared on ADAE stays subject-level", {
  # In the eTFL AE tables the bigN analysis declares dataset = ADAE with
  # variable USUBJID; it must still count every subject in the population.
  analyses <- tibble::tibble(
    id = c("BIGN", "TEAE", "SOC"),
    dataset = "ADAE",
    variable = "USUBJID",
    analysisSetId = "AS1",
    groupingId1 = "AG_TRT",
    groupingId2 = c(NA, NA, "AG_SOC"),
    dataSubsetId = c(NA, "DS_TEAE", NA)
  )

  res <- pop_code(anas_for(analyses$id), analyses, saf_set(), trt_grouping, subsets)

  expect_code_lines(res$code, c(
    "# Apply Analysis Set ---",
    "overlap <- intersect(names(ADSL), names(ADAE))",
    "overlapfin <- setdiff(overlap, 'USUBJID')",
    "df_pop <- dplyr::filter(ADSL,",
    "            SAFFL == 'Y') |>",
    "            merge(ADAE |> dplyr::select(-dplyr::all_of(overlapfin)),",
    "                  by = 'USUBJID',",
    "                  all = FALSE)",
    "df_poptot = dplyr::filter(ADSL,",
    "            SAFFL == 'Y')"
  ))
  # subset on ADAE and grouping on ADAE both need the merged frame
  expect_equal(res$frames, c(BIGN = "df_poptot", TEAE = "df_pop", SOC = "df_pop"))
})

test_that("a second bigN anywhere in the output gets the subject-level frame", {
  # e.g. a Total treatment column: two population counts, not by position
  analyses <- tibble::tibble(
    id = c("TEAE", "BIGN", "BIGN_TOT"),
    dataset = "ADAE",
    variable = "USUBJID",
    analysisSetId = "AS1",
    groupingId1 = c("AG_TRT", "AG_TRT", NA),
    dataSubsetId = c("DS_TEAE", NA, NA)
  )

  res <- pop_code(anas_for(analyses$id), analyses, saf_set(), trt_grouping, subsets)

  expect_equal(
    res$frames,
    c(TEAE = "df_pop", BIGN = "df_poptot", BIGN_TOT = "df_poptot")
  )
})

test_that("a non-USUBJID variable on a content dataset needs the merged frame", {
  analyses <- tibble::tibble(
    id = c("BIGN", "AVAL"),
    dataset = c("ADSL", "ADEXSUM"),
    variable = c("USUBJID", "AVAL"),
    analysisSetId = "AS1",
    groupingId1 = "AG_TRT",
    dataSubsetId = NA_character_
  )

  res <- pop_code(anas_for(analyses$id), analyses, saf_set(), trt_grouping, subsets)

  expect_match(res$code, "merge(ADEXSUM", fixed = TRUE)
  expect_equal(res$frames, c(BIGN = "df_poptot", AVAL = "df_pop"))
})

test_that("one set merged onto two content datasets gets one frame per dataset", {
  analyses <- tibble::tibble(
    id = c("BIGN", "AE", "LB"),
    dataset = c("ADSL", "ADAE", "ADLB"),
    variable = "USUBJID",
    analysisSetId = "AS1",
    groupingId1 = "AG_TRT",
    dataSubsetId = c(NA, "DS_TEAE", "DS_LB")
  )

  res <- pop_code(anas_for(analyses$id), analyses, saf_set(), trt_grouping, subsets)

  expect_equal(res$frames, c(BIGN = "df_poptot", AE = "df_pop__ADAE", LB = "df_pop__ADLB"))
  expect_match(res$code, "df_pop__ADAE <- dplyr::filter(ADSL,", fixed = TRUE)
  expect_match(res$code, "merge(ADAE |>", fixed = TRUE)
  expect_match(res$code, "df_pop__ADLB <- dplyr::filter(ADSL,", fixed = TRUE)
  expect_match(res$code, "merge(ADLB |>", fixed = TRUE)
  expect_match(res$code, "df_poptot = dplyr::filter(ADSL,", fixed = TRUE)
})

test_that("an analysis touching two content datasets aborts", {
  analyses <- tibble::tibble(
    id = "AN1",
    dataset = "ADAE",
    variable = "USUBJID",
    analysisSetId = "AS1",
    groupingId1 = "AG_PARAM",
    dataSubsetId = "DS_TEAE"
  )

  expect_error(
    pop_code(anas_for("AN1"), analyses, saf_set(), trt_grouping, subsets),
    "more than one dataset"
  )
})

test_that("each analysis set gets its own suffixed frames", {
  sets <- dplyr::bind_rows(
    saf_set("AS_ALL", variable = "ARM", comparator = "NE", value = "",
            name = "  All Subjects\n[1]"),
    saf_set("AS_PP", variable = "PPROTFL", name = NA_character_)
  )
  analyses <- tibble::tibble(
    id = c("AN1", "AN2", "AN3"),
    dataset = "ADSL",
    variable = "USUBJID",
    analysisSetId = c("AS_ALL", "AS_PP", "AS_ALL"),
    groupingId1 = "AG_TRT",
    dataSubsetId = NA_character_
  )

  res <- pop_code(anas_for(analyses$id), analyses, sets, trt_grouping, subsets)

  expect_code_lines(res$code, c(
    "# Apply Analysis Set ---",
    "# Analysis set: AS_ALL - All Subjects [1]",
    "df_pop__AS_ALL <- dplyr::filter(ADSL,",
    "            ARM != '')",
    "df_poptot__AS_ALL <- df_pop__AS_ALL",
    "",
    "# Analysis set: AS_PP",
    "df_pop__AS_PP <- dplyr::filter(ADSL,",
    "            PPROTFL == 'Y')",
    "df_poptot__AS_PP <- df_pop__AS_PP"
  ))
  expect_equal(
    res$frames,
    c(AN1 = "df_poptot__AS_ALL", AN2 = "df_poptot__AS_PP", AN3 = "df_poptot__AS_ALL")
  )
  expect_equal(res$poptot, res$frames)
})

test_that("a missing analysis set id warns and falls back to the unfiltered dataset", {
  analyses <- tibble::tibble(id = "AN1", dataset = "ADSL")

  expect_warning(
    res <- pop_code(anas_for("AN1"), analyses, saf_set()),
    "missing an analysisSetId"
  )
  # historical fallback layout: no leading blank line
  expect_equal(res$code, "# Apply Analysis Set ---\ndf_pop <- ADSL\ndf_poptot <- df_pop\n")
  expect_equal(res$frames, c(AN1 = "df_poptot"))
})

test_that("a set-less analysis alongside a real set is named 'unspecified'", {
  analyses <- tibble::tibble(
    id = c("AN1", "AN2"),
    dataset = c("ADSL", "ADAE"),
    variable = c("USUBJID", "AETERM"),
    analysisSetId = c("AS1", NA)
  )

  expect_warning(
    res <- pop_code(anas_for(analyses$id), analyses, saf_set()),
    "AN2: Analysis is missing an analysisSetId"
  )
  expect_match(res$code, "# Analysis set: (none)", fixed = TRUE)
  # unfiltered fallback populations are never merged
  expect_match(res$code, "df_pop__unspecified <- ADAE", fixed = TRUE)
  expect_equal(res$frames, c(AN1 = "df_poptot__AS1", AN2 = "df_poptot__unspecified"))
})

test_that("an analysis absent from the Analyses metadata falls back without a dataset", {
  expect_warning(
    res <- pop_code(anas_for("GHOST"), tibble::tibble(id = "AN1", dataset = "ADSL"), saf_set()),
    "missing an analysisSetId"
  )
  expect_match(res$code, "df_pop <- df_pop", fixed = TRUE)
})

test_that("absent AnalysisSets metadata warns and falls back", {
  analyses <- tibble::tibble(id = "AN1", dataset = "ADSL", analysisSetId = "AS1")
  expect_warning(
    res <- pop_code(anas_for("AN1"), analyses, NULL),
    "AnalysisSets metadata not supplied"
  )
  expect_match(res$code, "df_pop <- ADSL", fixed = TRUE)
})

test_that("an unknown analysis set id warns and falls back", {
  analyses <- tibble::tibble(id = "AN1", dataset = "ADSL", analysisSetId = "AS_NOPE")
  expect_warning(
    pop_code(anas_for("AN1"), analyses, saf_set()),
    "AnalysisSet AS_NOPE not found"
  )
})

test_that("missing analysis set components warn the user and fall back", {
  analyses <- tibble::tibble(id = "AN1", dataset = "ADSL", analysisSetId = "AS1")
  expect_warning(
    res <- pop_code(anas_for("AN1"), analyses, saf_set(variable = NA_character_)),
    "missing condition variable"
  )
  expect_match(res$code, "df_pop <- ADSL", fixed = TRUE)
})

test_that("comparators are translated and odd values are preserved", {
  analyses <- tibble::tibble(id = "AN1", dataset = "ADSL", analysisSetId = "AS1")
  cmp <- function(comparator, value = "1") {
    pop_code(anas_for("AN1"), analyses,
             saf_set(variable = "X", comparator = comparator, value = value))$code
  }
  expect_match(cmp("GE"), "X >= '1'", fixed = TRUE)
  expect_match(cmp("GT"), "X > '1'", fixed = TRUE)
  expect_match(cmp("LE"), "X <= '1'", fixed = TRUE)
  expect_match(cmp("LT"), "X < '1'", fixed = TRUE)
  expect_match(cmp("NE"), "X != '1'", fixed = TRUE)
  # unknown comparators pass through unchanged
  expect_match(cmp("%in%"), "X %in% '1'", fixed = TRUE)
  # regex metacharacters are kept literally
  expect_match(cmp("EQ", "A (High)"), "X == 'A (High)'", fixed = TRUE)
  # a missing value becomes an empty string
  expect_match(cmp("EQ", NA_character_), "X == ''", fixed = TRUE)
})

test_that("a NULL list-column condition value and a nameless set are handled", {
  sets <- tibble::tibble(
    id = c("AS1", "AS2"),
    condition_dataset = "ADSL",
    condition_variable = c("SAFFL", "ITTFL"),
    condition_comparator = "EQ",
    condition_value = list(NULL, "Y")
  )
  analyses <- tibble::tibble(
    id = c("AN1", "AN2"), dataset = "ADSL", analysisSetId = c("AS1", "AS2")
  )

  res <- pop_code(anas_for(analyses$id), analyses, sets)
  expect_match(res$code, "SAFFL == ''", fixed = TRUE)
  expect_match(res$code, "# Analysis set: AS2\n", fixed = TRUE)
})

# Filter-less analysis sets (#200) ----
all_set <- function(id = "AS_ALL", compound = NA_character_) {
  tibble::tibble(
    id = id,
    condition_dataset = NA_character_,
    condition_variable = NA_character_,
    condition_comparator = NA_character_,
    condition_value = list(NULL),
    compoundExpression_logicalOperator = compound,
    name = "All Subjects"
  )
}

test_that("a filter-less set is the unfiltered ADSL, silently", {
  analyses <- tibble::tibble(
    id = c("AN1", "AN2"),
    dataset = "ADSL",
    variable = c("USUBJID", "AGE"),
    analysisSetId = "AS_ALL",
    groupingId1 = "AG_TRT"
  )

  expect_no_warning(
    res <- pop_code(anas_for(analyses$id), analyses, all_set(), trt_grouping, subsets)
  )
  # a real set, not the fallback: the leading blank line is kept
  expect_equal(res$code, "\n# Apply Analysis Set ---\ndf_pop <- ADSL\ndf_poptot <- df_pop\n")
  expect_equal(res$frames, c(AN1 = "df_poptot", AN2 = "df_poptot"))
})

test_that("a filter-less set prefers ADSL and merges onto content datasets", {
  # the bigN may be listed after the content analyses
  analyses <- tibble::tibble(
    id = c("TEAE", "BIGN"),
    dataset = c("ADAE", "ADSL"),
    variable = "USUBJID",
    analysisSetId = "AS_ALL",
    groupingId1 = "AG_TRT",
    dataSubsetId = c("DS_TEAE", NA)
  )

  expect_no_warning(
    res <- pop_code(anas_for(analyses$id), analyses, all_set(), trt_grouping, subsets)
  )
  expect_code_lines(res$code, c(
    "# Apply Analysis Set ---",
    "overlap <- intersect(names(ADSL), names(ADAE))",
    "overlapfin <- setdiff(overlap, 'USUBJID')",
    "df_pop <- ADSL |>",
    "            merge(ADAE |> dplyr::select(-dplyr::all_of(overlapfin)),",
    "                  by = 'USUBJID',",
    "                  all = FALSE)",
    "df_poptot = ADSL"
  ))
  expect_no_match(res$code, "filter(", fixed = TRUE)
  expect_equal(res$frames, c(TEAE = "df_pop", BIGN = "df_poptot"))
})

test_that("a filter-less set without an ADSL analysis uses the first dataset", {
  analyses <- tibble::tibble(
    id = c("AE1", "AE2"),
    dataset = "ADAE",
    variable = c("USUBJID", "AETERM"),
    analysisSetId = "AS_ALL"
  )

  expect_no_warning(
    res <- pop_code(anas_for(analyses$id), analyses, all_set())
  )
  expect_match(res$code, "df_pop <- ADAE\ndf_poptot <- df_pop", fixed = TRUE)
})

test_that("a filter-less set merged from a non-ADSL dataset warns", {
  analyses <- tibble::tibble(
    id = c("EX", "AE"),
    dataset = c("ADEXSUM", "ADAE"),
    variable = c("AVAL", "AETERM"),
    analysisSetId = "AS_ALL"
  )

  expect_warning(
    res <- pop_code(anas_for(analyses$id), analyses, all_set()),
    "none of its analyses is on ADSL"
  )
  expect_match(res$code, "df_pop <- ADEXSUM |>", fixed = TRUE)
  expect_match(res$code, "df_poptot = ADEXSUM", fixed = TRUE)
})

test_that("a set without any filter columns is filter-less", {
  analyses <- tibble::tibble(id = "AN1", dataset = "ADSL", analysisSetId = "AS_ALL")
  sets <- tibble::tibble(id = "AS_ALL")

  expect_no_warning(res <- pop_code(anas_for("AN1"), analyses, sets))
  expect_equal(res$code, "\n# Apply Analysis Set ---\ndf_pop <- ADSL\ndf_poptot <- df_pop\n")
})

test_that("a compound-expression set is not mistaken for a filter-less one", {
  analyses <- tibble::tibble(id = "AN1", dataset = "ADSL", analysisSetId = "AS_ALL")

  expect_warning(
    res <- pop_code(anas_for("AN1"), analyses, all_set(compound = "AND")),
    "missing condition dataset, condition variable, condition comparator"
  )
  expect_match(res$code, "df_pop <- ADSL", fixed = TRUE)
})

test_that("readARS() runs an ARS whose analysis sets have no condition (#200)", {
  skip_on_cran()

  src <- jsonlite::fromJSON(
    ARS_example("Common_Safety_Displays_cards.json"),
    simplifyVector = FALSE
  )
  src$analysisSets <- lapply(src$analysisSets, function(s) {
    s$condition <- NULL
    s
  })
  ars_file <- withr::local_tempfile(fileext = ".json")
  jsonlite::write_json(src, ars_file, auto_unbox = TRUE, null = "null")
  output_dir <- withr::local_tempdir()
  adam_dir <- system.file("extdata", package = "siera")

  expect_no_warning(
    readARS(ars_file, output_dir, adam_dir, spec_output = "Out14-3-1-1")
  )

  script <- file.path(output_dir, "ARD_Out14-3-1-1.R")
  code <- paste(readLines(script), collapse = "\n")
  # the AE analyses get the whole of ADSL merged onto ADAE, the bigN all of ADSL
  expect_match(code, "df_pop <- ADSL |>\n            merge(ADAE", fixed = TRUE)
  expect_match(code, "df_poptot = ADSL\n", fixed = TRUE)
  expect_no_match(code, "dplyr::filter(ADSL,", fixed = TRUE)

  e <- new.env(parent = baseenv())
  suppressWarnings(suppressPackageStartupMessages(source(script, local = e, chdir = TRUE)))
  ard <- e$ARD
  big_n <- unlist(ard$stat[ard$AnalysisId == "An01_05_SAF_Summ_ByTrt"])
  adsl <- utils::read.csv(file.path(adam_dir, "ADSL.csv"))
  expect_equal(sum(big_n), nrow(adsl))
})

test_that("IN and NOTIN analysis set conditions use the full value vector (#246)", {
  analyses <- tibble::tibble(id = "AN1", dataset = "ADSL", analysisSetId = "AS1")
  gen <- function(variable, comparator, value) {
    sets <- tibble::tibble(
      id = "AS1",
      condition_dataset = "ADSL",
      condition_variable = variable,
      condition_comparator = comparator,
      condition_value = list(value),
      name = "Set 1"
    )
    pop_code(anas_for("AN1"), analyses, sets)$code
  }

  expect_match(gen("TRT01AN", "IN", c("1", "2")), "TRT01AN %in% c(1, 2)", fixed = TRUE)
  expect_match(gen("TRT01AN", "NOTIN", c("1", "2")), "!(TRT01AN %in% c(1, 2))", fixed = TRUE)
  expect_match(
    gen("TRT01A", "IN", c(" Placebo ", "Xanomeline Low Dose")),
    "TRT01A %in% c('Placebo', 'Xanomeline Low Dose')",
    fixed = TRUE
  )
  expect_match(
    gen("ARM", "NOTIN", c("Screen Failure", "Not Assigned")),
    "!(ARM %in% c('Screen Failure', 'Not Assigned'))",
    fixed = TRUE
  )
  expect_match(gen("TRT01AN", "IN", "1"), "TRT01AN %in% c(1)", fixed = TRUE)
  expect_match(gen("TRT01A", "NOTIN", "Placebo"), "!(TRT01A %in% c('Placebo'))", fixed = TRUE)
  expect_match(gen("TRT01AN", "IN", NULL), "TRT01AN %in% c('')", fixed = TRUE)
  expect_match(gen("TRT01AN", "NOTIN", character(0)), "!(TRT01AN %in% c(''))", fixed = TRUE)
  expect_match(gen("TRT01AN", "IN", NA_character_), "TRT01AN %in% c('')", fixed = TRUE)
})

test_that("readARS() generates valid IN and NOTIN population filters from JSON (#246)", {
  base_src <- jsonlite::fromJSON(
    ARS_example("Common_Safety_Displays_cards.json"),
    simplifyVector = FALSE
  )
  adam_dir <- system.file("extdata", package = "siera")
  adsl <- utils::read.csv(file.path(adam_dir, "ADSL.csv"))

  src_in <- base_src
  src_in$analysisSets[[2]]$condition <- list(
    dataset = "ADSL",
    variable = "TRT01AN",
    comparator = "IN",
    value = list("1", "2")
  )
  ars_in <- withr::local_tempfile(fileext = ".json")
  jsonlite::write_json(src_in, ars_in, auto_unbox = TRUE, null = "null")

  out_in <- withr::local_tempdir()
  expect_no_warning(
    readARS(ars_in, out_in, adam_dir, spec_output = "Out14-1-1")
  )
  script_in <- file.path(out_in, "ARD_Out14-1-1.R")
  code_in <- paste(readLines(script_in), collapse = "\n")
  expect_match(code_in, "dplyr::filter(ADSL,\n            TRT01AN %in% c(1, 2))", fixed = TRUE)
  expect_no_error(parse(file = script_in))

  src_notin <- base_src
  src_notin$analysisSets[[2]]$condition <- list(
    dataset = "ADSL",
    variable = "TRT01A",
    comparator = "NOTIN",
    value = list("Placebo", "Xanomeline High Dose")
  )
  ars_notin <- withr::local_tempfile(fileext = ".json")
  jsonlite::write_json(src_notin, ars_notin, auto_unbox = TRUE, null = "null")

  out_notin <- withr::local_tempdir()
  expect_no_warning(
    readARS(ars_notin, out_notin, adam_dir, spec_output = "Out14-3-1-1")
  )
  script_notin <- file.path(out_notin, "ARD_Out14-3-1-1.R")
  code_notin <- paste(readLines(script_notin), collapse = "\n")
  expect_match(
    code_notin,
    "dplyr::filter(ADSL,\n            !(TRT01A %in% c('Placebo', 'Xanomeline High Dose')))",
    fixed = TRUE
  )
  expect_no_error(parse(file = script_notin))

  # Evaluate the generated population filter expressions against ADSL directly.
  adae <- utils::read.csv(file.path(adam_dir, "ADAE.csv"))
  eval_df_pop <- function(path) {
    exprs <- as.list(parse(file = path))
    pop_exprs <- Filter(function(e) {
      grepl("^(overlap|overlapfin|df_pop) <-", paste(deparse(e), collapse = " "))
    }, exprs)
    env <- new.env(parent = globalenv())
    env$ADSL <- adsl
    env$ADAE <- adae
    for (e in pop_exprs) eval(e, envir = env)
    env$df_pop
  }
  expect_equal(sort(unique(eval_df_pop(script_in)$TRT01AN)), c(1, 2))
  expect_equal(unique(eval_df_pop(script_notin)$TRT01A), "Xanomeline Low Dose")
})
