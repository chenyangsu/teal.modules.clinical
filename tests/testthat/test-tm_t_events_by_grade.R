testthat::test_that("template_events_by_grade generates standard expressions", {
  result <- template_events_by_grade(
    dataname = "adae",
    parentname = "adsl",
    arm_var = "ACTARM",
    hlt = "AEBODSYS",
    llt = "AEDECOD",
    label_hlt = "Body System or Organ Class",
    label_llt = "Dictionary-Derived Term",
    grade = "AESEV",
    label_grade = "Analysis Toxicity Grade",
    add_total = TRUE,
    drop_arm_levels = TRUE
  )

  res <- testthat::expect_silent(result)
  testthat::expect_snapshot(res)
})

testthat::test_that("template_events_by_grade generates standard expressions with pruning conditions", {
  result <- template_events_by_grade(
    dataname = "adae",
    parentname = "adsl",
    arm_var = "ACTARM",
    hlt = "AEBODSYS",
    llt = "AEDECOD",
    label_hlt = "Body System or Organ Class",
    label_llt = "Dictionary-Derived Term",
    grade = "AESEV",
    label_grade = "Severity/Intensity",
    prune_freq = 0.4,
    prune_diff = 0.1,
    add_total = TRUE,
    drop_arm_levels = TRUE
  )

  res <- testthat::expect_silent(result)
  testthat::expect_snapshot(res)
})

testthat::test_that("template_events_by_grade without adding total column option works as expected", {
  result <- template_events_by_grade(
    dataname = "adae",
    parentname = "adsl",
    arm_var = "ACTARM",
    hlt = "AEBODSYS",
    llt = "AEDECOD",
    label_hlt = "Body System or Organ Class",
    label_llt = "Dictionary-Derived Term",
    grade = "AESEV",
    label_grade = "Severity/Intensity",
    add_total = FALSE,
    drop_arm_levels = FALSE
  )

  res <- testthat::expect_silent(result)
  testthat::expect_snapshot(res)
})

testthat::test_that("template_events_by_grade with hlt only works", {
  result <- template_events_by_grade(
    dataname = "adae",
    parentname = "adsl",
    arm_var = "ACTARM",
    hlt = "AEBODSYS",
    llt = NULL,
    label_hlt = "Body System or Organ Class",
    label_llt = NULL,
    grade = "AESEV",
    label_grade = "Severity/Intensity",
    add_total = TRUE,
    drop_arm_levels = TRUE
  )

  res <- testthat::expect_silent(result)
  testthat::expect_snapshot(res)
})

testthat::test_that("template_events_col_by_grade generates standard expressions", {
  result <- template_events_col_by_grade(
    dataname = "adae",
    parentname = "adsl",
    arm_var = "ACTARM",
    hlt = "AEBODSYS",
    llt = "AEDECOD",
    label_hlt = "Body System or Organ Class",
    label_llt = "Dictionary-Derived Term",
    grade = "AETOXGR",
    label_grade = "Analysis Toxicity Grade",
    add_total = TRUE,
    drop_arm_levels = TRUE
  )

  res <- testthat::expect_silent(result)
  testthat::expect_snapshot(res)
})

testthat::test_that("template_events_col_by_grade works with custom values", {
  result <- template_events_col_by_grade(
    dataname = "adae",
    parentname = "adsl",
    arm_var = "ACTARM",
    hlt = NULL,
    llt = "AEDECOD",
    label_hlt = NULL,
    label_llt = "Dictionary-Derived Term",
    grade = "AETOXGR",
    label_grade = "Analysis Toxicity Grade",
    add_total = TRUE,
    drop_arm_levels = TRUE
  )

  res <- testthat::expect_silent(result)
  testthat::expect_snapshot(res)
})

testthat::test_that("template_events_col_by_grade without adding total column option works as expected", {
  result <- template_events_col_by_grade(
    dataname = "adae",
    parentname = "adsl",
    arm_var = "ACTARM",
    hlt = NULL,
    llt = "AEDECOD",
    label_hlt = NULL,
    label_llt = "Dictionary-Derived Term",
    grade = "AETOXGR",
    label_grade = "Analysis Toxicity Grade",
    add_total = FALSE,
    drop_arm_levels = TRUE
  )

  res <- testthat::expect_silent(result)
  testthat::expect_snapshot(res)
})

testthat::test_that("template_events_col_by_grade without dropping arm levels option works as expected", {
  result <- template_events_col_by_grade(
    dataname = "adae",
    parentname = "adsl",
    arm_var = "ACTARM",
    hlt = NULL,
    llt = "AEDECOD",
    label_hlt = NULL,
    label_llt = "Dictionary-Derived Term",
    grade = "AETOXGR",
    label_grade = "Analysis Toxicity Grade",
    add_total = FALSE,
    drop_arm_levels = FALSE
  )

  res <- testthat::expect_silent(result)
  testthat::expect_snapshot(res)
})

testthat::test_that("template_events_col_by_grade uses factor grade labels rather than level indices", {
  adsl <- data.frame(
    USUBJID = c("S1", "S2", "S3", "S4"),
    ACTARM = factor(c("A", "A", "A", "A")),
    stringsAsFactors = FALSE
  )
  adae <- data.frame(
    USUBJID = c("S1", "S2", "S3", "S4"),
    ACTARM = factor(c("A", "A", "A", "A")),
    AEBODSYS = factor(c("SOC1", "SOC1", "SOC1", "SOC1")),
    AEDECOD = factor(c("Term1", "Term1", "Term1", "Term1")),
    AETOXGR = factor(c("1", "2", "4", "5"), levels = c("", "1", "2", "3", "4", "5"))
  )
  attr(adae$AEBODSYS, "label") <- "SOC"
  attr(adae$AEDECOD, "label") <- "Term"

  exprs <- template_events_col_by_grade(
    dataname = "adae",
    parentname = "adsl",
    arm_var = "ACTARM",
    hlt = "AEBODSYS",
    llt = "AEDECOD",
    grade = "AETOXGR",
    add_total = FALSE,
    prune_freq = 0
  )

  eval_env <- new.env(parent = globalenv())
  eval_env$adsl <- adsl
  eval_env$adae <- adae
  withr::with_options(
    opts_partial_match_old,
    suppressMessages(for (expr in exprs) eval(expr, envir = eval_env))
  )

  testthat::expect_equal(as.character(eval_env$anl$MAXAETOXGR), c("1", "2", "4", "5"))
  mat <- rtables::matrix_form(eval_env$pruned_and_sorted_result)$strings
  term_row <- mat[nrow(mat), ]
  testthat::expect_equal(unname(term_row[2:5]), c("100", "50", "25", "25"))
})
