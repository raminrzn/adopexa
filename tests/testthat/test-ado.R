cases <- jsonlite::fromJSON(test_path("ado_reference_cases.json"), simplifyVector = FALSE)

test_that("the independent reference cases are reproduced", {
  for (r in cases) {
    i <- r$input
    o <- ado_index(i$age, i$mmrc, i$fev1_pct)
    info <- jsonlite::toJSON(i, auto_unbox = TRUE)
    expect_equal(o$linear_predictor, r$linear_predictor, tolerance = 1e-12, info = info)
    expect_equal(o$risk_3y_equation, r$risk, tolerance = 1e-12, info = info)
    expect_identical(o$ado_score, as.numeric(r$score), info = info)
    expect_identical(o$risk_3y_score_table_percent, r$table4, info = info)
  }
})

test_that("Table 2 column beta x (W - W_reference) is reproduced for all 12 categories", {
  # Puhan 2012, Table 2: FEV1 0.418 0.864 1.282 1.786; mMRC 0.259 0.517 0.776 1.034;
  # age 0.703 1.406 2.109 2.812 (reference midpoints 87.0, 0 and 44.5).
  # Published to 3 decimals, rounding half up (0.2585 is printed as 0.259).
  cf <- unlist(ado_index(61, 1, 66)$coefficients)
  near <- function(x, pub) expect_true(all(abs(x - pub) <= 0.0005 + 1e-9), info = paste(x, collapse = " "))
  near(cf[["fev1_pct"]] * (c(72.5, 57.0, 42.5, 25.0) - 87.0), c(0.418, 0.864, 1.282, 1.786))
  near(cf[["mmrc"]] * (1:4 - 0), c(0.259, 0.517, 0.776, 1.034))
  near(cf[["age"]] * (c(54.5, 64.5, 74.5, 84.5) - 44.5), c(0.703, 1.406, 2.109, 2.812))
})

test_that("Table 2 points follow from 1 point per 0.40, rounded", {
  v <- c(0.418, 0.864, 1.282, 1.786, 0.259, 0.517, 0.776, 1.034, 0.703, 1.406, 2.109, 2.812)
  expect_equal(round(v / 0.40), c(1, 2, 3, 4, 1, 1, 2, 3, 2, 4, 5, 7))
  pts <- function(a, m, f) unlist(ado_index(a, m, f)$points)
  expect_equal(pts(44.5, 0, 87), c(fev1_pct = 0, mmrc = 0, age = 0))
  expect_equal(pts(54.5, 1, 72.5), c(fev1_pct = 1, mmrc = 1, age = 2))
  expect_equal(pts(64.5, 2, 57), c(fev1_pct = 2, mmrc = 1, age = 4))
  expect_equal(pts(74.5, 3, 42.5), c(fev1_pct = 3, mmrc = 2, age = 5))
  expect_equal(pts(84.5, 4, 25), c(fev1_pct = 4, mmrc = 3, age = 7))
})

test_that("Table 4 end points and the equation at the category midpoints", {
  lo <- ado_index(44.5, 0, 87)
  hi <- ado_index(84.5, 4, 25)
  expect_identical(c(lo$ado_score, lo$risk_3y_score_table_percent), c(0, 0.7))
  expect_identical(c(hi$ado_score, hi$risk_3y_score_table_percent), c(14, 64.5))
  expect_identical(hi$risk_3y_score_table_ci95, c(61.2, 67.7))
  # Consistency of the uncentred equation with Table 4 (0.7% and 64.5%):
  expect_equal(lo$risk_3y_equation_percent, 0.658, tolerance = 1e-3)
  expect_equal(hi$risk_3y_equation_percent, 64.89, tolerance = 1e-3)
})

test_that("band boundaries", {
  s <- function(a, m, f) ado_index(a, m, f)$ado_score
  expect_identical(s(40, 0, 81), 0)
  expect_identical(s(40, 0, 80.9), 1)
  expect_identical(s(40, 0, 65), 1)
  expect_identical(s(40, 0, 64.9), 2)
  expect_identical(s(40, 0, 50), 2)
  expect_identical(s(40, 0, 49.9), 3)
  expect_identical(s(40, 0, 36), 3)
  expect_identical(s(40, 0, 35.9), 4)
  expect_identical(s(49.9, 0, 90), 0)
  expect_identical(s(50, 0, 90), 2)
  expect_identical(s(60, 0, 90), 4)
  expect_identical(s(70, 0, 90), 5)
  expect_identical(s(80, 0, 90), 7)
  expect_match(ado_index(60, 0, 50.5)$notes[[1]], "Table 3")
  expect_length(ado_index(60, 0, 51)$notes, 0)
})

test_that("calling styles and aliases agree", {
  ref <- ado_index(72, 2, 42)$risk_3y_equation
  expect_equal(model_run(age = 72, mmrc = 2, fev1_pct = 42)$risk_3y_equation, ref)
  expect_equal(model_run(list(age = "72", dyspnoea = "2", fev1 = "42"))$risk_3y_equation, ref)
  g <- jsonlite::fromJSON(do.call(gateway, list(age = 72, mmrc = 2, fev1_pct = 42)))
  expect_equal(g$risk_3y_equation, ref, tolerance = 1e-15)
  for (s in get_sample_input()) expect_silent(do.call(model_run, s))
})

test_that("invalid inputs are rejected", {
  expect_error(ado_index(39, 1, 60), "age 40")
  expect_error(ado_index(60, 5, 60), "mmrc")
  expect_error(ado_index(60, 1.5, 60), "whole number")
  expect_error(ado_index(60, 1, 0.6), "fraction")
  expect_error(ado_index(60, 1, "abc"), "must be a number")
  expect_error(ado_index(NA, 1, 60), "finite number")
  expect_error(model_run(model_input = list(age = 60)), "Missing input")
})
