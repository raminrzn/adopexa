# Updated ADO index, 2012 (Puhan et al., BMJ Open 2012;2:e002152).
#
# Continuous model (Table 2 and Methods): logistic regression of 3-year all-cause
# death on FEV1 % predicted, mMRC dyspnoea (0-4) and age, refitted in 10 221
# people from five cohorts:
#   logit(p) = -5.640 - 0.0288 x FEV1 (% predicted) + 0.2585 x mMRC + 0.0703 x age (years)
# Coefficients are per unit, uncentred ("Constant of regression equation = -5.640").
#
# Point score, 0-14 (Table 2 categories; one point per 0.40 of the linear predictor):
#   FEV1 % pred: >=81: 0, >=65-80: 1, >=50-64: 2, >=36-49: 3, <=35: 4
#   mMRC:        0: 0, 1: 1, 2: 1, 3: 2, 4: 3
#   Age:         40-49: 0, 50-59: 2, 60-69: 4, 70-79: 5, >=80: 7
# Table 3 prints the FEV1 bands as 65-80, 51-64, 36-50, which disagrees with
# Table 2 at FEV1 = 50 (2 points in Table 2, 3 in Table 3). Table 2 is used: its
# band midpoints (57.0 and 42.5) are the ones the points were derived from.
# Non-integer values use the lower bound of each band (e.g. 35.5 < 36 -> 4 points).
#
# Score-to-risk (Table 4): three-year mortality, % (95% CI), per score.

.ad_coef <- c(intercept = -5.640, fev1_pct = -0.0288, mmrc = 0.2585, age = 0.0703)

.ad_table4 <- data.frame(
  score = 0:14,
  risk = c(0.7, 1.0, 1.6, 2.3, 3.4, 4.9, 7.2, 10.3, 14.5, 20.1, 27.2, 35.7, 45.1, 55.0, 64.5),
  lower = c(0.6, 0.9, 1.3, 2.0, 3.0, 4.5, 6.7, 9.7, 13.8, 19.1, 25.8, 33.7, 42.6, 52.0, 61.2),
  upper = c(0.9, 1.2, 1.8, 2.6, 3.7, 5.4, 7.7, 10.9, 15.3, 21.1, 28.6, 37.7, 47.7, 58.0, 67.7))

.ad_number <- function(x, name, lo, hi, hint = "") {
  if (is.list(x)) x <- unlist(x)
  if (length(x) != 1L) stop(name, " must be a single number.", call. = FALSE)
  if (is.character(x)) {
    v <- suppressWarnings(as.numeric(trimws(x)))
    if (is.na(v)) stop(name, " must be a number (use '.' as the decimal mark); got '", x, "'.",
                       call. = FALSE)
    x <- v
  }
  if (is.logical(x) || !is.numeric(x) || is.na(x) || !is.finite(x))
    stop(name, " must be a finite number.", call. = FALSE)
  if (x < lo || x > hi)
    stop(name, " must be between ", lo, " and ", hi, "; got ", x, ".", hint, call. = FALSE)
  as.numeric(x)
}

.ad_fev1_points <- function(f) if (f >= 81) 0 else if (f >= 65) 1 else if (f >= 50) 2 else if (f >= 36) 3 else 4
.ad_mmrc_points <- function(m) c(0, 1, 1, 2, 3)[m + 1]
.ad_age_points <- function(a) if (a >= 80) 7 else if (a >= 70) 5 else if (a >= 60) 4 else if (a >= 50) 2 else 0

#' Updated ADO index (2012)
#'
#' Three-year all-cause mortality in COPD from the updated ADO index of Puhan
#' et al. (BMJ Open 2012): the published logistic equation, and separately the
#' 0-14 point score with its published score-to-risk table.
#'
#' @param age Age, years (40 or older, as in the cohorts).
#' @param mmrc Dyspnoea on the modified MRC scale, an integer from 0 to 4.
#' @param fev1_pct FEV1 as % of predicted (post-bronchodilator where
#'   available), e.g. 55, not 0.55 or litres.
#' @return A list with `risk_3y_equation` (probability from the equation),
#'   `ado_score`, `points`, `risk_3y_score_table` with its 95% CI, the
#'   linear predictor and notes.
#' @export
ado_index <- function(age, mmrc, fev1_pct) {
  age <- .ad_number(age, "age", 40, 110,
                    " The 2012 cohorts and the point table start at age 40.")
  mmrc <- .ad_number(mmrc, "mmrc", 0, 4, " Use the modified MRC scale (0-4).")
  if (mmrc != round(mmrc)) stop("mmrc must be a whole number from 0 to 4; got ", mmrc, ".",
                                call. = FALSE)
  fev1_pct <- .ad_number(fev1_pct, "fev1_pct", 5, 200,
                         " Give FEV1 as % of predicted (e.g. 55), not a fraction or litres.")

  lp <- .ad_coef[["intercept"]] + .ad_coef[["fev1_pct"]] * fev1_pct +
    .ad_coef[["mmrc"]] * mmrc + .ad_coef[["age"]] * age
  p <- 1 / (1 + exp(-lp))

  pts <- c(fev1_pct = .ad_fev1_points(fev1_pct), mmrc = .ad_mmrc_points(mmrc),
           age = .ad_age_points(age))
  score <- sum(pts)
  row <- .ad_table4[.ad_table4$score == score, ]

  notes <- character(0)
  if (fev1_pct >= 50 && fev1_pct < 51)
    notes <- c(notes, paste("FEV1 of 50 to under 51% gets 2 points from Table 2; the paper's",
                            "Table 3 (band 36-50) would give 3."))
  list(
    risk_3y_equation = p,
    risk_3y_equation_percent = 100 * p,
    linear_predictor = lp,
    ado_score = score,
    points = as.list(pts),
    risk_3y_score_table_percent = row$risk,
    risk_3y_score_table_ci95 = c(row$lower, row$upper),
    labels = list(
      risk_3y_equation = paste("Individual probability of death within 3 years from the",
                               "published logistic equation (Table 2 coefficients and constant)."),
      ado_score = "Integer point score, 0-14 (Table 2 categories).",
      risk_3y_score_table_percent = paste("Published 3-year mortality for this score (Table 4,",
                                          "% with 95% CI), rounded to 0.1. It can differ from",
                                          "the equation, which uses the exact inputs.")),
    notes = as.list(notes),
    coefficients = as.list(.ad_coef))
}
