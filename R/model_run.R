.ad_vars <- c("age", "mmrc", "fev1_pct")
.ad_alias <- c(age_years = "age",
               mmrc_grade = "mmrc", mrc = "mmrc", dyspnoea = "mmrc", dyspnea = "mmrc",
               dyspnoea_mmrc = "mmrc", dyspnea_mmrc = "mmrc",
               fev1 = "fev1_pct", fev1_percent = "fev1_pct", fev1_pred = "fev1_pct",
               fev1_pct_pred = "fev1_pct", fev1_percent_predicted = "fev1_pct",
               fev1pp = "fev1_pct", ppfev1 = "fev1_pct")

#' Updated ADO index (ModelsCloud entry point)
#' @param ... The input fields as named arguments, or one unnamed list.
#' @param model_input Named list of inputs; see [ado_index()].
#' @return See [ado_index()]; inputs echoed under `input`.
#' @export
model_run <- function(..., model_input = NULL) {
  dots <- list(...)
  if (is.null(model_input) && length(dots) == 1L && is.null(names(dots)) && is.list(dots[[1]])) {
    model_input <- dots[[1]]
    dots <- list()
  }
  args <- .ad_normalize(model_input, dots, .ad_vars, .ad_alias)
  if (is.null(args)) stop("No input supplied.", call. = FALSE)
  missing <- setdiff(.ad_vars, names(args))
  if (length(missing))
    stop("Missing input(s): ", paste(missing, collapse = ", "),
         ". Required: age (years, 40 or older), mmrc (0-4), fev1_pct (% predicted).",
         call. = FALSE)
  res <- do.call(ado_index, args[.ad_vars])
  c(list(model = "Updated ADO index, 2012 (Puhan et al., BMJ Open 2012)",
         outcome = "All-cause death within 3 years",
         population = paste("People aged 40 or older with COPD (FEV1/FVC 0.70 or less),",
                            "GOLD stages I-IV")),
    res,
    list(version_note = paste("Not the original 2009 ADO index (0-10 points), the updated BODE",
                              "index, or later recalibrations."),
         input = args[.ad_vars]))
}

#' Example inputs
#' @param n Optional number of rows.
#' @param ... Ignored.
#' @export
get_sample_input <- function(n = NULL, ...) {
  rows <- list(
    get_default_input(),
    # Reference category midpoints (Table 2): score 0.
    list(age = 44.5, mmrc = 0, fev1_pct = 87),
    # Highest category midpoints (Table 2): score 14.
    list(age = 84.5, mmrc = 4, fev1_pct = 25))
  if (!is.null(n)) rows <- utils::head(rows, n)
  rows
}

#' Default input (close to the 13 914 subjects' means, Table 1)
#' @param ... Ignored.
#' @export
get_default_input <- function(...) {
  list(age = 61, mmrc = 1, fev1_pct = 66)
}
