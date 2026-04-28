#' Factor Analysis for Salary Data
#'
#' Performs factor analysis on numeric predictors, returning the model,
#' loadings, and a summary.
#'
#' @name factor_analysis
#'
#' @param data A data frame containing the salary variables.
#' @param factors Number of factors to extract.
#' @param target Column with target variable.
#' @return A list with components: model, loadings, summary.
#' @export
#'
#' @importFrom dplyr select where
#' @importFrom stats factanal
factor_analysis <- function(data, factors = 1, target = "Salary_LPA") {

  numeric_data <- data |>
    dplyr::select(where(is.numeric)) |>
    dplyr::select(-dplyr::all_of(target))

  cleaning_tbl <- data.frame(
    Metric = c("Rows", "Numeric Predictor Columns", "Missing/Infinite Values"),
    Value  = c(nrow(data), ncol(numeric_data),
               sum(!is.finite(as.matrix(numeric_data))))
  )

  fa_mod <- stats::factanal(numeric_data, factors = factors)

  load_tbl <- as.data.frame(unclass(fa_mod$loadings))
  load_tbl$Variable <- rownames(load_tbl)

  comm_tbl <- data.frame(
    Variable = rownames(fa_mod$loadings),
    Communality = 1 - fa_mod$uniquenesses
  )

  findings_tbl <- merge(load_tbl, comm_tbl, by = "Variable")

  list(
    cleaned_data_summary = cleaning_tbl,
    model = fa_mod,
    summary = paste("Factor analysis with", factors, "factor(s)."),
    findings_table = findings_tbl
  )
}
