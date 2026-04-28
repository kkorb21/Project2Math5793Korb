#' Add Education Level Grouping
#'
#' Converts Education_Y into an ordered factor representing realistic
#' education levels based on years of education present in the dataset.
#'
#' @name add_salary_level
#'
#' @param data A data frame containing Salary.
#' @return A data frame with a new factor column salary_level.
#' @export
add_salary_level <- function(data) {

  data$Salary_LPA <- suppressWarnings(as.numeric(as.character(data$Salary_LPA)))

  data$salary_level <- cut(
    data$Salary_LPA,
    breaks = c(0, 60, 80, 100, 120, 150, Inf),
    labels = c(
      "0-60",
      "60-80",
      "80-100",
      "100-120",
      "120-150",
      "150+"
    ),
    right = TRUE,
    ordered_result = TRUE
  )

  data$salary_level <- droplevels(data$salary_level)

  data
}
