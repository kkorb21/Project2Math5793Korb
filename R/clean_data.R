#' Clean the Salary Dataset
#'
#' Applies optional cleaning steps to the salary dataset, including
#' imputing missing values, dropping incomplete rows, denoising numeric
#' variables, and removing outliers.
#'
#' @name clean_data
#'
#' @param data A data frame containing the salary dataset.
#' @param impute_mean Logical; if TRUE, replace NA values in numeric
#'   columns with the column mean.
#' @param drop_na Logical; if TRUE, drop rows containing any NA values.
#' @param denoise Logical; if TRUE, apply light noise reduction by rounding
#'   numeric columns to two decimal places.
#' @param remove_outliers Logical; if TRUE, remove rows containing outliers
#'   in specified columns.
#' @param outlier_vars Character vector of column names to check for
#'   outliers. Defaults to all numeric columns.
#'
#' @return A cleaned tibble.
#' @export
#'
#' @importFrom dplyr mutate across filter select where %>%
#' @importFrom tidyr drop_na
#' @importFrom tibble as_tibble
#' @importFrom rlang .data
#' @importFrom stats quantile
#'
#' @examples
#' clean_data(salary, impute_mean = TRUE, remove_outliers = TRUE)
clean_data <- function(
    data,
    impute_mean = TRUE,
    drop_na = FALSE,
    denoise = TRUE,
    remove_outliers = TRUE,
    outlier_vars = NULL
) {

  df <- as_tibble(data)

  # 1. Drop NA rows if requested
  if (drop_na) {
    df <- df %>% drop_na()
  }

  # 2. Impute mean for numeric columns
  if (impute_mean) {
    df <- df %>%
      mutate(across(where(is.numeric),
                    ~ ifelse(is.na(.x), mean(.x, na.rm = TRUE), .x)))
  }

  # 3. Denoise numeric columns
  if (denoise) {
    df <- df %>%
      mutate(across(where(is.numeric), ~ round(.x, 2)))
  }

  # 4. Remove outliers
  if (remove_outliers) {

    # If user didn't specify, use all numeric columns
    if (is.null(outlier_vars)) {
      outlier_vars <- df %>% select(where(is.numeric)) %>% names()
    }

    for (v in outlier_vars) {
      x <- df[[v]]
      Q1 <- quantile(x, 0.25, na.rm = TRUE)
      Q3 <- quantile(x, 0.75, na.rm = TRUE)
      IQR <- Q3 - Q1
      lower <- Q1 - 1.5 * IQR
      upper <- Q3 + 1.5 * IQR

      df <- df %>% filter(.data[[v]] >= lower & .data[[v]] <= upper)
    }
  }

  df
}
