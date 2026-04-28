#' LDA Predicting Salary Category
#'
#' Performs linear discriminant analysis to predict salary_level
#' (based on Census-style salary brackets) using numeric predictors.
#'
#' @name lda_analysis
#'
#' @param data A data frame containing numeric predictors and Salary_LPA.
#' @return A list with components: cleaned_data_summary, model,
#'         lda_plot, summary, findings_table.
#' @export
#'
#' @importFrom dplyr select where
#' @importFrom MASS lda
#' @importFrom ggplot2 ggplot aes geom_point labs theme_minimal
#' @importFrom stats predict
#' @importFrom scales percent
utils::globalVariables(c("PC", "PropVar", "PC1", "PC2",
                         "LD1", "LD2", "LDY", "add_salary_level",
                         "salary_level", "var", "True", "Correct"))

lda_analysis <- function(data) {

  # -------------------------
  # 1. CLEANING SUMMARY
  # -------------------------
  numeric_data <- data |> dplyr::select(where(is.numeric))

  cleaning_tbl <- data.frame(
    Metric = c("Rows", "Numeric Columns", "Missing_Infinite_Values"),
    Value  = c(nrow(data), ncol(numeric_data),
               sum(!is.finite(as.matrix(numeric_data))))
  )

  # -------------------------
  # 2. ADD SALARY GROUPING (Census-style)
  # -------------------------
  data2 <- add_salary_level(data)

  # -------------------------
  # 3. SELECT PREDICTORS (EXCLUDE Salary_LPA)
  # -------------------------
  predictors <- data2 |>
    dplyr::select(where(is.numeric)) |>
    dplyr::select(-Salary_LPA)

  lda_data <- data.frame(
    salary_level = data2$salary_level,
    predictors
  )

  # -------------------------
  # 4. FIT LDA MODEL
  # -------------------------
  lda_mod <- MASS::lda(salary_level ~ ., data = lda_data)
  pred <- predict(lda_mod)

  # Confusion matrix
  confusion_tbl <- as.data.frame(table(
    True = lda_data$salary_level,
    Predicted = pred$class
  ))

  # Canonical scores
  scores <- as.data.frame(pred$x)
  scores$salary_level <- lda_data$salary_level

  # Precompute y-axis variable safely
  scores$LDY <- if ("LD2" %in% names(scores)) scores$LD2 else scores$LD1

  lda_plot <- ggplot2::ggplot(
    scores,
    ggplot2::aes(x = LD1, y = LDY, color = salary_level)
  ) +
    ggplot2::geom_point() +
    ggplot2::labs(title = "LDA Canonical Plot - Salary Category") +
    ggplot2::theme_minimal()

  # -------------------------
  # 5. ACCURACY PLOT (STACKED BAR)
  # -------------------------
  accuracy_df <- data.frame(
    True = lda_data$salary_level,
    Predicted = pred$class
  )

  accuracy_df$Correct <- ifelse(
    as.character(accuracy_df$True) == as.character(accuracy_df$Predicted),
    "Correct", "Incorrect"
  )

  accuracy_plot <- ggplot2::ggplot(
    accuracy_df,
    ggplot2::aes(x = True, fill = Correct)
  ) +
    ggplot2::geom_bar(position = "fill") +
    ggplot2::scale_y_continuous(labels = scales::percent) +
    ggplot2::labs(
      title = "Prediction Accuracy by Salary Category",
      x = "True Salary Category",
      y = "Proportion"
    ) +
    ggplot2::theme_minimal()

  # -------------------------
  # Findings Table
  # -------------------------

  # Extract coefficients
  coef <- as.data.frame(lda_mod$scaling)

  # Compute absolute importance for ranking
  coef$Variable <- rownames(coef)
  coef$Importance <- apply(abs(coef[, 1: ncol(coef)-1]), 1, max)

  # Reorder columns
  coef <- coef[, c("Variable", colnames(lda_mod$scaling), "Importance")]

  # Sort by importance
  coef <- coef[order(-coef$Importance), ]

  # Make column names user-friendly
  colnames(coef) <- c(
    "Predictor",
    paste0("Weight on ", colnames(lda_mod$scaling)),
    "Max Importance"
  )

  # -------------------------
  # 6. RETURN EVERYTHING
  # -------------------------
  list(
    cleaned_data_summary = cleaning_tbl,
    model = lda_mod,
    lda_plot = lda_plot,
    accuracy_plot = accuracy_plot,
    summary = "LDA predicting salary category using Census-style salary brackets.",
    findings_table = coef
  )
}
