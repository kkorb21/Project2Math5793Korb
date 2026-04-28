#' PCA Analysis for Salary Data
#'
#' Performs principal components analysis on numeric predictors
#' (Experience_Y, Education_Y, Hours_Per_W, Certification, Salary_LPA),
#' returning the model, loadings, and key plots.
#'
#' @name pca_analysis
#'
#' @param data A data frame containing the salary variables.
#' @return A list with components: model, loadings, scree_plot, biplot, summary.
#' @export
#'
#' @importFrom dplyr select where
#' @importFrom stats prcomp var
#' @importFrom ggplot2 ggplot aes geom_line geom_point labs theme_minimal
pca_analysis <- function(data) {

  # -------------------------
  # 1. DATA CLEANING SUMMARY
  # -------------------------
  numeric_data <- data |> dplyr::select(where(is.numeric))
  cleaning_tbl <- data.frame(
    Metric = c("Rows", "Numeric Columns", "Missing/Infinite Values"),
    Value  = c(nrow(data), ncol(numeric_data),
               sum(!is.finite(as.matrix(numeric_data))))
  )

  # -------------------------
  # 2. PCA MODEL
  # -------------------------
  pca_mod <- stats::prcomp(numeric_data, scale. = TRUE)

  # Loadings table
  loadings_tbl <- as.data.frame(pca_mod$rotation)
  loadings_tbl$Variable <- rownames(loadings_tbl)

  # Scree plot
  var_expl <- pca_mod$sdev^2
  prop_var <- var_expl / sum(var_expl)
  scree_df <- data.frame(PC = seq_along(prop_var), PropVar = prop_var)

  scree_plot <- ggplot2::ggplot(scree_df,
                                ggplot2::aes(x = PC, y = PropVar)) +
    ggplot2::geom_line() +
    ggplot2::geom_point() +
    ggplot2::labs(title = "PCA Scree Plot",
                  x = "Principal Component",
                  y = "Proportion of Variance") +
    ggplot2::theme_minimal()

  # Biplot
  scores <- as.data.frame(pca_mod$x[, 1:2])
  loadings <- as.data.frame(pca_mod$rotation[, 1:2])
  loadings$var <- rownames(loadings)

  biplot <- ggplot2::ggplot() +
    ggplot2::geom_point(
      data = scores,
      ggplot2::aes(x = PC1, y = PC2),
      alpha = 0.6
    ) +
    ggplot2::geom_segment(
      data = loadings,
      ggplot2::aes(x = 0, y = 0, xend = PC1 * 5, yend = PC2 * 5),
      arrow = ggplot2::arrow(length = grid::unit(0.2, "cm")),
      color = "red"
    ) +
    ggplot2::geom_text(
      data = loadings,
      ggplot2::aes(x = PC1 * 5, y = PC2 * 5, label = var),
      vjust = -0.5,
      color = "red"
    ) +
    ggplot2::labs(title = "PCA Biplot (PC1 vs PC2)") +
    ggplot2::theme_minimal()

  list(
    cleaned_data_summary = cleaning_tbl,
    model = pca_mod,
    scree_plot = scree_plot,
    biplot = biplot,
    summary = "PCA identifies major axes of variation among salary predictors.",
    findings_table = loadings_tbl
  )
}
