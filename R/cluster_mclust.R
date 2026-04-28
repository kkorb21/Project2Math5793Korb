#' Model-Based Clustering for Salary Data
#'
#' Performs Gaussian finite mixture model clustering using \code{mclust}
#' on numeric predictors, returning the model and key plots.
#'
#' @name cluster_mclust
#'
#' @param data A data frame containing the salary variables.
#' @return A list with components: model, classification_plot, uncertainty_plot, summary.
#' @export
#'
#' @importFrom dplyr select where
#' @importFrom mclust Mclust mclustBIC
#' @importFrom ggplot2 ggplot aes geom_point labs theme_minimal
#' @importFrom stats sd
utils::globalVariables(c("cluster", "Salary_LPA"))

cluster_mclust <- function(data) {

  # Exclude the target variable from clustering predictors
  numeric_data <- data |>
    dplyr::select(where(is.numeric)) |>
    dplyr::select(-Salary_LPA)

  cleaning_tbl <- data.frame(
    Metric = c("Rows", "Numeric Predictor Columns", "Missing/Infinite Values"),
    Value  = c(nrow(data), ncol(numeric_data),
               sum(!is.finite(as.matrix(numeric_data))))
  )

  # Model-based clustering on predictors only
  mc_mod <- mclust::Mclust(numeric_data)

  df <- data
  df$cluster <- factor(mc_mod$classification)

  # Findings table: Salary by cluster
  salary_tbl <- df |>
    dplyr::group_by(cluster) |>
    dplyr::summarise(
      Mean_Salary = mean(Salary_LPA),
      SD_Salary   = sd(Salary_LPA),
      Count       = dplyr::n(),
      .groups = "drop"
    )

  # Cluster plot (first two predictors)
  vars <- names(numeric_data)[1:2]

  cluster_plot <- ggplot2::ggplot(
    df,
    ggplot2::aes(x = .data[[vars[1]]], y = .data[[vars[2]]], color = cluster)
  ) +
    ggplot2::geom_point() +
    ggplot2::labs(
      title = "Cluster Plot (First Two Predictors)",
      x = vars[1],
      y = vars[2]
    ) +
    ggplot2::theme_minimal()

  list(
    cleaned_data_summary = cleaning_tbl,
    model = mc_mod,
    cluster_plot = cluster_plot,
    summary = paste("Model-based clustering selected", mc_mod$G, "clusters."),
    findings_table = salary_tbl
  )
}
