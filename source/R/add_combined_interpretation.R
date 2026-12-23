#' Add combined effect-classification and permutation interpretation
#'
#' Combines the coarse `effectclass` trend classification with the
#' permutation test result into a single, human-readable ecological
#' interpretation relative to the overall European butterfly trend.
#'
#' @param df A data frame containing both effect-classification and
#'   permutation-test results. Must contain the columns `effect_code`,
#'   `p_two_sided`, `alpha`, `est_original`, and `null_mean`.
#'
#' @return The input data frame with three added columns:
#' \describe{
#'   \item{`effect_coarse`}{Coarse effect classification (`"decrease"`,
#'     `"increase"`, `"stable"`, or `"uncertain"`).}
#'   \item{`perm_class`}{Permutation test classification relative to
#'     `null_mean` (`"worse_than_random"`, `"not_different_from_random"`,
#'     or `"better_than_random"`).}
#'   \item{`interpretation`}{Combined ecological interpretation string.}
#' }
#'
add_combined_interpretation <- function(df) {
  require("dplyr")
  require("rlang")

  df %>%
    dplyr::mutate(
      # 1. Collapse effect_code into coarse categories
      effect_coarse = dplyr::case_when(
        .data$effect_code %in% c("--", "-", "-~") ~ "decrease",
        .data$effect_code %in% c("++", "+", "+~") ~ "increase",
        .data$effect_code %in% c("~") ~ "stable",
        TRUE ~ "uncertain"
      ),
      # 2. Classify permutation result relative to null_mean
      perm_class = dplyr::case_when(
        .data$p_two_sided < .data$alpha &
          .data$est_original < .data$null_mean ~ "worse_than_random",
        .data$p_two_sided < .data$alpha &
          .data$est_original > .data$null_mean ~ "better_than_random",
        TRUE ~ "not_different_from_random"
      ),
      # 3. Combine into a consistent ecological interpretation
      interpretation = dplyr::case_when(
        effect_coarse == "decrease" &
          perm_class == "worse_than_random" ~
          paste(
            "Disproportionate decline;",
            "steeper than the European average"
          ),
        effect_coarse == "decrease" &
          perm_class == "not_different_from_random" ~
          paste(
            "Decline matching overall trend;",
            "tracking the European average"
          ),
        effect_coarse == "decrease" &
          perm_class == "better_than_random" ~
          paste(
            "Buffered decline;",
            "less severe than the European average"
          ),

        effect_coarse == "stable" &
          perm_class == "worse_than_random" ~
          paste(
            "Stable, worse than overall trend;",
            "lagging behind the European average"
          ),
        effect_coarse == "stable" &
          perm_class == "not_different_from_random" ~
          paste(
            "Stable matching overall trend;",
            "tracking the European average"
          ),
        effect_coarse == "stable" &
          perm_class == "better_than_random" ~
          paste(
            "Buffered / resistant;",
            "no meaningful decline vs. the European average"
          ),

        effect_coarse == "increase" &
          perm_class == "worse_than_random" ~
          paste(
            "Buffered increase;",
            "weaker than the European average"
          ),
        effect_coarse == "increase" &
          perm_class == "not_different_from_random" ~
          paste(
            "Increase matching overall trend;",
            "tracking the European average"
          ),
        effect_coarse == "increase" &
          perm_class == "better_than_random" ~
          paste(
            "Disproportionate improvement;",
            "stronger than the European average"
          ),

        effect_coarse == "uncertain" &
          perm_class == "worse_than_random" ~
          paste(
            "Uncertain trend;",
            "point estimate worse than the European average"
          ),
        effect_coarse == "uncertain" &
          perm_class == "not_different_from_random" ~
          paste(
            "Uncertain / inconclusive;",
            "consistent with the European average"
          ),
        effect_coarse == "uncertain" &
          perm_class == "better_than_random" ~
          paste(
            "Uncertain trend;",
            "point estimate better than the European average"
          )
      )
    )
}
