#' Plot Red List Index changes
#'
#' Creates plots of changes in the Red List Index and their bootstrap
#' confidence intervals for different trait values. Effect classifications
#' are shown based on the confidence intervals using the specified effect
#' classification threshold. A separate plot is created for each requested
#' combination of bootstrap interval type and effect threshold.
#'
#' @param effects_df A data frame containing the RLI changes and bootstrap
#'   confidence intervals. Must contain the columns `trait`, `trait_value`,
#'   `n_spec`, `int_type`, `effect_threshold_max`, `est_original`, `ll`,
#'   and `ul`.
#' @param interval_type A character vector specifying the bootstrap
#'   interval types to plot. Defaults to `"bca"`.
#' @param thresholds A numeric vector specifying the effect-size thresholds
#'   (`effect_threshold_max`) to plot. Defaults to `0.02`.
#' @param path Path to save the plots using [ggplot2::ggsave()].
#'   Defaults to `NA` (do not save plots).
#' @param ggsave_args A named list of additional arguments passed to
#'   [ggplot2::ggsave()].
#'
#' @return A named list of `ggplot` objects, with one plot for each
#'   combination of `interval_type` and `thresholds` (named as
#'   `"<interval>_<threshold>"`). If `path` is provided, the plots are also
#'   saved as PNG files.
#'
plot_rli_change_results <- function(
  effects_df,
  interval_type = "bca",
  thresholds = 0.02,
  path = NA,
  ggsave_args = list()
) {
  require("ggplot2")
  require("dplyr")
  require("rlang")

  # Get trait and order trait values
  trait_char <- unique(effects_df$trait)
  effects_df <- order_trait_values( # nolint: object_usage_linter
    effects_df,
    trait = trait_char
  )

  # Create a grid of all interval_type x threshold combinations
  combos <- expand.grid(
    interval = interval_type,
    threshold = thresholds,
    stringsAsFactors = FALSE
  )

  out <- vector(mode = "list", length = nrow(combos))
  out_names <- character(nrow(combos))

  for (i in seq_len(nrow(combos))) {
    interval <- combos$interval[i]
    thresh <- combos$threshold[i]

    plot_data <- effects_df %>%
      dplyr::filter(
        .data$int_type == interval,
        .data$effect_threshold_max == thresh
      ) %>%
      mutate(
        label = paste0(
          .data$trait_value,
          " (n = ",
          .data$n_spec,
          ")"
        )
      ) %>%
      mutate(
        label = factor(
          .data$label,
          levels = unique(.data$label[
            order(as.integer(.data$trait_value))
          ]),
          ordered = TRUE
        )
      )

    p <- ggplot(
      plot_data,
      aes(
        y = .data$est_original,
        x = .data$label,
        ymin = .data$ll,
        ymax = .data$ul
      )
    ) +

      geom_errorbar(
        linewidth = 1.5,
        colour = "darkgrey"
      ) +

      effectclass::stat_effect(
        aes(
          ymin = .data$ll,
          ymax = .data$ul
        ),
        reference = 0,
        threshold = thresh,
        size = 10
      ) +

      coord_flip() +
      labs(
        x = unique(plot_data$trait),
        y = "Change in RLI between 2025 and 2010",
        title = unique(plot_data$trait),
        subtitle = paste0(
          interval,
          " bootstrap intervals (effect threshold = ",
          thresh,
          ")"
        ),
        colour = "Trend"
      ) +
      theme(
        legend.position = "right"
      )

    out[[i]] <- p
    out_names[i] <- paste0(interval, "_", thresh)

    if (!is.na(path)) {
      dir.create(
        path,
        showWarnings = FALSE,
        recursive = TRUE
      )

      file <- file.path(
        path,
        paste0(
          "rli_change_",
          unique(effects_df$trait),
          "_",
          interval,
          "_t",
          thresh,
          ".png"
        )
      )

      save_args <- c(
        list(
          filename = file,
          plot = p
        ),
        ggsave_args
      )

      do.call(ggsave, save_args)
    }
  }

  names(out) <- out_names

  return(out)
}
