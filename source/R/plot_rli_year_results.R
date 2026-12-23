#' Plot Red List Index results
#'
#' Creates plots of Red List Index estimates and bootstrap confidence
#' intervals for different trait values over time. Effect classifications
#' are added to the end of each RLI trajectory. A separate plot is created
#' for each requested combination of bootstrap interval type and effect
#' threshold.
#'
#' @param x A data frame containing the RLI estimates and bootstrap
#'   confidence intervals. Must contain the columns `trait`, `trait_value`,
#'   `Year`, `est_original`, `int_type`, `ll`, and `ul`.
#' @param effects_df A data frame containing the effect classifications
#'   for each trait value, bootstrap interval type, and threshold. Must
#'   contain the columns `trait_value`, `int_type`, `effect_threshold_max`,
#'   `effect_code`, and `effect`.
#' @param interval_type A character vector specifying the bootstrap
#'   interval types to plot. Defaults to `"bca"`.
#' @param thresholds A numeric vector specifying the effect-size thresholds
#'   (`effect_threshold_max`) to plot. Defaults to `0.02`.
#' @param path Path to save the plots using [ggplot2::ggsave()].
#'   Defaults to `NA` (do not save plots).
#' @param ggsave_args A named list of additional arguments passed to
#'   [ggplot2::ggsave()]. These arguments override the default figure
#'   dimensions.
#'
#' @return A named list of `ggplot` objects, with one plot for each
#'   combination of `interval_type` and `thresholds` (named as
#'   `"<interval>_<threshold>"`). If `path` is provided, the plots are also
#'   saved as PNG files.
#'
plot_rli_year_results <- function(
  x,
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
  trait_char <- unique(x$trait)
  x <- order_trait_values( # nolint: object_usage_linter
    x,
    trait = trait_char
  )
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

    plot_data <- x %>%
      dplyr::filter(.data$int_type == interval) %>%
      left_join(
        effects_df %>%
          dplyr::filter(
            .data$int_type == interval,
            .data$effect_threshold_max == thresh
          ) %>%
          distinct(.data$trait_value, .data$effect_code, .data$effect),
        by = join_by("trait_value"),
        relationship = "many-to-many"
      ) %>%
      mutate(
        label = paste0(.data$trait_value, " (n = ", .data$n_spec, ")")
      ) %>%
      mutate(
        label = factor(
          .data$label,
          levels = unique(.data$label[
            order(as.integer(.data$trait_value))
          ])
        )
      )

    # Set position adjustment for estimates and confidence intervals.
    pd <- position_dodge(width = 1.5)

    # Create the RLI plot.
    p <- ggplot(
      plot_data,
      aes(
        x = .data$Year,
        y = .data$est_original,
        group = .data$label,
        colour = .data$label
      )
    ) +

      # Add RLI estimates.
      geom_point(
        size = 3,
        position = pd
      ) +

      # Add confidence intervals.
      geom_errorbar(
        aes(
          ymin = .data$ll,
          ymax = .data$ul,
          colour = .data$label,
          group = .data$label
        ),
        width = 2,
        linewidth = 1,
        position = pd
      ) +

      # Connect RLI estimates between years.
      geom_line(
        linewidth = 1,
        position = pd
      ) +

      # Add effect classifications at the end of each line.
      ggrepel::geom_label_repel(
        data = plot_data %>%
          dplyr::filter(.data$Year == max(plot_data$Year)),
        aes(
          x = .data$Year + 2,
          y = .data$est_original,
          label = as.character(.data$effect_code),
          fill = .data$label
        ),
        colour = "white",
        box.padding = 0,
        label.padding = unit(0.2, "lines"),
        label.r = 0.5,
        direction = "y",
        hjust = "center",
        vjust = "center",
        segment.color = NA,
        show.legend = FALSE
      ) +

      labs(
        x = "Year",
        y = "Red List Index",
        colour = unique(plot_data$trait),
        title = unique(plot_data$trait),
        subtitle = paste0(
          interval,
          " bootstrap intervals (effect threshold = ",
          thresh,
          ")"
        )
      ) +

      # Set y-axis limits.
      ylim(NA, 1) +

      # Set x-axis limits and breaks.
      scale_x_continuous(
        breaks = c(2010, 2025),
        expand = expansion(mult = c(0.05, 0.1))
      )

    out[[i]] <- p
    out_names[i] <- paste0(interval, "_", thresh)

    # Save the plot if a path was provided.
    if (!is.na(path)) {
      # Create the output directory if it does not exist.
      dir.create(
        path,
        showWarnings = FALSE,
        recursive = TRUE
      )

      # Construct the output filename.
      file <- file.path(
        path,
        paste0(
          "rli_",
          unique(x$trait),
          "_",
          interval,
          "_t",
          thresh,
          ".png"
        )
      )

      # Combine defaults with user-supplied ggsave arguments.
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
