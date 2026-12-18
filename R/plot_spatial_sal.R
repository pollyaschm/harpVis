#' Plot SAL scores
#'
#' Plots the SAL diagram (S on the x-axis, A on the y-axis, L as colour).
#' Several models can be shown in the same diagram; each model gets its own
#' point shape (point, star, triangle, ...). The colour scale for L is fixed
#' (by default to the full range of L, 0 - 2) so that different plots can be
#' compared directly.
#'
#' @param plot_data A tibble from \code{plot_spatial_verif} that contains
#'   necessary scores.
#' @param score_name Name of the score to plot. Technically not really necessary
#'   but makes it more intuitive when calling from \code{plot_spatial_verif}.
#' @param point_size The size of points to plot.
#' @param extend_y_to_zero Not used, kept for backward compatibility.
#' @param line_width Not used, kept for backward compatibility.
#' @param quantiles A vector of quantiles that will be used to
#'   highlight an area of S/A values within those quantiles. With several
#'   models one box is drawn per model.
#' @param xylim Plot x/y axis shared limit. Default "auto" will generate
#'   limits based on plot data. Use e.g. \code{xylim = 2} (the theoretical
#'   range of S and A) to get identical axes in all plots.
#' @param show_stats An option to show median and mean values of
#'   S, A and L as a table next to the plot (one column per model).
#'   Default FALSE.
#' @param models Optional character vector of models to plot. Default NULL
#'   uses all models in \code{plot_data}. The order given here is the order
#'   in the legend.
#' @param shapes Point shapes used for the models, in model order. Default:
#'   point, star, triangle, square, diamond, plus, cross, open circle,
#'   open triangle, open square.
#' @param L_limits Fixed limits of the colour scale for L. Default
#'   \code{c(0, 2)}, the full range of L. Values outside are squished to the
#'   end colours. Set to NULL for the old data-dependent scale.
#' @param L_colours Colours of the L scale (low, mid, high).
#' @param L_midpoint Value of L that gets the middle colour. Default is the
#'   middle of \code{L_limits}.
#' @param facet_by Split the plot into separate panels. Default NULL puts
#'   everything (all models, all lead times) into one diagram. Use
#'   \code{"model"} for one panel per model, \code{"leadtime"} for one panel
#'   per lead time, or \code{c("model", "leadtime")} for a grid (models in
#'   rows, lead times in columns). Any other column of the data (e.g.
#'   \code{"fcst_cycle"}) can be used too; at most two columns.

plot_spatial_sal <- function(
  plot_data,
  score_name        = "SAL",
  point_size        = 4,
  extend_y_to_zero  = TRUE,
  line_width        = 1,
  quantiles         = seq(0.25, 0.75, 0.05),
  xylim             = "auto",
  show_stats        = FALSE,
  models            = NULL,
  shapes            = c(16, 8, 17, 15, 18, 3, 4, 1, 2, 0),
  L_limits          = c(0, 2),
  L_colours         = c("darkblue", "yellow", "red"),
  L_midpoint        = NULL,
  facet_by          = NULL,
  ...) {

  if (is.null(plot_data)) stop("No data found.")
  # check that you have columns S, A, L
  if (any(!is.element(c("S", "A", "L"), names(plot_data)))) {
    stop("plot_data must have columns named S, A and L !")
  }

  if (is.element("prm", names(plot_data)) && length(unique(plot_data$prm)) > 1) {
    stop("You are mixing several parameters in a single SAL plot.")
  }

  # ---- models ---------------------------------------------------------------
  # data without a model column is treated as a single (unnamed) model
  if (!is.element("model", names(plot_data))) {
    plot_data$model <- "model"
  }
  if (is.null(models)) {
    models <- unique(as.character(plot_data$model))
  } else {
    missing_models <- setdiff(models, unique(plot_data$model))
    if (length(missing_models) > 0) {
      warning("Model(s) not found in data: ",
              paste(missing_models, collapse = ", "), call. = FALSE)
    }
    models <- intersect(models, unique(as.character(plot_data$model)))
    if (length(models) == 0) stop("None of the requested models found in data.")
    plot_data <- dplyr::filter(plot_data, .data$model %in% models)
  }
  n_models <- length(models)
  if (n_models > length(shapes)) {
    stop("Only ", length(shapes), " shapes available for ", n_models,
         " models. Pass more via `shapes`.")
  }
  plot_data$model <- factor(plot_data$model, levels = models)
  shape_values    <- stats::setNames(shapes[seq_len(n_models)], models)

  # ---- panels ---------------------------------------------------------------
  if (!is.null(facet_by)) {
    facet_by <- unique(as.character(facet_by))
    if (length(facet_by) > 2) stop("facet_by can have at most two columns.")
    missing_cols <- setdiff(facet_by, names(plot_data))
    if (length(missing_cols) > 0) {
      stop("facet_by column(s) not found in data: ",
           paste(missing_cols, collapse = ", "))
    }
  }
  # everything that defines one box / median / stats entry
  group_vars <- unique(c("model", facet_by))
  # one model per panel -> use the single-model look (median lines)
  one_model_per_panel <- n_models == 1 || "model" %in% facet_by

  if (identical(xylim, "auto")) {
    xylim <- max(pmax(abs(plot_data$S),
                      abs(plot_data$A),
                      plot_data$L,
                      na.rm = TRUE),
                 na.rm = TRUE) + 0.25
  }

  message("Plotting score: ", score_name)

  ### Assumption is made that days without precipitation will have NA values,
  ### since it does not work well with a large majority of zero values
  ### when there are neither observed or forecasted precipitation

  # ---- statistics per model (and panel) -------------------------------------
  q_lo <- min(quantiles)
  q_hi <- max(quantiles)
  model_stats <- plot_data %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(group_vars))) %>%
    dplyr::summarise(
      S_lo    = stats::quantile(.data$S, q_lo, na.rm = TRUE, names = FALSE),
      S_hi    = stats::quantile(.data$S, q_hi, na.rm = TRUE, names = FALSE),
      A_lo    = stats::quantile(.data$A, q_lo, na.rm = TRUE, names = FALSE),
      A_hi    = stats::quantile(.data$A, q_hi, na.rm = TRUE, names = FALSE),
      medianS = stats::median(.data$S, na.rm = TRUE),
      medianA = stats::median(.data$A, na.rm = TRUE),
      medianL = stats::median(.data$L, na.rm = TRUE),
      meanS   = mean(.data$S, na.rm = TRUE),
      meanA   = mean(.data$A, na.rm = TRUE),
      meanL   = mean(.data$L, na.rm = TRUE),
      .groups = "drop"
    )

  quantile_label <- paste("quantiles:", q_lo, "-", q_hi)

  # ---- colour scale for L ---------------------------------------------------
  if (is.null(L_limits)) {
    L_scale <- ggplot2::scale_colour_gradientn(colours = L_colours)
  } else {
    if (is.null(L_midpoint)) L_midpoint <- mean(L_limits)
    L_scale <- ggplot2::scale_colour_gradientn(
      colours = L_colours,
      values  = scales::rescale(c(L_limits[1], L_midpoint, L_limits[2])),
      limits  = L_limits,
      oob     = scales::squish
    )
  }

  # ---- plot -----------------------------------------------------------------
  gg <- ggplot2::ggplot(plot_data,
                        ggplot2::aes(x = .data$S, y = .data$A,
                                     colour = .data$L, shape = .data$model))
  gg <- gg +
    # quantile box(es)
    ggplot2::geom_rect(
      data = model_stats,
      ggplot2::aes(xmin = .data$S_lo, xmax = .data$S_hi,
                   ymin = .data$A_lo, ymax = .data$A_hi,
                   fill = quantile_label),
      inherit.aes = FALSE,
      colour      = if (one_model_per_panel) NA else "grey40",
      alpha       = if (one_model_per_panel) 0.01 else 0.05
    ) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey80") +
    ggplot2::geom_vline(xintercept = 0, colour = "grey80") +
    ggplot2::geom_point(size = point_size, na.rm = TRUE) +
    L_scale +
    ggplot2::scale_shape_manual(values = shape_values, drop = FALSE) +
    ggplot2::scale_fill_manual("",
                               values = "grey80",
                               guide  = ggplot2::guide_legend(
                                 override.aes = list(alpha = 0.3))) +
    ggplot2::coord_cartesian(xlim = c(-xylim, xylim),
                             ylim = c(-xylim, xylim),
                             clip = "off")

  if (one_model_per_panel) {
    # one model per diagram/panel: dashed median lines as before
    # (model_stats holds the facet columns, so lines end up in the right panel)
    gg <- gg +
      ggplot2::geom_hline(data = model_stats,
                          ggplot2::aes(yintercept = .data$medianA,
                                       linetype   = "median"),
                          colour = "grey80") +
      ggplot2::geom_vline(data = model_stats,
                          ggplot2::aes(xintercept = .data$medianS),
                          linetype = "dashed",
                          colour   = "grey80") +
      ggplot2::scale_linetype_manual(
        name   = "",
        values = 2,
        guide  = ggplot2::guide_legend(
          override.aes = list(colour = "grey80"))) +
      ggplot2::guides(shape = "none")
  } else {
    # several models per diagram: median (S, A) of each model as a large
    # black marker in the model's shape, sitting inside its quantile box
    gg <- gg +
      ggplot2::geom_point(data = model_stats,
                          ggplot2::aes(x = .data$medianS, y = .data$medianA,
                                       shape = .data$model),
                          inherit.aes = FALSE,
                          colour      = "black",
                          size        = point_size * 1.8,
                          stroke      = 1.2,
                          na.rm       = TRUE,
                          show.legend = FALSE) +
      ggplot2::guides(shape = ggplot2::guide_legend(
        override.aes = list(colour = "grey30", size = point_size)))
  }

  # ---- facets ---------------------------------------------------------------
  if (length(facet_by) == 1) {
    gg <- gg + ggplot2::facet_wrap(
      stats::as.formula(paste("~", facet_by)),
      labeller = ggplot2::label_both)
  } else if (length(facet_by) == 2) {
    gg <- gg + ggplot2::facet_grid(
      stats::as.formula(paste(facet_by[1], "~", facet_by[2])),
      labeller = ggplot2::label_both)
  }

  gg <- gg +
    ggplot2::labs(x = "S", y = "A", colour = "L", shape = "Model") +
    ggplot2::labs(title = paste0("Score: ", score_name,
                                 ", Model: ", paste(models, collapse = ", "),
                                 ", Param: ", paste(unique(plot_data$prm),
                                                    collapse = ", ")))

  # ---- statistics -----------------------------------------------------------
  if (show_stats) {
    if (is.null(facet_by)) {
      # single diagram: table next to the plot, one column per model
      stat_names <- c("median S", "median A", "median L",
                      "mean S", "mean A", "mean L")
      mytable <- data.frame(stats = stat_names)
      for (i in seq_len(nrow(model_stats))) {
        vals <- unlist(model_stats[i, c("medianS", "medianA", "medianL",
                                        "meanS", "meanA", "meanL")])
        mytable[[as.character(model_stats$model[i])]] <- sprintf("%.03f", vals)
      }
      gg <- gg +
        ggplot2::annotation_custom(
          gridExtra::tableGrob(mytable,
                               rows  = NULL,
                               cols  = if (n_models > 1) c("", models) else NULL,
                               theme = gridExtra::ttheme_default(base_size = 7)),
          xmin = xylim * 1.725,
          xmax = xylim,
          ymin = -xylim * 1.06,
          ymax = -xylim)
    } else {
      # panels: a small text block in the lower right corner of each panel
      fmt <- function(x) sprintf("%.2f", x)
      stats_text <- model_stats %>%
        dplyr::arrange(.data$model) %>%
        dplyr::mutate(
          line = paste0(
            if (one_model_per_panel) "" else paste0(.data$model, ": "),
            "med S/A/L ", fmt(.data$medianS), "/", fmt(.data$medianA), "/",
            fmt(.data$medianL), "  mean ", fmt(.data$meanS), "/",
            fmt(.data$meanA), "/", fmt(.data$meanL))
        ) %>%
        dplyr::group_by(dplyr::across(dplyr::all_of(facet_by))) %>%
        dplyr::summarise(label = paste(.data$line, collapse = "\n"),
                         .groups = "drop")
      gg <- gg +
        ggplot2::geom_text(data = stats_text,
                           ggplot2::aes(label = .data$label),
                           x = xylim, y = -xylim,
                           hjust = 1, vjust = 0, size = 2.3,
                           lineheight = 0.9,
                           inherit.aes = FALSE)
    }
  }

  gg
}
