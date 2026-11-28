# Five figures. PNG at 300 dpi. Titles do not use an em dash.

theme_study <- function(legend = "bottom") {
  ggplot2::theme_minimal(base_size = 13, base_family = "Inter") +
    ggplot2::theme(
      plot.title = ggplot2::element_text(
        face = "bold", size = 15, color = COL$ink,
        margin = ggplot2::margin(b = 3)
      ),
      plot.subtitle = ggplot2::element_text(
        size = 10.5, color = COL$muted, margin = ggplot2::margin(b = 12)
      ),
      plot.caption = ggplot2::element_text(
        size = 8.2, color = COL$muted, hjust = 0, lineheight = 1.15,
        margin = ggplot2::margin(t = 10)
      ),
      axis.title = ggplot2::element_text(color = COL$ink, size = 11),
      axis.text = ggplot2::element_text(color = COL$ink, size = 10.5),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_line(color = COL$faint, linewidth = 0.3),
      legend.position = legend,
      legend.title = ggplot2::element_blank(),
      legend.text = ggplot2::element_text(color = COL$ink, size = 10),
      plot.background = ggplot2::element_rect(fill = "white", color = NA),
      panel.background = ggplot2::element_rect(fill = "white", color = NA),
      plot.margin = ggplot2::margin(14, 16, 16, 12)
    )
}

save_fig <- function(path, plot, width, height) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  ggplot2::ggsave(
    filename = path,
    plot = plot,
    width = width,
    height = height,
    dpi = 300,
    bg = "white",
    device = grDevices::png,
    type = "cairo",
    create.dir = TRUE
  )
  invisible(path)
}

fig_caption <- "CMS DE-SynPUF sample 2 is synthetic. Not a clinical estimate."

arm_colors <- c("DPP-4 inhibitor" = COL$navy, "Sulfonylurea" = COL$copper)

write_attrition <- function(flow, arms, path) {
  flow$n_label <- vapply(flow$n, public_int, character(1))
  n <- nrow(flow)
  flow$y <- seq(n + 1.4, 2.4, length.out = n)
  boxes <- data.frame(
    xmin = 0.6, xmax = 8.6,
    ymin = flow$y - 0.42, ymax = flow$y + 0.42,
    label = paste0(flow$label, "\n", flow$n_label),
    fill = COL$tile,
    color = COL$navy,
    text = COL$ink,
    stringsAsFactors = FALSE
  )
  arm_y <- 0.7
  arm_boxes <- data.frame(
    xmin = c(0.6, 4.7),
    xmax = c(4.3, 8.6),
    ymin = arm_y - 0.42,
    ymax = arm_y + 0.42,
    label = c(
      paste0("DPP-4 inhibitor\n", public_int(arms$n1)),
      paste0("Sulfonylurea\n", public_int(arms$n0))
    ),
    fill = c(COL$navy, COL$copper),
    color = c(COL$navy, COL$copper),
    text = c("white", "white"),
    stringsAsFactors = FALSE
  )
  all_boxes <- rbind(boxes, arm_boxes)
  p <- ggplot2::ggplot() +
    ggplot2::geom_rect(
      data = all_boxes,
      ggplot2::aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = fill, color = color),
      linewidth = 0.4
    ) +
    ggplot2::geom_text(
      data = all_boxes,
      ggplot2::aes(x = (xmin + xmax) / 2, y = (ymin + ymax) / 2, label = label, color = text),
      size = 3.3, lineheight = 0.95
    ) +
    ggplot2::scale_fill_identity() +
    ggplot2::scale_color_identity() +
    ggplot2::scale_x_continuous(limits = c(0.2, 9.0)) +
    ggplot2::scale_y_continuous(limits = c(0, max(flow$y) + 0.8)) +
    ggplot2::labs(
      title = "Cohort attrition",
      subtitle = "New users of a DPP-4 inhibitor or a sulfonylurea",
      caption = fig_caption
    ) +
    theme_study("none") +
    ggplot2::theme(
      axis.text = ggplot2::element_blank(),
      axis.title = ggplot2::element_blank(),
      panel.grid = ggplot2::element_blank()
    )
  save_fig(path, p, width = 8.4, height = 9.2)
}

write_overlap <- function(ps, treated, path) {
  d <- data.frame(
    ps = ps,
    arm = ifelse(treated == 1, "DPP-4 inhibitor", "Sulfonylurea"),
    stringsAsFactors = FALSE
  )
  d$arm <- factor(d$arm, levels = c("DPP-4 inhibitor", "Sulfonylurea"))
  hi <- max(stats::quantile(d$ps, 0.995, na.rm = TRUE) * 1.05, 0.05)
  p <- ggplot2::ggplot(d, ggplot2::aes(x = ps, fill = arm, color = arm)) +
    ggplot2::geom_density(alpha = 0.35, linewidth = 0.7) +
    ggplot2::scale_fill_manual(values = arm_colors) +
    ggplot2::scale_color_manual(values = arm_colors) +
    ggplot2::coord_cartesian(xlim = c(0, hi)) +
    ggplot2::labs(
      title = "Propensity score overlap",
      subtitle = "Density of the score for initiating a DPP-4 inhibitor",
      x = "Propensity score",
      y = "Density",
      caption = paste0(fig_caption, "\nThe axis stops just past the bulk of the scores.")
    ) +
    theme_study("bottom")
  save_fig(path, p, width = 8.2, height = 5.2)
}

write_love <- function(balance, path) {
  long <- rbind(
    data.frame(
      label = balance$label,
      smd = balance$smd_before,
      which = "Before weighting",
      stringsAsFactors = FALSE
    ),
    data.frame(
      label = balance$label,
      smd = balance$smd_after,
      which = "After weighting",
      stringsAsFactors = FALSE
    )
  )
  long <- long[is.finite(long$smd), , drop = FALSE]
  order_labels <- balance$label[order(abs(balance$smd_before))]
  long$label <- factor(long$label, levels = order_labels)
  long$which <- factor(long$which, levels = c("Before weighting", "After weighting"))
  p <- ggplot2::ggplot(long, ggplot2::aes(x = smd, y = label, color = which, shape = which)) +
    ggplot2::geom_vline(xintercept = 0, linewidth = 0.3, color = COL$muted) +
    ggplot2::geom_vline(xintercept = c(-0.1, 0.1), linetype = "dashed", linewidth = 0.35, color = "#a8a29e") +
    ggplot2::geom_point(size = 2.6) +
    ggplot2::scale_color_manual(values = c("Before weighting" = COL$copper, "After weighting" = COL$navy)) +
    ggplot2::labs(
      title = "Covariate balance",
      subtitle = "Standardized mean difference before and after weighting",
      x = "Standardized mean difference",
      y = NULL,
      caption = paste0(fig_caption, "\nDashed lines are at -0.1 and 0.1.")
    ) +
    theme_study("bottom") +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_line(color = COL$faint, linewidth = 0.3))
  save_fig(path, p, width = 8.4, height = 6.6)
}

write_km <- function(curve, noun, path) {
  d <- curve
  d$arm_label <- ifelse(d$arm == "dpp4", "DPP-4 inhibitor", "Sulfonylurea")
  d$arm_label <- factor(d$arm_label, levels = c("DPP-4 inhibitor", "Sulfonylurea"))
  p <- ggplot2::ggplot(d, ggplot2::aes(x = time, y = cuminc, color = arm_label, fill = arm_label)) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = low, ymax = high), alpha = 0.18, color = NA) +
    ggplot2::geom_line(linewidth = 0.9) +
    ggplot2::scale_color_manual(values = arm_colors) +
    ggplot2::scale_fill_manual(values = arm_colors) +
    ggplot2::scale_y_continuous(labels = function(x) paste0(round(100 * x, 1), "%")) +
    ggplot2::labs(
      title = paste0("Weighted cumulative incidence of ", noun),
      subtitle = "Intention to treat, stabilized weights truncated at the 1st and 99th percentiles",
      x = "Days from the first fill",
      y = "Cumulative incidence",
      caption = paste0(
        fig_caption,
        "\nThe band treats the weights as frequency weights."
      )
    ) +
    theme_study("bottom")
  save_fig(path, p, width = 8.4, height = 5.4)
}

write_forest <- function(specs, noun, path) {
  rows <- lapply(specs, function(s) {
    if (!isTRUE(s$reportable)) return(NULL)
    data.frame(
      label = s$label,
      hr = s$hr,
      low = s$low,
      high = s$high,
      text = sprintf("%s (%s to %s)", fmt_hr(s$hr), fmt_hr(s$low), fmt_hr(s$high)),
      stringsAsFactors = FALSE
    )
  })
  d <- do.call(rbind, rows)
  d <- d[nrow(d):1, , drop = FALSE]
  d$y <- seq_len(nrow(d))
  pad <- 0.15
  xmin <- min(d$low, 0.5) * (1 - pad)
  xmax <- max(d$high, 1.5) * (1 + pad)
  p <- ggplot2::ggplot(d, ggplot2::aes(y = y)) +
    ggplot2::geom_vline(xintercept = 1, linetype = "dashed", linewidth = 0.4, color = "#a8a29e") +
    ggplot2::geom_segment(
      ggplot2::aes(x = low, xend = high, yend = y),
      linewidth = 0.8, color = COL$navy, lineend = "round"
    ) +
    ggplot2::geom_point(ggplot2::aes(x = hr), size = 2.8, color = COL$navy) +
    ggplot2::geom_text(
      ggplot2::aes(x = high, label = text),
      hjust = -0.08, size = 3.3, color = COL$ink
    ) +
    ggplot2::scale_y_continuous(breaks = d$y, labels = d$label) +
    ggplot2::scale_x_continuous(limits = c(xmin, xmax * 1.35), trans = "log10") +
    ggplot2::labs(
      title = paste0("Hazard ratios, DPP-4 inhibitor versus sulfonylurea"),
      subtitle = noun,
      x = "Hazard ratio, log scale",
      y = NULL,
      caption = paste0(fig_caption, "\nIntervals use a robust variance and the multiplier 1.96.")
    ) +
    theme_study("none") +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
  save_fig(path, p, width = 9.2, height = 6.2)
}

write_figures <- function(models, flow, out_dir) {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  arms <- list(n1 = models$n1, n0 = models$n0)
  write_attrition(flow, arms, file.path(out_dir, "figure-attrition.png"))
  write_overlap(models$ps, models$treated, file.path(out_dir, "figure-ps-overlap.png"))
  write_love(models$balance, file.path(out_dir, "figure-love-smd.png"))
  write_km(models$km, models$outcome$noun, file.path(out_dir, "figure-cumulative-incidence.png"))
  write_forest(models$specs, models$outcome$noun, file.path(out_dir, "figure-forest.png"))
}
