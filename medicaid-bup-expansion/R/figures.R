# Publication figures. PNG at 300 dpi. Titles do not use an em dash.

theme_study <- function(legend = "bottom") {
  ggplot2::theme_minimal(base_size = 13, base_family = "Inter") +
    ggplot2::theme(
      plot.title = ggplot2::element_text(
        face = "bold", size = 16, color = COL$ink,
        margin = ggplot2::margin(b = 3)
      ),
      plot.subtitle = ggplot2::element_text(
        size = 11, color = COL$muted, margin = ggplot2::margin(b = 10)
      ),
      plot.caption = ggplot2::element_text(
        size = 8.2, color = COL$muted, hjust = 0, lineheight = 1.15,
        margin = ggplot2::margin(t = 10)
      ),
      axis.title = ggplot2::element_text(color = COL$ink, size = 11),
      axis.text = ggplot2::element_text(color = COL$ink, size = 10),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(color = COL$faint, linewidth = 0.3),
      strip.background = ggplot2::element_rect(fill = COL$tile, color = NA),
      strip.text = ggplot2::element_text(
        face = "bold", color = COL$ink, size = 11,
        margin = ggplot2::margin(5, 7, 5, 7)
      ),
      legend.position = legend,
      legend.title = ggplot2::element_blank(),
      legend.text = ggplot2::element_text(color = COL$ink, size = 10),
      plot.background = ggplot2::element_rect(fill = "white", color = NA),
      panel.background = ggplot2::element_rect(fill = "white", color = NA),
      plot.margin = ggplot2::margin(14, 18, 12, 12)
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

annual_state_rates <- function(panel) {
  rx <- stats::aggregate(prescriptions ~ state + year, data = panel, FUN = sum)
  pop <- unique(panel[, c("state", "year", "population", "never_expanded")])
  enr <- stats::aggregate(enrollees ~ state + year, data = panel, FUN = mean, na.rm = TRUE)
  out <- merge(rx, pop, by = c("state", "year"))
  out <- merge(out, enr, by = c("state", "year"), all.x = TRUE)
  out$rate_pop <- 1e5 * out$prescriptions / out$population
  out$rate_enr <- ifelse(!is.na(out$enrollees) & out$enrollees > 0, 1e3 * out$prescriptions / out$enrollees, NA_real_)
  out$state_name <- unname(STATE_NAMES[out$state])
  out
}

group_trends <- function(panel) {
  panel$group <- ifelse(panel$never_expanded, "Never expanded", "Expanded")
  # Population-weighted group rates.
  rows <- split(panel, list(panel$group, panel$year, panel$quarter), drop = TRUE)
  pieces <- lapply(rows, function(d) {
    data.frame(
      group = d$group[[1]],
      year = d$year[[1]],
      quarter = d$quarter[[1]],
      date = d$date[[1]],
      prescriptions = sum(d$prescriptions),
      population = sum(d$population),
      enrollees = if (all(is.na(d$enrollees))) NA_real_ else sum(d$enrollees, na.rm = TRUE),
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, pieces)
  out$rate_pop <- 1e5 * out$prescriptions / out$population
  out$rate_enr <- ifelse(!is.na(out$enrollees) & out$enrollees > 0, 1e3 * out$prescriptions / out$enrollees, NA_real_)
  out[order(out$group, out$year, out$quarter), ]
}

write_map_figure <- function(annual, path) {
  years <- c(2014, 2018, 2021, 2025)
  dat <- annual[annual$year %in% years & annual$state != "DC", , drop = FALSE]
  dat$region <- tolower(dat$state_name)
  map <- ggplot2::map_data("state")
  merged <- merge(map, dat, by = "region", all.x = TRUE)
  merged <- merged[!is.na(merged$year), , drop = FALSE]
  cap <- paste(
    "Annual Medicaid-reimbursed OUD buprenorphine prescriptions per 1,000 Medicaid enrollees.",
    "2014 uses CMS MBES enrollment. Later years use the same MBES series through 2024, and CMS performance-indicator enrollment for 2025.",
    "CMS suppresses SDUD cells under 11 prescriptions, so a state total is a lower bound when some NDC rows are suppressed.",
    "The District of Columbia is omitted from this outline map. Source: CMS SDUD and CMS enrollment files.",
    sep = "\n"
  )
  plot <- ggplot2::ggplot(merged, ggplot2::aes(long, lat, group = group, fill = rate_enr)) +
    ggplot2::geom_polygon(color = "white", linewidth = 0.15) +
    ggplot2::coord_fixed(1.3) +
    ggplot2::facet_wrap(~year, ncol = 2) +
    ggplot2::scale_fill_viridis_c(option = "C", na.value = "#d6d3d1", name = "Per 1,000\nenrollees") +
    ggplot2::labs(
      title = "Medicaid buprenorphine for opioid use disorder, by state",
      subtitle = "Prescriptions per 1,000 Medicaid enrollees. Darker states have higher rates.",
      x = NULL, y = NULL, caption = cap
    ) +
    theme_study("right") +
    ggplot2::theme(
      axis.text = ggplot2::element_blank(),
      panel.grid = ggplot2::element_blank(),
      legend.title = ggplot2::element_text(size = 9, color = COL$ink)
    )
  save_fig(path, plot, width = 11.2, height = 8.4)
}

write_trend_figure <- function(trends, path, estimates) {
  dat <- trends
  dat$series <- ifelse(
    is.na(dat$rate_enr),
    "Per 100,000 residents",
    "Per 1,000 Medicaid enrollees"
  )
  pop <- dat
  pop$rate <- pop$rate_pop
  enr <- dat[!is.na(dat$rate_enr), , drop = FALSE]
  enr$rate <- enr$rate_enr
  pop$panel <- "Prescriptions per 100,000 residents"
  enr$panel <- "Prescriptions per 1,000 Medicaid enrollees"
  both <- rbind(
    pop[, c("group", "date", "rate", "panel")],
    enr[, c("group", "date", "rate", "panel")]
  )
  both$panel <- factor(
    both$panel,
    levels = c(
      "Prescriptions per 100,000 residents",
      "Prescriptions per 1,000 Medicaid enrollees"
    )
  )
  marks <- data.frame(
    date = as.Date(c("2014-01-01", "2020-10-01")),
    label = c("Most states expand, January 2014", "Nebraska expands, October 2020"),
    y = c(980, 980),
    panel = factor(
      "Prescriptions per 100,000 residents",
      levels = levels(both$panel)
    )
  )
  takeaway <- sprintf(
    "Callaway-Sant'Anna ATT: %s prescriptions per 100,000 residents (95%% CI %s to %s).",
    fmt_num(estimates$cs_pop$att, 2),
    fmt_num(estimates$cs_pop$low, 2),
    fmt_num(estimates$cs_pop$high, 2)
  )
  cap <- paste(
    "Group rates pool prescriptions and denominators. Expansion states are those that adopted the ACA expansion by 2025, including later expanders.",
    "Never-expanded states: Alabama, Florida, Georgia, Kansas, Mississippi, South Carolina, Tennessee, Texas, Wisconsin, Wyoming.",
    "Enrollment rates start in 2014, when CMS MBES monthly enrollment begins. 2025 enrollment uses the CMS performance-indicator file.",
    takeaway,
    sep = "\n"
  )
  plot <- ggplot2::ggplot(both, ggplot2::aes(date, rate, color = group)) +
    ggplot2::geom_vline(
      data = marks,
      ggplot2::aes(xintercept = date),
      color = COL$muted,
      linewidth = 0.35,
      linetype = "22"
    ) +
    ggplot2::geom_line(linewidth = 0.9) +
    ggplot2::geom_text(
      data = marks,
      ggplot2::aes(x = date, y = y, label = label),
      inherit.aes = FALSE,
      hjust = -0.02,
      vjust = 0,
      size = 2.7,
      color = COL$ink,
      family = "Inter"
    ) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::facet_wrap(~panel, ncol = 1, scales = "free_y") +
    ggplot2::scale_color_manual(values = c("Expanded" = COL$blue, "Never expanded" = COL$vermillion)) +
    ggplot2::scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
    ggplot2::labs(
      title = "Buprenorphine rose faster in Medicaid expansion states",
      subtitle = "OUD buprenorphine only. Pain products (Butrans, Belbuca, Buprenex) are excluded.",
      x = NULL,
      y = NULL,
      caption = cap,
      color = NULL
    ) +
    theme_study("bottom")
  save_fig(path, plot, width = 10.6, height = 8.6)
}

write_event_figure <- function(estimates, path) {
  dyn <- estimates$cs_pop$dynamic
  dyn <- dyn[dyn$event_time >= -12 & dyn$event_time <= 16, , drop = FALSE]
  takeaway <- sprintf(
    "Overall ATT %s (95%% CI %s to %s) prescriptions per 100,000 residents.",
    fmt_num(estimates$cs_pop$att, 2),
    fmt_num(estimates$cs_pop$low, 2),
    fmt_num(estimates$cs_pop$high, 2)
  )
  cap <- paste(
    "Callaway and Sant'Anna group-time estimates, aggregated by quarters relative to expansion.",
    "Controls are never-expanded states. The reference period is the quarter before expansion.",
    "Early partial expansions in 2010 and 2011 are not the treatment dates. Primary dates are KFF ACA implementation dates.",
    takeaway,
    sep = "\n"
  )
  plot <- ggplot2::ggplot(dyn, ggplot2::aes(event_time, att)) +
    ggplot2::geom_hline(yintercept = 0, color = COL$muted, linewidth = 0.35) +
    ggplot2::geom_vline(xintercept = -0.5, color = COL$vermillion, linewidth = 0.4, linetype = "22") +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = low, ymax = high), fill = COL$sky, alpha = 0.35) +
    ggplot2::geom_line(color = COL$blue, linewidth = 0.8) +
    ggplot2::geom_point(color = COL$blue, size = 1.7) +
    ggplot2::annotate(
      "text",
      x = -11.6, y = max(dyn$high, na.rm = TRUE),
      label = "Before expansion",
      hjust = 0, size = 3.1, color = COL$muted, family = "Inter"
    ) +
    ggplot2::annotate(
      "text",
      x = 1, y = max(dyn$high, na.rm = TRUE),
      label = "After expansion",
      hjust = 0, size = 3.1, color = COL$muted, family = "Inter"
    ) +
    ggplot2::labs(
      title = "Event study: buprenorphine after Medicaid expansion",
      subtitle = "Dynamic effects with 95% confidence intervals. Outcome: prescriptions per 100,000 residents.",
      x = "Quarters relative to expansion",
      y = "Change in prescriptions per 100,000",
      caption = cap
    ) +
    theme_study("none")
  save_fig(path, plot, width = 10.4, height = 6.6)
}

write_nebraska_figure <- function(estimates, path) {
  ne <- estimates$nebraska$nebraska
  cmp <- estimates$nebraska$comparison
  dat <- rbind(
    data.frame(date = ne$date, rate = ne$rate_pop, series = "Nebraska"),
    data.frame(date = cmp$date, rate = cmp$rate_pop, series = "Never-expanded states")
  )
  spot <- estimates$nebraska$pop
  takeaway <- sprintf(
    "Nebraska: %s to %s per 100,000. Comparison states: %s to %s. Difference in changes: %s.",
    fmt_num(spot$ne_pre, 1), fmt_num(spot$ne_post, 1),
    fmt_num(spot$cmp_pre, 1), fmt_num(spot$cmp_post, 1),
    fmt_num(spot$did, 1)
  )
  cap <- paste(
    "Pre window: 2018 Q1 through 2020 Q3. Post window: 2021 Q1 through 2022 Q4. The expansion quarter, 2020 Q4, is left out of both windows.",
    "Comparison series is the unweighted mean of the 10 never-expanded states.",
    takeaway,
    "Source: CMS SDUD and Census Bureau.",
    sep = "\n"
  )
  plot <- ggplot2::ggplot(dat, ggplot2::aes(date, rate, color = series)) +
    ggplot2::geom_vline(xintercept = as.Date("2020-10-01"), color = COL$ink, linewidth = 0.4) +
    ggplot2::geom_line(linewidth = 0.95) +
    ggplot2::annotate(
      "text",
      x = as.Date("2020-08-01"),
      y = max(dat$rate, na.rm = TRUE) + 18,
      label = "Nebraska expands, 1 October 2020",
      hjust = 1,
      vjust = 0,
      size = 3.1,
      family = "Inter",
      color = COL$ink
    ) +
    ggplot2::coord_cartesian(ylim = c(0, max(dat$rate, na.rm = TRUE) + 28), clip = "off") +
    ggplot2::scale_color_manual(values = c("Nebraska" = COL$blue, "Never-expanded states" = COL$vermillion)) +
    ggplot2::scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
    ggplot2::labs(
      title = "Nebraska after the October 2020 expansion",
      subtitle = "OUD buprenorphine prescriptions per 100,000 residents.",
      x = NULL,
      y = "Prescriptions per 100,000 residents",
      caption = cap,
      color = NULL
    ) +
    theme_study("bottom")
  save_fig(path, plot, width = 10.4, height = 6.8)
}

write_spend_figure <- function(panel, form_q, path) {
  nat <- stats::aggregate(cbind(prescriptions, spending) ~ year + quarter + date, data = panel, FUN = sum)
  nat$spend_per_rx <- nat$spending / nat$prescriptions
  form_q$date <- as.Date(sprintf("%d-%02d-15", form_q$year, (form_q$quarter - 1L) * 3L + 2L))
  form_q$formulation <- factor(
    form_q$formulation,
    levels = c("Tablet", "Film", "Long-acting injectable", "Other OUD")
  )
  # Two-panel figure: spending per prescription, then formulation mix.
  p1 <- ggplot2::ggplot(nat, ggplot2::aes(date, spend_per_rx)) +
    ggplot2::geom_line(color = COL$blue, linewidth = 0.9) +
    ggplot2::labs(
      title = "Spending per OUD buprenorphine prescription",
      subtitle = "National total Medicaid reimbursement divided by unsuppressed prescriptions.",
      x = NULL,
      y = "Dollars per prescription"
    ) +
    theme_study("none")
  p2 <- ggplot2::ggplot(form_q, ggplot2::aes(date, prescriptions, fill = formulation)) +
    ggplot2::geom_area(alpha = 0.92, color = "white", linewidth = 0.15) +
    ggplot2::scale_y_continuous(labels = scales::comma) +
    ggplot2::scale_fill_manual(values = c(
      "Tablet" = COL$blue,
      "Film" = COL$orange,
      "Long-acting injectable" = COL$green,
      "Other OUD" = COL$purple
    )) +
    ggplot2::labs(
      title = "Formulation mix",
      subtitle = "Film includes Suboxone film and Bunavail. Injectables are Sublocade and Brixadi.",
      x = NULL,
      y = "Prescriptions",
      fill = NULL,
      caption = paste(
        "Unsuppressed SDUD rows only. Dosage form comes from the FDA NDC Directory.",
        "Unmatched oral OUD products are counted as tablets.",
        "Source: CMS SDUD and FDA NDC Directory.",
        sep = "\n"
      )
    ) +
    theme_study("bottom")
  combined <- p1 / p2
  save_fig(path, combined, width = 10.6, height = 9.2)
}

write_interactive_map <- function(annual, path) {
  dat <- annual[annual$year == max(annual$year), , drop = FALSE]
  dat$hover <- sprintf(
    "%s<br>%s prescriptions per 1,000 enrollees<br>%s per 100,000 residents",
    dat$state_name,
    ifelse(is.na(dat$rate_enr), "not available", fmt_num(dat$rate_enr, 1)),
    fmt_num(dat$rate_pop, 1)
  )
  # plotly choropleth uses state abbreviations.
  fig <- plotly::plot_geo(dat, locationmode = "USA-states")
  fig <- plotly::add_trace(
    fig,
    z = ~rate_enr,
    locations = ~state,
    text = ~hover,
    hoverinfo = "text",
    colorscale = "Viridis",
    colorbar = list(title = "Per 1,000 enrollees")
  )
  fig <- plotly::layout(
    fig,
    title = list(text = paste0("Medicaid OUD buprenorphine, ", max(dat$year))),
    geo = list(scope = "usa", showlakes = FALSE, lakecolor = "white")
  )
  if (file.exists("/usr/bin/pandoc")) Sys.setenv(RSTUDIO_PANDOC = "/usr/bin")
  htmlwidgets::saveWidget(plotly::as_widget(fig), path, selfcontained = TRUE)
  sidecar <- sub("\\.html$", "_files", path)
  if (dir.exists(sidecar) && file.info(path)$size > 100000) {
    unlink(sidecar, recursive = TRUE)
  }
  invisible(path)
}

write_summary_figure <- function(estimates, trends, path) {
  # One-page visual summary built from the headline estimates and the group trends.
  pop <- trends
  pop$rate <- pop$rate_pop
  last <- pop[pop$year == max(pop$year) & pop$quarter == 4, ]
  first <- pop[pop$year == min(pop$year) & pop$quarter == 1, ]
  att_line <- sprintf(
    "Overall ATT: %s prescriptions per 100,000 (95%% CI %s to %s)",
    fmt_num(estimates$cs_pop$att, 2),
    fmt_num(estimates$cs_pop$low, 2),
    fmt_num(estimates$cs_pop$high, 2)
  )
  ne_line <- sprintf(
    "Nebraska difference in changes, 2018-2020 vs 2021-2022: %s per 100,000",
    fmt_num(estimates$nebraska$pop$did, 1)
  )
  p <- ggplot2::ggplot(pop, ggplot2::aes(date, rate, color = group)) +
    ggplot2::geom_line(linewidth = 1) +
    ggplot2::scale_color_manual(values = c("Expanded" = COL$blue, "Never expanded" = COL$vermillion)) +
    ggplot2::labs(
      title = "Medicaid expansion and buprenorphine for opioid use disorder",
      subtitle = att_line,
      x = NULL,
      y = "Prescriptions per 100,000 residents",
      color = NULL,
      caption = paste(
        ne_line,
        "Public CMS State Drug Utilization Data, 2010-2025. Independent analysis. Not a statement from CMS, Nebraska DHHS, or any employer.",
        sep = "\n"
      )
    ) +
    theme_study("bottom") +
    ggplot2::theme(plot.title = ggplot2::element_text(size = 18))
  save_fig(path, p, width = 11, height = 7.2)
}

write_figures <- function(prepared, estimates, out_dir) {
  annual <- annual_state_rates(prepared$panel)
  trends <- group_trends(prepared$panel)
  write_map_figure(annual, file.path(out_dir, "figure-choropleth.png"))
  write_trend_figure(trends, file.path(out_dir, "figure-trends.png"), estimates)
  write_event_figure(estimates, file.path(out_dir, "figure-event-study.png"))
  write_nebraska_figure(estimates, file.path(out_dir, "figure-nebraska.png"))
  write_spend_figure(prepared$panel, prepared$form_q, file.path(out_dir, "figure-spending-mix.png"))
  write_interactive_map(annual, file.path(out_dir, "figure-choropleth-interactive.html"))
  write_summary_figure(estimates, trends, file.path(out_dir, "figure-visual-summary.png"))
  utils::write.csv(annual, file.path(out_dir, "annual-state-rates.csv"), row.names = FALSE)
  utils::write.csv(trends, file.path(out_dir, "group-trends.csv"), row.names = FALSE)
  invisible(list(annual = annual, trends = trends))
}
