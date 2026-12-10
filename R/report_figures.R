library(ggplot2)

duty_colours <- c(Early = "#986600", Late = "#087975", Night = "#575599")
duty_shapes <- c(Early = 16, Late = 17, Night = 15)
duty_labels <- c("Early (06:30\u201314:30)", "Late (14:30\u201322:30)", "Night (22:30\u201306:30)")

duty_scales <- function(shapes = TRUE, labels = duty_labels) list(
  scale_colour_manual(NULL, values = duty_colours, breaks = names(duty_colours), labels = labels),
  if (shapes) scale_shape_manual(NULL, values = duty_shapes, breaks = names(duty_shapes), labels = labels)
)

# Exact ggthemr Solarized plot area, grid, line and text colours:
# https://github.com/Mikata-Project/ggthemr/blob/f04aca60b5e0c7a4b6af324a6b3bbcaa9d35609b/R/palettes.R#L260-L270
report_style <- function() {
  theme_minimal(base_size = 9.5, base_family = "Arial") +
    theme(
      text = element_text(colour = "#073642"),
      axis.text = element_text(size = 8.5, colour = "#586e75"),
      axis.title = element_text(size = 9.2),
      plot.title = element_text(size = 11, margin = margin(b = 5)),
      plot.title.position = "plot",
      plot.background = element_rect(colour = NA, fill = "white"),
      panel.background = element_rect(colour = NA, fill = "#fdf6e3"),
      panel.grid.major = element_line(colour = "#eee8d5", linewidth = 0.50),
      panel.grid.minor = element_blank(),
      legend.position = "none",
      plot.margin = margin(4, 8, 3, 5)
    )
}

panel_heading <- function(letter, title) bquote(bold(.(letter)) ~ .(title))

# A layout matrix can give a panel the full figure width by repeating its index.
save_panels <- function(plots, arrangement, path, height_mm, legend_plot = NULL,
                        row_heights = rep(1, nrow(arrangement)),
                        col_widths = rep(1, ncol(arrangement)), legend_after = nrow(arrangement)) {
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  if (tolower(tools::file_ext(path)) == "pdf") {
    if (capabilities("aqua")) {
      grDevices::quartz(type = "pdf", file = path, width = 178 / 25.4, height = height_mm / 25.4,
                        title = "Manuscript figure", family = "Arial", bg = "white")
    } else {
      grDevices::cairo_pdf(path, width = 178 / 25.4, height = height_mm / 25.4,
                           family = "Arial", bg = "white")
    }
  } else {
    grDevices::png(path, width = 178, height = height_mm, units = "mm", res = 600, bg = "white")
  }
  on.exit(grDevices::dev.off(), add = TRUE)
  heights <- grid::unit(row_heights, "null")
  row_map <- seq_len(nrow(arrangement))
  if (!is.null(legend_plot)) {
    heights <- do.call(grid::unit.c, append(lapply(row_heights, grid::unit, units = "null"), list(grid::unit(7, "mm")), after = legend_after))
    row_map <- row_map + (row_map > legend_after)
  }
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(layout = grid::grid.layout(length(heights), ncol(arrangement),
                                                                widths = grid::unit(col_widths, "null"), heights = heights)))
  grobs <- lapply(plots, ggplotGrob)
  if (ncol(arrangement) == 1L) {
    widths <- do.call(grid::unit.pmax, lapply(grobs, "[[", "widths"))
    for (i in seq_along(grobs)) grobs[[i]]$widths <- widths
  }
  # Align plot tops and baselines within a row, preserving each panel's axis space.
  for (r in seq_len(nrow(arrangement))) {
    indices <- unique(arrangement[r, ])
    align <- do.call(grid::unit.pmax, lapply(grobs[indices], "[[", "heights"))
    for (i in indices) grobs[[i]]$heights <- align
  }
  for (i in seq_along(grobs)) {
    cells <- which(arrangement == i, arr.ind = TRUE)
    grid::pushViewport(grid::viewport(layout.pos.row = range(row_map[cells[, 1]]), layout.pos.col = range(cells[, 2])))
    grid::grid.draw(grobs[[i]])
    grid::popViewport()
  }
  if (!is.null(legend_plot)) {
    key <- ggplotGrob(legend_plot + theme(legend.position = "bottom"))
    grid::pushViewport(grid::viewport(layout.pos.row = legend_after + 1L, layout.pos.col = 1:ncol(arrangement)))
    grid::grid.draw(key$grobs[[match("guide-box-bottom", key$layout$name)]])
    grid::popViewport()
  }
  invisible(path)
}

write_example_traces <- function(light, path) {
  id <- light$example_participant
  days <- subset(light$roster, participant == id, c(day, date))
  days <- days[order(days$day), ]
  tz <- "Europe/Berlin"
  days$midnight <- as.POSIXct(paste(days$date, "00:00:00"), tz = tz)
  local_hour <- function(time, midnight) as.numeric(difftime(time, midnight, units = "hours"))
  solar <- munich_sun_reference[match(days$day, munich_sun_reference$day), ]
  clock_label <- function(t) format(t + 30, "%H:%M", tz = tz)
  strip_labels <- paste0("Day ", days$day, "\n", clock_label(solar$sunrise), "\u2013", clock_label(solar$sunset))
  days$day <- factor(days$day, levels = days$day, labels = strip_labels)

  # Intersect roster/coverage intervals with each calendar date; one night duty
  # draws from its start to midnight on one row and from midnight to end on the next.
  day_segments <- function(intervals) {
    spans <- merge(intervals, days[c("day", "midnight")], by = NULL)
    spans$begin <- pmax(0, local_hour(spans$start, spans$midnight))
    spans$finish <- pmin(24, local_hour(spans$end, spans$midnight))
    spans[spans$finish > spans$begin, ]
  }
  duty <- day_segments(subset(light$shifts, participant == id, c(start, end, shift)))
  coverage <- day_segments(subset(light$coverage_runs, participant == id, c(start, end, status)))
  data <- subset(light$minutes, participant == id)
  index <- match(as.Date(data$time, tz = tz), days$date)
  data$day <- days$day[index]
  data$hour <- local_hour(data$time, days$midnight[index])
  # Interrupt the line at every absent minute, including a change of date.
  minute <- floor(as.numeric(data$time) / 60)
  data$run <- cumsum(c(TRUE, diff(minute) != 1L | diff(index) != 0L))
  borders <- data.frame(day = rep(days$day, 2L), hour = c(solar$sunrise_minute, solar$sunset_minute) / 60)

  channel <- function(value, heading, breaks, labels, top, days_on_left, ink) {
    d <- data
    d$value <- value
    plot <- ggplot(d, aes(hour, value)) +
      # Use white for recorded off-duty time so the plot background does not
      # suggest another roster category. Duties and gaps overlay this layer.
      geom_rect(data = subset(coverage, status == "Recorded"),
                aes(xmin = begin, xmax = finish, ymin = -Inf, ymax = Inf),
                fill = "white", inherit.aes = FALSE) +
      geom_vline(xintercept = seq(0, 24, 6), colour = "#e3e7e6", linewidth = 0.36) +
      geom_hline(yintercept = breaks[breaks <= 1.12*top], colour = "#e3e7e6", linewidth = 0.36) +
      geom_rect(data = duty, aes(xmin = begin, xmax = finish, ymin = -Inf, ymax = Inf, fill = shift),
                inherit.aes = FALSE) +
      geom_rect(data = subset(coverage, status != "Recorded"),
                aes(xmin = begin, xmax = finish, ymin = -Inf, ymax = Inf, fill = "No record"),
                inherit.aes = FALSE) +
      geom_vline(data = borders, aes(xintercept = hour, linetype = "Munich reference"), colour = "#9b5b16",
                 linewidth = 0.50) +
      geom_line(aes(group = run), colour = ink, linewidth = 0.50, na.rm = TRUE) +
      facet_grid(rows = vars(day), switch = "y") +
      scale_fill_manual(NULL, values = c(Early = "#efc9bb", Late = "#c1e0d9", Night = "#d9d4e9", "No record" = "#c4c7c6"),
                        breaks = c(names(duty_colours), "No record"), labels = c(duty_labels, "No record")) +
      scale_linetype_manual(NULL, values = c("Munich reference" = "dashed"), labels = "Munich reference rise / set") +
      guides(fill = guide_legend(order = 1), linetype = guide_legend(order = 2)) +
      scale_x_continuous(breaks = seq(0, 24, 6), labels = c("00", "06", "12", "18", "24"),
                         limits = c(0, 24), expand = expansion(add = 0.18)) +
      scale_y_continuous(breaks = breaks, labels = labels, limits = c(-0.035*top, 1.12*top),
                         expand = c(0, 0)) +
      report_style() +
      theme(panel.spacing.y = grid::unit(2.2, "mm"), strip.placement = "outside",
            strip.text.y.left = element_text(angle = 0, size = 7.5, lineheight = 1.1, hjust = 0,
                                              margin = margin(0, 3, 0, 0)),
            strip.background = element_blank(), axis.text.y = element_text(size = 7.3),
            legend.text = element_text(size = 8.0), legend.key.width = grid::unit(4.0, "mm"),
            legend.key.height = grid::unit(2.5, "mm"), legend.spacing.x = grid::unit(1.0, "mm"),
            panel.grid.major.x = element_line(colour = "#eee8d5", linewidth = 0.50),
            plot.margin = margin(4, 4, 3, 4)) +
      labs(title = heading, x = "Local clock hour", y = NULL)
    if (!days_on_left) plot <- plot + theme(strip.text.y.left = element_blank())
    plot
  }
  activity_trace <- channel(sqrt(data$pim), panel_heading("A", "Wrist activity (PIM)"),
                            sqrt(c(0, 10000, 50000)), c("0", "10k", "50k"),
                            sqrt(max(data$pim, na.rm = TRUE)), TRUE, "#41474a")
  light_trace <- channel(log10(1 + data$edi), panel_heading("B", "Melanopic EDI (lx)"),
                         log10(1 + c(0, 100, 10000)), c("0", "100", "10k"),
                         max(log10(1 + data$edi), na.rm = TRUE), FALSE, "#076082")
  save_panels(list(activity_trace, light_trace, coverage_timeline(light)),
              matrix(c(1, 2, 3, 3), nrow = 2, byrow = TRUE), path, height_mm = 188,
              row_heights = c(2.6, 1), col_widths = c(1.17, 1), legend_plot = activity_trace, legend_after = 1)
}

write_exposure_figure <- function(light, path) {
  p <- light$participant
  # Plot log10(x + 0.1) for the points and violin densities. A reported
  # geometric mean of zero therefore stays visible at its original value.
  p <- p[order(p$shift, p$geo_edi, p$participant), ]
  p$y <- log_zero_inflated(p$geo_edi)
  p$x <- as.integer(p$shift) + ave(p$geo_edi, p$shift, FUN = function(x) {
    rep(c(-0.15, 0.08, -0.02, 0.17), length.out = length(x))
  })
  means <- light$group
  means$x <- as.integer(means$shift)
  means$y <- log_zero_inflated(means$geo_edi)
  ticks <- c(0, 0.1, 1, 10, 100, 1000, 10000)
  compact <- report_style() +
    theme(plot.title = element_text(size = 9.8, margin = margin(b = 5)),
          axis.title = element_text(size = 8.2), axis.text = element_text(size = 7.7),
          plot.margin = margin(4, 3, 4, 2))
  individual <- ggplot(p, aes(x, y, colour = shift, shape = shift)) +
    geom_violin(aes(x = as.integer(shift), y = y, group = shift, colour = shift, fill = shift),
                inherit.aes = FALSE, width = 0.78, scale = "width", trim = TRUE, alpha = 0.17,
                linewidth = 0.50, show.legend = FALSE) +
    scale_fill_manual(values = duty_colours, guide = "none") +
    geom_segment(data = means, aes(x = x - 0.31, xend = x + 0.31, y = y, yend = y),
                 inherit.aes = FALSE, colour = "#18383f", linewidth = 0.88) +
    geom_point(size = 1.65) +
    expand_limits(y = log_zero_inflated(1000)) +
    scale_y_continuous(breaks = log_zero_inflated(ticks), labels = c("0", "0.1", "1", "10", "100", "1k", "10k"),
                       limits = c(log_zero_inflated(0), NA), expand = expansion(mult = 0.035)) +
    scale_x_continuous(breaks = 1:3, labels = names(duty_colours), limits = c(0.55, 3.45), expand = c(0, 0)) +
    duty_scales() + compact + theme(panel.grid.major.x = element_blank()) +
    labs(title = panel_heading("A", "Geometric means"), x = "Shift", y = "Melanopic EDI (lx)")

  full <- subset(light$minutes, shift_id %in% light$shifts$shift_id[light$shifts$complete] & is.finite(edi))
  # Evaluate each person's empirical CDF separately, giving people equal weight under unequal rosters.
  thresholds <- sort(unique(c(0, 10^seq(-2, log10(max(full$edi)), length.out = 300), 250, max(full$edi))))
  grouped <- split(full, list(full$participant, full$shift), drop = TRUE)
  cdfs <- do.call(rbind, lapply(grouped, function(g) {
    data.frame(participant = g$participant[1], shift = g$shift[1], threshold = thresholds,
               pct = 100 * stats::ecdf(g$edi)(thresholds))
  }))
  middle <- aggregate(pct ~ shift + threshold, cdfs, median)
  distribution <- ggplot(cdfs, aes(log10(1 + threshold), pct, colour = shift)) +
    geom_line(aes(group = interaction(shift, participant)), alpha = 0.21, linewidth = 0.50) +
    geom_vline(xintercept = log10(251), colour = "#586e75", linewidth = 0.50, linetype = "dashed") +
    geom_line(data = middle, linewidth = 0.85) +
    scale_x_continuous(breaks = log10(1 + c(0, 10, 1000, 100000)),
                       labels = c("0", "10", "1k", "100k"), expand = expansion(mult = 0.02)) +
    scale_y_continuous(breaks = seq(0, 100, 25), limits = c(0, 100), expand = expansion(add = 2)) +
    duty_scales(shapes = FALSE) + compact + theme(plot.margin = margin(4, 6, 4, 2)) +
    labs(title = panel_heading("B", "Minute distributions"), x = "Melanopic EDI (lx)", y = "Minutes at or below (%)")

  # Plot equal-weight percentiles of the per-person percentage within each 30-minute bin.
  bins <- light$bins30
  summaries <- aggregate(pct_250 ~ shift + bin30, bins, function(x) {
    unname(quantile(x, c(0.25, 0.5, 0.75)))
  })
  limits <- summaries$pct_250
  summaries$lo <- limits[, 1]
  summaries$middle <- limits[, 2]
  summaries$hi <- limits[, 3]
  summaries$elapsed <- (summaries$bin30 - 0.5) / 2
  profile <- ggplot(summaries, aes(elapsed, middle, colour = shift)) +
    geom_ribbon(aes(ymin = lo, ymax = hi, fill = shift), colour = NA, alpha = 0.16) +
    geom_line(linewidth = 0.65) +
    geom_point(aes(shape = shift), size = 1.45) +
    scale_x_continuous(breaks = seq(0, 8, 2), limits = c(0, 8), expand = expansion(add = 0.04)) +
    scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 25), expand = expansion(add = 2)) +
    scale_fill_manual(NULL, values = duty_colours, guide = "none") +
    duty_scales() + compact + theme(panel.grid.major.x = element_blank()) +
    labs(title = panel_heading("C", "30-minute profiles"), x = "Hours since duty start",
         y = "Minutes at or above 250 lx (%)")
  save_panels(list(individual, distribution, profile), matrix(1:3, nrow = 1),
              path, height_mm = 78, legend_plot = individual, col_widths = c(0.88, 1.04, 1.14))
}

coverage_timeline <- function(light) {
  ids <- light$windows$participant
  midnight <- as.POSIXct(paste(format(light$windows$start, "%Y-%m-%d", tz = "Europe/Berlin"), "00:00:00"),
                         tz = "Europe/Berlin")
  spans <- light$coverage_runs
  origin <- midnight[match(spans$participant, ids)]
  spans$left <- as.numeric(difftime(spans$start, origin, units = "days"))
  spans$right <- as.numeric(difftime(spans$end, origin, units = "days"))
  spans$row <- match(spans$participant, rev(ids))
  fills <- c("Recorded" = "#658689", "Outside study window" = "#cfcebf", "Absent from export" = "#262932")
  ggplot(spans) +
    geom_vline(xintercept = 1:6, colour = "#e3ddca", linewidth = 0.50) +
    geom_rect(aes(xmin = left, xmax = right, ymin = row - 0.3, ymax = row + 0.3, fill = status)) +
    scale_fill_manual(NULL, values = fills, breaks = names(fills),
                      labels = c("Logged at 1-minute intervals", "Outside study window", "Absent within window")) +
    scale_x_continuous(breaks = (1:7) - 0.5, labels = 1:7, limits = c(0, 7), expand = expansion(add = 0.03)) +
    scale_y_continuous(breaks = seq_along(ids), labels = rev(ids), expand = expansion(add = 0.15)) +
    report_style() +
    theme(panel.grid.major = element_blank(), legend.position = "bottom", axis.text.y = element_text(size = 7.4),
          legend.key.height = grid::unit(2.4, "mm"), legend.key.width = grid::unit(3.8, "mm"),
          legend.text = element_text(size = 8), legend.margin = margin(0, 0, 0, 0), plot.margin = margin(0, 4, 3, 4)) +
    labs(title = panel_heading("C", "Recording coverage across all eight workers"), x = "Roster day", y = NULL)
}

write_rest_figure <- function(rest, path) {
  d <- subset(rest$recovery, eligible)
  # Use midnight of the rostered start date as the common origin so episodes
  # crossing midnight remain contiguous and following-day daytime rest is visible.
  origin <- as.POSIXct(paste(format(d$start, "%Y-%m-%d", tz = "Europe/Berlin"), "00:00:00"),
                       tz = "Europe/Berlin")
  clock <- function(time) as.numeric(difftime(time, origin, units = "hours"))
  d$from <- clock(d$end)
  d$begin <- clock(d$main_start)
  d$finish <- clock(d$main_end)
  d <- d[order(d$shift, d$begin, d$participant), ]
  d$row <- rev(seq_len(nrow(d))) + nlevels(d$shift) - as.integer(d$shift)
  centres <- aggregate(row ~ shift, d, mean)
  episodes <- ggplot(d, aes(y = row, yend = row)) +
    geom_segment(aes(x = from, xend = from + 16), colour = "#c8c0ab", linewidth = 0.52) +
    geom_vline(xintercept = 24, linetype = "dashed", colour = "#8c9998", linewidth = 0.50) +
    geom_segment(aes(x = begin, xend = finish, colour = shift), linewidth = 0.95, na.rm = TRUE) +
    geom_point(data = subset(d, main_left), aes(x = begin), shape = 21, size = 1.5,
               fill = "white", colour = "#073642", stroke = 0.38) +
    geom_point(data = subset(d, main_right), aes(x = finish), shape = 21, size = 1.5,
               fill = "white", colour = "#073642", stroke = 0.38) +
    scale_y_continuous(breaks = centres$row, labels = as.character(centres$shift),
                       expand = expansion(add = 1.0)) +
    scale_x_continuous(breaks = c(18, 24, 30, 36, 42), labels = c("18:00", "00:00", "06:00", "12:00", "18:00"),
                       limits = c(14, 47), expand = expansion(add = 0.15)) +
    duty_scales(shapes = FALSE) + report_style() + theme(panel.grid.major.y = element_blank()) +
    labs(title = panel_heading("A", "Longest post-duty rest episode"), x = "Local clock time", y = NULL)

  p <- rest$participant
  windows <- data.frame(shift = d$shift, value = d$rest_minutes / 60, type = "Individual window")
  means <- data.frame(shift = p$shift, value = p$rest_minutes / 60, type = "Participant mean")
  points <- rbind(windows, means)
  points <- points[order(points$shift, points$type, points$value), ]
  group_row <- function(shift) 4 - match(shift, names(duty_colours))
  # Separate the two sets of estimates vertically, with deterministic offsets for close points.
  points$row <- group_row(points$shift) + ifelse(points$type == "Participant mean", 0.18, -0.18) +
    ave(points$value, points$shift, points$type, FUN = function(x) rep(c(-0.045, 0.045), length.out = length(x)))
  summary <- aggregate(value ~ shift, means, function(x) c(min(x), median(x), max(x)))
  summary$row <- group_row(summary$shift)
  summary$lo <- summary$value[, 1]
  summary$centre <- summary$value[, 2]
  summary$hi <- summary$value[, 3]
  durations <- ggplot(points, aes(value, row, colour = shift, shape = type)) +
    geom_segment(data = summary, aes(x = lo, xend = hi, y = row, yend = row), inherit.aes = FALSE,
                 colour = "#405158", linewidth = 0.52) +
    geom_segment(data = summary, aes(x = centre, xend = centre, y = row - 0.09, yend = row + 0.09),
                 inherit.aes = FALSE, colour = "#1c343a", linewidth = 0.95) +
    geom_point(size = 1.85, stroke = 0.50) +
    scale_colour_manual(values = duty_colours, guide = "none") +
    scale_shape_manual(NULL, values = c("Individual window" = 1, "Participant mean" = 16)) +
    scale_x_continuous(breaks = seq(0, 16, 4), limits = c(0, 16), expand = expansion(add = 0.3)) +
    scale_y_continuous(breaks = 1:3, labels = rev(names(duty_colours)), limits = c(0.55, 3.45), expand = c(0, 0)) +
    report_style() + theme(panel.grid.major.y = element_blank(), legend.text = element_text(size = 8.4)) +
    labs(title = panel_heading("B", "Total post-duty rest"), x = "Hours scored as rest in 16 h", y = NULL)
  save_panels(list(episodes, durations), matrix(1:2, nrow = 1), path, height_mm = 99,
              col_widths = c(1.26, 1), legend_plot = durations)
}

write_report_figures <- function(light, rest, directory = "figures") {
  write_example_traces(light, file.path(directory, "example-traces.png"))
  write_exposure_figure(light, file.path(directory, "shift-exposure.png"))
  write_rest_figure(rest, file.path(directory, "rest-timing.png"))
}
