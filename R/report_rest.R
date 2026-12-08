# Consolidated rest from wrist activity, following the MASDA method (Loock et
# al., doi:10.1111/jsr.13371) and the correlation procedure in pyActigraphy
# v1.2.2 (Hammad et al., doi:10.1371/journal.pcbi.1009514;
# https://github.com/ghammad/pyActigraphy/blob/v1.2.2/pyActigraphy/sleep/scoring/roenneberg.py).
# Scoring uses only wrist activity independently of light, sleep diaries or
# the roster.
true_runs <- function(x) {
  runs <- rle(!is.na(x) & x)
  end <- cumsum(runs$lengths)
  data.frame(first = (end - runs$lengths + 1L)[runs$values],
             last = end[runs$values], n = runs$lengths[runs$values])
}

rest_epochs <- function(sensor) {
  minute <- floor(as.numeric(sensor$time) / 60)
  grid <- seq.int(min(minute), max(minute))
  idx <- match(grid, minute)
  pim <- sensor$pim[idx]
  # Full calendar-aligned ten-minute bins only; leave an interior gap unscored.
  bin <- grid %/% 10L
  groups <- split(seq_along(grid), bin)
  means <- vapply(groups, function(i) if (length(i) == 10L) mean(pim[i]) else NA_real_, 0.0)
  start <- as.POSIXct(as.numeric(names(groups)) * 600, origin = "1970-01-01", tz = "Europe/Berlin")
  data.frame(participant = sensor$participant[1], time = start, end = start + 600,
             pim = unname(means))
}

classify_rest <- function(activity, fraction = 0.15) {
  # 24 h around the bin, including 72 earlier and 71 later bins; require
  # at least 12 h of valid context, following pyActigraphy's edge convention.
  n <- length(activity)
  i <- seq_len(n)
  observed <- is.finite(activity)
  first <- pmax(1L, i - 72L)
  last <- pmin(n, i + 71L)
  available <- c(0, cumsum(observed))
  counts <- c(0, cumsum(ifelse(observed, activity, 0)))
  count <- available[last + 1L] - available[first]
  trend <- (counts[last + 1L] - counts[first]) / count
  low <- activity <= fraction * trend
  low[count < 72L | !observed] <- NA
  scored <- ifelse(is.na(low), NA, FALSE)

  # Compare the low-activity sequence after each 30-minute seed with candidate
  # rectangular bouts. Correlations of binary vectors use cumulative counts.
  seeds <- subset(true_runs(low), n >= 3L)
  for (j in seq_len(nrow(seeds))) {
    onset <- seeds$first[j]
    if (isTRUE(scored[onset])) next
    test <- low[onset:min(n, onset + 71L)]
    gap <- match(NA, test)
    if (!is.na(gap)) test <- head(test, gap - 1L)
    m <- length(test)
    durations <- seq_along(test)
    k <- sum(test)
    # A wholly quiet segment has no defined correlation. Retain its observed
    # low-activity run, stopping at a missing bin, recording edge, or 12 h.
    best <- min(seeds$n[j], m)
    if (k < m && m >= 7L) {
      rho <- (m * cumsum(test) - durations * k) /
        sqrt(durations * (m - durations) * k * (m - k))
      # Use the highest peak greater than the next four correlations, resolving
      # ties to the earlier endpoint. Without a qualifying peak, retain only
      # the seed's uninterrupted quiet bins, including at a data boundary.
      peaks <- which(vapply(durations, function(d) {
        d >= 3L && d + 4L < m && all(rho[d] > rho[d + 1:4])
      }, FALSE))
      if (length(peaks)) best <- peaks[which.max(rho[peaks])]
    }
    scored[onset:(onset + best - 1L)] <- TRUE
  }
  scored
}

# Compute totals within fixed windows. Duration is time *inside* the window,
# including zero when fully observed. Main-episode times are clipped to it.
rest_by_duty <- function(shifts, epochs, after = FALSE) {
  n_bins <- if (after) 96L else 48L
  by_person <- split(epochs, epochs$participant)
  rows <- lapply(seq_len(nrow(shifts)), function(i) {
    duty <- shifts[i, ]
    e <- by_person[[duty$participant]]
    from <- if (after) duty$end else duty$start
    to <- from + n_bins * 600
    within <- which(e$time >= from & e$time < to)
    sleep <- e$rest[within]
    # The next duty can begin before 16 hours have elapsed after a night shift.
    another_duty <- after && any(shifts$participant == duty$participant &
                                  shifts$start < to & shifts$end > from)
    recorded <- sum(is.finite(e$pim[within]))
    scored <- sum(!is.na(sleep))
    eligible <- duty$complete && !another_duty && scored == n_bins
    runs <- true_runs(sleep)
    longest <- runs[which.max(runs$n), ]
    main_start <- main_end <- as.POSIXct(NA_real_, origin = "1970-01-01", tz = "Europe/Berlin")
    main_left <- main_right <- FALSE
    if (eligible && nrow(longest)) {
      begin <- within[longest$first]
      end <- within[longest$last]
      main_start <- e$time[begin]
      main_end <- e$time[end] + 600
      main_left <- begin == 1L || is.na(e$rest[begin - 1L]) || isTRUE(e$rest[begin - 1L])
      main_right <- end == nrow(e) || is.na(e$rest[end + 1L]) || isTRUE(e$rest[end + 1L])
    }
    data.frame(duty[c("participant", "shift", "shift_id", "start", "end", "complete")],
               recorded_minutes = recorded * 10L, scored_minutes = scored * 10L,
               another_duty, eligible,
               rest_minutes = if (eligible) sum(sleep) * 10L else NA_real_,
               main_minutes = if (!eligible) NA_real_ else if (nrow(longest)) longest$n * 10L else 0,
               main_start, main_end, main_left, main_right, main_boundary = main_left || main_right,
               onset_hours = as.numeric(difftime(main_start, from, units = "hours")),
               offset_hours = as.numeric(difftime(main_end, from, units = "hours")))
  })
  do.call(rbind, rows)
}

rest_summary <- function(duties) {
  complete <- duties[duties$eligible, ]
  by_person <- split(complete, complete[c("participant", "shift")], drop = TRUE)
  individual <- do.call(rbind, lapply(by_person, function(x) {
    data.frame(x[1L, c("participant", "shift")], duties = nrow(x),
               rest_minutes = mean(x$rest_minutes), main_minutes = mean(x$main_minutes),
               onset_hours = mean(x$onset_hours, na.rm = TRUE),
               offset_hours = mean(x$offset_hours, na.rm = TRUE))
  }))
  group <- do.call(rbind, lapply(split(individual, individual$shift, drop = TRUE), function(x) {
    data.frame(shift = x$shift[1L], n_people = nrow(x), duties = sum(x$duties),
               rest_minutes = median(x$rest_minutes), main_minutes = median(x$main_minutes),
               onset_hours = median(x$onset_hours, na.rm = TRUE),
               offset_hours = median(x$offset_hours, na.rm = TRUE))
  }))
  list(participant = individual, group = group)
}

analyse_rest <- function(light) {
  people <- split(light$minutes, light$minutes$participant)
  epochs <- do.call(rbind, lapply(people, rest_epochs))
  settings <- data.frame(method = c("Primary", "10% threshold", "25% threshold"),
                         fraction = c(.15, .10, .25))
  sensitivity <- vector("list", nrow(settings))
  for (j in seq_len(nrow(settings))) {
    epochs$rest <- as.logical(ave(epochs$pim, epochs$participant, FUN = function(x) {
      classify_rest(x, settings$fraction[j])
    }))
    recovery <- rest_by_duty(light$shifts, epochs, after = TRUE)
    duty <- rest_by_duty(light$shifts, epochs)
    post <- rest_summary(recovery)
    working <- rest_summary(duty)
    if (j == 1L) {
      result <- list(epochs = epochs, recovery = recovery, on_duty = duty,
                     participant = post$participant, group = post$group,
                     on_duty_participant = working$participant, on_duty_group = working$group)
    }
    sensitivity[[j]] <- rbind(data.frame(method = settings$method[j], period = "Recovery", post$group),
                              data.frame(method = settings$method[j], period = "On duty", working$group))
  }
  result$sensitivity <- do.call(rbind, sensitivity)
  result
}
