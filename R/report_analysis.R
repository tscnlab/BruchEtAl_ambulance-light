# All time calculations share a fictitious Monday at local midnight. Only the
# study day and minute of day are present in the released measurements.
read_study_roster <- function(path, anchor, tz) {
  roster <- read.csv(path, colClasses = c("character", "integer", "character",
                                         "character", "character", "logical"), na.strings = "")
  types <- c("Early", "Late", "Night", "Free")
  stopifnot(all(roster$day %in% 1:7), all(roster$shift %in% types),
            !anyNA(roster$disputed_start), all(table(roster$participant, factor(roster$day, 1:7)) == 1L))
  roster <- roster[order(roster$participant, roster$day), ]
  roster$shift <- factor(roster$shift, types)
  roster$code <- c("A", "B", "C", "F")[as.integer(roster$shift)]
  roster$date <- as.Date(anchor, tz = tz) + roster$day - 1L
  on <- roster$shift != "Free"
  stopifnot(all(is.na(roster$start_clock) == !on), all(is.na(roster$end_clock) == !on))
  clock_time <- function(date, hm) as.POSIXct(paste(date, hm), format = "%Y-%m-%d %H:%M", tz = tz)
  roster$start <- roster$end <- as.POSIXct(NA_real_, tz = tz, origin = "1970-01-01")
  roster$start[on] <- clock_time(roster$date[on], roster$start_clock[on])
  next_day <- roster$end_clock[on] <= roster$start_clock[on]
  roster$end[on] <- clock_time(roster$date[on] + next_day, roster$end_clock[on])
  stopifnot(all(as.numeric(difftime(roster$end[on], roster$start[on], units = "mins")) == 480))
  roster
}

summarise_light <- function(minutes, by) {
  groups <- split(minutes, minutes[by], drop = TRUE)
  out <- do.call(rbind, lapply(groups, function(g) {
    data.frame(g[1L, by, drop = FALSE], minutes = nrow(g), mean_edi = mean(g$edi),
               geo_edi = exp_zero_inflated(mean(log_zero_inflated(g$edi))),
               median_edi = median(g$edi), pct_250 = 100 * mean(g$edi >= 250),
               pct_zero = 100 * mean(g$edi == 0))
  }))
  rownames(out) <- NULL
  out[do.call(order, out[by]), , drop = FALSE]
}

group_summary <- function(participant) {
  groups <- split(participant, participant$shift, drop = TRUE)
  out <- do.call(rbind, lapply(groups, function(g) {
    data.frame(shift = g$shift[1L], n_people = nrow(g), minutes = sum(g$minutes),
               geo_edi = mean(g$geo_edi), geo_edi_q1 = unname(quantile(g$geo_edi, .25)),
               geo_edi_q3 = unname(quantile(g$geo_edi, .75)),
               mean_edi = median(g$mean_edi), mean_edi_q1 = unname(quantile(g$mean_edi, .25)),
               mean_edi_q3 = unname(quantile(g$mean_edi, .75)), median_edi = median(g$median_edi),
               pct_250 = median(g$pct_250), pct_zero = median(g$pct_zero))
  }))
  rownames(out) <- NULL
  out
}

# Pair a complete eight-hour duty with its next sixteen hours if all 960
# light readings are present and the roster assigns no work in that interval.
paired_off_duty_light <- function(shifts, records) {
  people <- split(records, records$participant)
  windows <- do.call(rbind, lapply(seq_len(nrow(shifts)), function(i) {
    duty <- shifts[i, ]
    sensor <- people[[duty$participant]]
    from <- duty$end
    until <- from + 16 * 3600
    during <- !is.na(sensor$shift_id) & sensor$shift_id == duty$shift_id
    after <- sensor$time >= from & sensor$time < until
    another_duty <- any(shifts$participant == duty$participant & shifts$start < until & shifts$end > from)
    off_observed <- sum(is.finite(sensor$edi[after]))
    eligible <- duty$complete && off_observed == 960L && !another_duty
    data.frame(duty[c("participant", "shift", "shift_id")], on_minutes = duty$minutes,
               off_minutes = off_observed, another_duty, eligible,
               on_log = if (eligible) mean(log_zero_inflated(sensor$edi[during])) else NA_real_,
               off_log = if (eligible) mean(log_zero_inflated(sensor$edi[after])) else NA_real_)
  }))
  matched <- windows[windows$eligible, ]
  groups <- split(matched, matched[c("participant", "shift")], drop = TRUE)
  # Equal-length periods make averaging their log means equivalent to pooling
  # that worker's eligible minutes within each shift type and duty status.
  personal <- do.call(rbind, lapply(groups, function(g) {
    data.frame(g[1, c("participant", "shift")], duties = nrow(g),
               on_geo_edi = exp_zero_inflated(mean(g$on_log)),
               off_geo_edi = exp_zero_inflated(mean(g$off_log)))
  }))
  # Invert the transform before dividing lux summaries. Workers with zero
  # off-duty exposure have no defined ratio and retain their absolute values.
  personal$ratio_on_off <- with(personal, ifelse(off_geo_edi > 0, on_geo_edi / off_geo_edi, NA_real_))
  group <- do.call(rbind, lapply(split(personal, personal$shift, drop = TRUE), function(g) {
    data.frame(shift = g$shift[1L], n_people = nrow(g), duties = sum(g$duties),
               on_geo_edi = mean(g$on_geo_edi), off_geo_edi = mean(g$off_geo_edi),
               n_ratios = sum(!is.na(g$ratio_on_off)),
               median_ratio_on_off = median(g$ratio_on_off, na.rm = TRUE))
  }))
  list(windows = windows, participant = personal, group = group)
}

# Bound each run at the duty edges. Consecutive threshold minutes within a
# complete duty form one bout, including one-minute bouts and bright edges.
bright_bouts <- function(full) {
  duties <- do.call(rbind, lapply(split(full, full$shift_id), function(g) {
    g <- g[order(g$time), ]
    runs <- rle(g$edi >= 250)
    lengths <- runs$lengths[runs$values]
    data.frame(g[1L, c("participant", "shift", "shift_id")],
               n_bouts = length(lengths), bright_minutes = sum(lengths))
  }))
  groups <- split(duties, duties[c("participant", "shift")], drop = TRUE)
  personal <- do.call(rbind, lapply(groups, function(g) {
    n <- sum(g$n_bouts)
    data.frame(g[1L, c("participant", "shift")], duties = nrow(g), n_bouts = n,
               bouts_per_duty = mean(g$n_bouts),
               minutes_per_bout = if (n > 0) sum(g$bright_minutes) / n else NA_real_)
  }))
  group <- do.call(rbind, lapply(split(personal, personal$shift, drop = TRUE), function(g) {
    data.frame(shift = g$shift[1L], n_people = nrow(g), duties = sum(g$duties),
               n_bouts = sum(g$n_bouts), n_with_bouts = sum(g$n_bouts > 0),
               bouts_per_duty = median(g$bouts_per_duty),
               minutes_per_bout = median(g$minutes_per_bout, na.rm = TRUE))
  }))
  list(duties = duties, participant = personal, group = group)
}

coverage_intervals <- function(minute, status, participant) {
  runs <- rle(status)
  end <- cumsum(runs$lengths)
  first <- end - runs$lengths + 1L
  as_clock <- function(m) as.POSIXct(m * 60, origin = "1970-01-01", tz = "Europe/Berlin")
  data.frame(participant, status = runs$values, start = as_clock(minute[first]),
             end = as_clock(minute[end] + 1L), minutes = runs$lengths)
}

# Window and source limits are half-open minute intervals relative to day 1.
# Full exports were continuous at one-minute resolution. Source bounds are
# clipped to the interval needed for the study window and rostered duties.
recording_coverage <- function(windows, shifts, records, anchor) {
  week <- missing <- duty_audit <- vector("list", nrow(windows))
  origin <- as.numeric(anchor) / 60
  for (j in seq_len(nrow(windows))) {
    w <- windows[j, ]
    person <- w$participant
    retained <- as.numeric(records$time[records$participant == person]) / 60 - origin
    in_window <- function(m) m >= w$window_start_minute & m < w$window_end_minute
    in_source <- function(m) m >= w$source_start_minute & m < w$source_end_minute
    minutes <- seq_len(7L * 1440L) - 1L
    stopifnot(identical(sort(retained), as.numeric(minutes[in_window(minutes) & in_source(minutes)])))
    status <- ifelse(!in_window(minutes), "Outside study window",
                     ifelse(minutes %in% retained, "Recorded", "Absent from export"))
    week[[j]] <- coverage_intervals(origin + minutes, status, person)

    duties <- shifts[shifts$participant == person, ]
    parts <- counts <- vector("list", nrow(duties))
    for (i in seq_len(nrow(duties))) {
      sh <- duties[i, ]
      m <- seq.int(as.numeric(sh$start) / 60, as.numeric(sh$end) / 60 - 1L) - origin
      status <- ifelse(m %in% retained, "Recorded",
                       ifelse(in_source(m), "Outside study window", "Absent from export"))
      runs <- coverage_intervals(origin + m, status, person)
      runs$shift_id <- sh$shift_id
      runs$shift <- sh$shift
      parts[[i]] <- runs[runs$status != "Recorded", ]
      counts[[i]] <- data.frame(sh[c("participant", "shift", "shift_id")], scheduled_minutes = length(m),
                                recorded_minutes = sum(status == "Recorded"),
                                trimmed_minutes = sum(status == "Outside study window"),
                                absent_minutes = sum(status == "Absent from export"))
    }
    missing[[j]] <- do.call(rbind, parts)
    duty_audit[[j]] <- do.call(rbind, counts)
  }
  list(coverage_runs = do.call(rbind, week), missing = do.call(rbind, missing),
       duty_coverage = do.call(rbind, duty_audit))
}

# Person-by-shift offset geometric means are the observations. Condition on the shift categories
# actually observed for each worker. Reference: Skillings & Mack (1981),
# doi:10.1080/00401706.1981.10486261 (incomplete-block rank statistic).
shift_comparisons <- function(participant) {
  shifts <- levels(droplevels(participant$shift))
  stopifnot(length(shifts) == 3L, !anyDuplicated(participant[c("participant", "shift")]))
  blocks <- split(participant, participant$participant)
  covariance <- matrix(0, 3L, 3L)
  observed <- numeric(3L)
  reference <- matrix(0, nrow = 1L, ncol = 3L)
  for (block in blocks) {
    k <- nrow(block)
    if (k < 2L) next
    labels <- match(block$shift, shifts)
    scores <- sqrt(12 / (k + 1)) * (rank(block$geo_edi) - (k + 1) / 2)
    observed[labels] <- observed[labels] + scores
    # Under permutation each rank has the same marginal variance, and the
    # block scores sum to zero. This also handles averaged ranks at ties.
    variance <- mean(scores^2)
    cov_block <- matrix(-variance / (k - 1), k, k)
    diag(cov_block) <- variance
    covariance[labels, labels] <- covariance[labels, labels] + cov_block
    orders <- if (k == 2L) rbind(c(1, 2), c(2, 1)) else
      rbind(c(1, 2, 3), c(1, 3, 2), c(2, 1, 3), c(2, 3, 1), c(3, 1, 2), c(3, 2, 1))
    reference <- do.call(rbind, lapply(seq_len(nrow(orders)), function(i) {
      delta <- numeric(3L)
      delta[labels] <- scores[orders[i, ]]
      sweep(reference, 2L, delta, "+")
    }))
  }
  # With three connected types the first two scores determine the third.
  covariance <- covariance[1:2, 1:2]
  stat <- drop(crossprod(observed[1:2], solve(covariance, observed[1:2])))
  reference <- reference[, 1:2, drop = FALSE]
  distribution <- rowSums((reference %*% solve(covariance)) * reference)
  extreme <- sum(distribution >= stat - 1e-10)
  omnibus <- data.frame(statistic = stat, participants = length(blocks),
                        permutations = length(distribution), extreme = extreme,
                        p = extreme / length(distribution))
  pairwise <- do.call(rbind, combn(shifts, 2L, function(pair) {
    a <- subset(participant, shift == pair[1], c(participant, geo_edi))
    b <- subset(participant, shift == pair[2], c(participant, geo_edi))
    pairs <- merge(a, b, by = "participant", suffixes = c("_first", "_second"))
    difference <- with(pairs, geo_edi_first - geo_edi_second)
    signs <- difference[difference != 0]
    data.frame(first = pair[1], second = pair[2], n = length(difference),
               n_positive = sum(difference > 0), n_tied = sum(difference == 0),
               median_difference = median(difference),
               min_difference = min(difference), max_difference = max(difference),
               p = if (length(signs)) binom.test(sum(signs > 0), length(signs))$p.value else 1)
  }, simplify = FALSE))
  pairwise$p_holm <- p.adjust(pairwise$p, method = "holm")
  list(omnibus = omnibus, pairwise = pairwise)
}

analyse_light <- function(root = ".") {
  tz <- "Europe/Berlin"
  anchor <- as.POSIXct("2000-01-03 00:00:00", tz = tz)
  data_dir <- file.path(root, "data")
  roster <- read_study_roster(file.path(data_dir, "roster.csv"), anchor, tz)
  windows <- read.csv(file.path(data_dir, "recording-windows.csv"))
  stopifnot(!anyDuplicated(windows$participant), !anyNA(windows),
            setequal(windows$participant, roster$participant))
  windows$start <- anchor + windows$window_start_minute * 60
  windows$end <- anchor + windows$window_end_minute * 60
  shifts <- droplevels(roster[roster$code != "F", ])
  shifts$shift_id <- seq_len(nrow(shifts))

  records <- read.csv(file.path(data_dir, "measurements.csv.gz"),
                      colClasses = c("character", "integer", "integer", "numeric", "numeric"))
  stopifnot(setequal(records$participant, roster$participant), all(records$day %in% 1:7),
            all(records$minute %in% 0:1439), !anyDuplicated(records[c("participant", "day", "minute")]),
            all(is.na(records$edi) | (is.finite(records$edi) & records$edi >= 0)),
            all(is.na(records$pim) | (is.finite(records$pim) & records$pim >= 0)))
  records$time <- anchor + 60 * ((records$day - 1L) * 1440L + records$minute)
  all_minutes <- records[c("participant", "time", "edi", "pim")]
  all_minutes$shift_id <- NA_integer_
  for (i in seq_len(nrow(shifts))) {
    sh <- shifts[i, ]
    selected <- all_minutes$participant == sh$participant & all_minutes$time >= sh$start &
                all_minutes$time < sh$end
    stopifnot(!anyDuplicated(all_minutes$time[selected]), all(is.na(all_minutes$shift_id[selected])))
    all_minutes$shift_id[selected] <- sh$shift_id
  }
  all_minutes$shift <- shifts$shift[match(all_minutes$shift_id, shifts$shift_id)]
  minutes <- all_minutes[!is.na(all_minutes$shift_id) & !is.na(all_minutes$edi), ]
  elapsed <- as.numeric(difftime(minutes$time, shifts$start[minutes$shift_id], units = "mins"))
  minutes$bin30 <- as.integer(elapsed %/% 30) + 1L
  shifts$minutes <- tabulate(minutes$shift_id, nbins = nrow(shifts))
  shifts$complete <- shifts$minutes == 480L
  full <- minutes[shifts$complete[minutes$shift_id], ]
  participant <- summarise_light(full, c("participant", "shift"))
  all_available <- summarise_light(minutes, c("participant", "shift"))
  disputed <- shifts$shift_id[shifts$disputed_start]
  uncontested <- summarise_light(full[!full$shift_id %in% disputed, ], c("participant", "shift"))
  coverage <- data.frame(participant = windows$participant, id_agrees = !windows$linkage_uncertain)
  concordant <- participant$participant %in% coverage$participant[coverage$id_agrees]
  available_types <- table(participant$participant)
  # Illustrate all three complete duty types and the return to a late duty
  # directly after a night shift. The released label breaks any roster ties.
  night_to_late <- vapply(split(roster$shift, roster$participant), function(shifts) {
    any(head(shifts, -1L) == "Night" & tail(shifts, -1L) == "Late")
  }, logical(1))
  candidates <- intersect(names(available_types)[available_types == nlevels(shifts$shift)],
                          names(night_to_late)[night_to_late])
  stopifnot(length(candidates) > 0L)
  example <- min(candidates)
  c(list(windows = windows, roster = roster, shifts = shifts, example_participant = example,
         coverage = coverage, minutes = all_minutes,
         participant = participant, group = group_summary(participant),
         bins30 = summarise_light(full, c("participant", "shift", "bin30")),
         on_off = paired_off_duty_light(shifts, all_minutes), bouts = bright_bouts(full),
         tests = shift_comparisons(participant), sensitivity = group_summary(all_available),
         sensitivity_without_disputed_early = group_summary(uncontested),
         sensitivity_concordant_ids = group_summary(participant[concordant, ])),
    recording_coverage(windows, shifts, all_minutes, anchor))
}
