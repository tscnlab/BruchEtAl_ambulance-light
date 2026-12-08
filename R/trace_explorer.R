# Pack native one-minute measurements only for the HTML companion. Missing clock
# minutes remain null so the viewer can distinguish gaps from recorded zeros.
trace_explorer_data <- function(light, rest) {
  tz <- "Europe/Berlin"
  roster <- light$roster
  roster <- roster[order(roster$participant != light$example_participant, roster$participant, roster$day), ]
  minutes <- light$minutes
  day_id <- paste(minutes$participant, format(minutes$time, "%Y-%m-%d", tz = tz))
  groups <- split(minutes, day_id)
  epochs <- rest$epochs
  epoch_day <- paste(epochs$participant, format(epochs$time, "%Y-%m-%d", tz = tz))
  epochs_by_day <- split(epochs, epoch_day)
  days <- lapply(seq_len(nrow(roster)), function(i) {
    day <- roster[i, ]
    solar <- munich_sun_reference[match(day$day, munich_sun_reference$day), ]
    key <- paste(day$participant, day$date)
    records <- groups[[key]]
    scored <- epochs_by_day[[key]]
    midnight <- as.POSIXct(paste(day$date, "00:00:00"), tz = tz)
    elapsed <- function(t) as.numeric(difftime(t, midnight, units = "mins"))
    index <- floor(elapsed(records$time)) + 1L
    stopifnot(!anyDuplicated(index), all(index >= 1L & index <= 1440L))
    edi <- pim <- rep(NA_real_, 1440L)
    edi[index] <- records$edi
    pim[index] <- records$pim
    duties <- light$shifts
    duty <- duties[duties$participant == day$participant & duties$start < midnight + 86400 &
                     duties$end > midnight, ]
    intervals <- data.frame(shift = as.character(duty$shift),
                            start = pmax(0, elapsed(duty$start)),
                            end = pmin(1440, elapsed(duty$end)))
    rest_flag <- rep(NA_integer_, 144L)
    rest_flag[as.integer(elapsed(scored$time) / 10) + 1L] <- as.integer(scored$rest)
    coverage <- light$coverage_runs
    coverage <- coverage[coverage$participant == day$participant & coverage$status != "Recorded" &
                           coverage$start < midnight + 86400 & coverage$end > midnight, ]
    gaps <- data.frame(status = coverage$status, start = pmax(0, elapsed(coverage$start)),
                       end = pmin(1440, elapsed(coverage$end)))
    list(person = as.character(day$participant), day = day$day, shift = as.character(day$shift), intervals = intervals,
         sunrise = solar$sunrise_minute, sunset = solar$sunset_minute, gaps = gaps,
         edi = edi, pim = pim, rest = rest_flag)
  })
  jsonlite::toJSON(days, auto_unbox = TRUE, digits = NA, na = "null")
}

trace_explorer_html <- function(light, rest) {
  controls <- readLines("format/trace-explorer.html", encoding = "UTF-8", warn = FALSE)
  paste(c('<script type="application/json" id="trace-data">',
          trace_explorer_data(light, rest), '</script>', controls), collapse = "\n")
}
