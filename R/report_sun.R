# The authors specified Munich as the solar reference. The TUM main campus
# represents the city. All workers share the same illustrative autumn week,
# with its midpoint on 5 October; no personal recording dates enter this calculation.
# TUM, Bauten Stammgelände, Arcisstraße 21: 48°08'56.4"N, 11°34'11.6"E.
# https://webarchiv.typo3.tum.de/static/AR/fak-ar/fileadmin/w00bfl/www/02_Aktuell/04_Publikationen/01_Buecher/TUM_Bauten_Kunst_Beispielseiten.compressed.pdf#page=36
munich_sun_reference <- local({
  latitude <- 48 + 8/60 + 56.4/3600
  longitude <- 11 + 34/60 + 11.6/3600
  tz <- "Europe/Berlin"
  reference_date <- as.Date("2025-10-05") + (-3:3)
  clock <- function(day, hour) as.POSIXct(paste(day, hour), format = "%Y-%m-%d %H:%M", tz = tz)
  start <- as.numeric(clock(reference_date, "00:00"))
  noon <- as.numeric(clock(reference_date, "12:00"))
  end <- as.numeric(clock(reference_date + 1, "00:00"))
  rad <- pi / 180

  # USNO solar coordinates and equation of time; standard geometric altitude
  # of the solar centre at upper-limb sunrise/sunset is −50 arcminutes.
  # https://aa.usno.navy.mil/faq/sun_approx
  # https://aa.usno.navy.mil/faq/RST_defs
  horizon <- function(seconds) {
    d <- seconds / 86400 + 2440587.5 - 2451545.0
    anomaly <- ((357.529 + 0.98560028 * d) %% 360) * rad
    mean_lon <- (280.459 + 0.98564736 * d) %% 360
    ecliptic <- (mean_lon + 1.915 * sin(anomaly) + 0.020 * sin(2 * anomaly)) * rad
    obliquity <- (23.439 - 0.00000036 * d) * rad
    right_ascension <- atan2(cos(obliquity) * sin(ecliptic), cos(ecliptic)) / rad
    declination <- asin(sin(obliquity) * sin(ecliptic))
    equation_deg <- (mean_lon - right_ascension + 180) %% 360 - 180
    hour_angle <- ((seconds %% 86400) / 240 + longitude + equation_deg - 180) * rad
    sin(latitude * rad) * sin(declination) + cos(latitude * rad) * cos(declination) * cos(hour_angle) -
      sin((-50 / 60) * rad)
  }
  crossing <- function(a, b) {
    seconds <- vapply(seq_along(a), function(i) {
      stats::uniroot(horizon, c(a[i], b[i]), tol = 0.01)$root
    }, numeric(1L))
    as.POSIXct(seconds, origin = "1970-01-01", tz = tz)
  }
  rise <- crossing(start, noon)
  set <- crossing(noon, end)
  minute <- function(t) as.integer(round((as.numeric(t) - start) / 60))
  data.frame(day = seq_along(reference_date), reference_date, sunrise = rise, sunset = set,
             sunrise_minute = minute(rise), sunset_minute = minute(set))
})
