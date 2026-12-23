#' Time of the day when a fix was taken
#'
#' A convenience wrapper around `suncalc::getSunlightTimes` to annotate if a fix was taken during day or night (optionally also include dawn and dusk).
#'
#' @param x `[track_xyt,steps_xyt]`\cr A track or steps.
#' @param include.crepuscule `[logical(1)=TRUE]`\cr Should dawn and dusk be included.
#' @param where `[character(1)="end"]{"start", "end", "both"}` For `steps`, should the start, end or both time points be used?
#' @template dots_none
#' @return A `tibble` with an additional column `tod_` that contains the time of the day for each relocation.
#' @name time_of_day
#' @export
#' @examples
#' data(deer)
#' deer |> time_of_day()
#' deer |> steps_by_burst() |> time_of_day()
#' deer |> steps_by_burst() |> time_of_day(where = "start")
#' deer |> steps_by_burst() |> time_of_day(where = "end")
#' deer |> steps_by_burst() |> time_of_day(where = "both")
#'


time_of_day <- function(x, ...) {
  UseMethod("time_of_day", x)
}

#' @export
#' @rdname time_of_day
time_of_day.track_xyt <- function(x, include.crepuscule = FALSE, ...) {
  validate_coords(x)
  x["tod_"] <- time_of_day_base(x, x[["t_"]], include.crepuscule = include.crepuscule, ...)
  x
}

#' @export
#' @rdname time_of_day
time_of_day.steps_xyt <- function(x, include.crepuscule = FALSE, where = "end", ...) {
  validate_coords(x)
  if (where == "both") {
    x["tod_start_"] <- time_of_day_base(x, x[["t1_"]], include.crepuscule = include.crepuscule, end = FALSE, ...)
    x["tod_end_"] <- time_of_day_base(x, x[["t2_"]], include.crepuscule = include.crepuscule, end = TRUE, ...)

  } else {
    if (where == "end") {
      x["tod_end_"] <- time_of_day_base(
        x, x[["t2_"]], include.crepuscule = include.crepuscule, end = TRUE, ...)
    } else if (where == "start") {
      x["tod_start_"] <- time_of_day_base(
        x, x[["t1_"]], include.crepuscule = include.crepuscule, end = FALSE, ...)
    }
  }
  x
}

time_of_day_base <- function(x, t, include.crepuscule, end = TRUE) {

  if (!requireNamespace("suncalc", quietly = TRUE)) {
    stop("Please install package `suncalc` first.")
  }

  if (!suppressWarnings(has_crs(x))) {
    stop("No CRS found.")
  }

  levels <- if (include.crepuscule) {
    c("day", "dusk", "night", "dawn")
  } else {
    c("day", "night")
  }

  n <- length(t)
  if (n == 0L) {
    return(factor(character(0), levels = levels))
  }

  t_posix <- as.POSIXct(t)
  pts <- sf::st_transform(as_sf(x, end = end), 4326)
  coords <- sf::st_coordinates(pts)
  lon <- coords[, 1]
  lat <- coords[, 2]

  # Evaluate sunlight times in each point's approximate solar-hour timezone
  # (Etc/GMT) so sunrise and sunset stay on the same calendar day even when t
  # is stored in UTC or another non-local timezone.
  solar_tz <- solar_timezone(lon)
  keep <- if (include.crepuscule) {
    c("dawn", "sunrise", "sunset", "dusk")
  } else {
    c("sunrise", "sunset")
  }

  t_num <- as.numeric(t_posix)
  sunrise <- rep(NA_real_, n)
  sunset <- rep(NA_real_, n)
  dawn <- rep(NA_real_, n)
  dusk <- rep(NA_real_, n)

  for (z in unique(solar_tz[!is.na(solar_tz)])) {
    idx <- which(solar_tz == z)
    pts_z <- data.frame(
      lon = lon[idx],
      lat = lat[idx],
      date = as.Date(t_posix[idx], tz = z)
    )
    sun_z <- suncalc::getSunlightTimes(data = pts_z, keep = keep, tz = z)
    sunrise[idx] <- as.numeric(sun_z$sunrise)
    sunset[idx] <- as.numeric(sun_z$sunset)
    if (include.crepuscule) {
      dawn[idx] <- as.numeric(sun_z$dawn)
      dusk[idx] <- as.numeric(sun_z$dusk)
    }
  }

  in_day <- within_sun_interval(t_num, sunrise, sunset)
  tod_ <- c("night", "day")[in_day + 1L]

  if (include.crepuscule) {
    in_dawn <- within_sun_interval(t_num, dawn, sunrise)
    in_dusk <- within_sun_interval(t_num, sunset, dusk)
    tod_[!is.na(in_dawn) & in_dawn] <- "dawn"
    tod_[!is.na(in_dusk) & in_dusk] <- "dusk"
  }

  factor(tod_, levels = levels)
}

solar_timezone <- function(lon) {
  lon_wrapped <- ((lon + 180) %% 360) - 180
  offset_h <- round(lon_wrapped / 15)
  # POSIX Etc/GMT signs are inverted relative to UTC offsets (UTC-7 is Etc/GMT+7).
  ifelse(
    offset_h == 0,
    "UTC",
    ifelse(offset_h > 0, paste0("Etc/GMT-", offset_h), paste0("Etc/GMT+", abs(offset_h)))
  )
}

within_sun_interval <- function(t, start, end) {
  res <- rep(NA, length(t))
  ok <- !is.na(t) & !is.na(start) & !is.na(end)
  fwd <- ok & start <= end
  rev <- ok & start > end
  res[fwd] <- t[fwd] >= start[fwd] & t[fwd] <= end[fwd]
  res[rev] <- t[rev] >= start[rev] | t[rev] <= end[rev]
  res
}
