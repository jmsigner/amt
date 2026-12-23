library(amt)

if (requireNamespace("suncalc", quietly = TRUE)) {
  # Issue #145: Denver (America/Denver) night vs day
  t_denver <- as.POSIXct(
    c("2026-05-10 02:00", "2026-05-10 05:35", "2026-05-10 12:00", "2026-05-10 20:15", "2026-05-10 22:00"),
    tz = "America/Denver"
  )
  trk_denver <- make_track(
    data.frame(x = -104.93, y = 39.485, t = t_denver),
    x, y, t, crs = 4326
  )

  expect_equal(
    as.character(time_of_day(trk_denver)$tod_),
    c("night", "night", "day", "night", "night")
  )
  expect_equal(
    as.character(time_of_day(trk_denver, include.crepuscule = TRUE)$tod_),
    c("night", "dawn", "day", "dusk", "night")
  )

  # Same instants stored in UTC or another non-local timezone must match local tz
  trk_utc <- make_track(
    data.frame(x = -104.93, y = 39.485, t = lubridate::with_tz(t_denver, "UTC")),
    x, y, t, crs = 4326
  )
  trk_berlin <- make_track(
    data.frame(x = -104.93, y = 39.485, t = lubridate::with_tz(t_denver, "Europe/Berlin")),
    x, y, t, crs = 4326
  )
  expect_equal(
    time_of_day(trk_utc, include.crepuscule = TRUE)$tod_,
    time_of_day(trk_denver, include.crepuscule = TRUE)$tod_
  )
  expect_equal(
    time_of_day(trk_berlin, include.crepuscule = TRUE)$tod_,
    time_of_day(trk_denver, include.crepuscule = TRUE)$tod_
  )

  # Eastern hemisphere (Tokyo, Asia/Tokyo and UTC)
  t_tokyo <- as.POSIXct(c("2026-05-10 02:00", "2026-05-10 12:00"), tz = "Asia/Tokyo")
  trk_tokyo <- make_track(data.frame(x = 139.69, y = 35.69, t = t_tokyo), x, y, t, crs = 4326)
  trk_tokyo_utc <- make_track(
    data.frame(x = 139.69, y = 35.69, t = lubridate::with_tz(t_tokyo, "UTC")),
    x, y, t, crs = 4326
  )
  expect_equal(as.character(time_of_day(trk_tokyo)$tod_), c("night", "day"))
  expect_equal(time_of_day(trk_tokyo_utc)$tod_, time_of_day(trk_tokyo)$tod_)

  # Sunset near UTC midnight (New Brunswick on 2026-06-01, UTC-3 ADT)
  t_nb <- as.POSIXct(c("2026-06-01 02:00", "2026-06-01 12:00"), tz = "America/Moncton")
  trk_nb <- make_track(
    data.frame(x = -65, y = 45, t = lubridate::with_tz(t_nb, "UTC")),
    x, y, t, crs = 4326
  )
  expect_equal(as.character(time_of_day(trk_nb)$tod_), c("night", "day"))

  # Multi-longitude track and steps_xyt methods (timestamps in ascending order for make_track)
  trk_multi <- make_track(
    data.frame(
      x = c(139.69, -104.93, -104.93),
      y = c(35.69, 39.485, 39.485),
      t = as.POSIXct(c("2026-05-10 03:00", "2026-05-10 08:00", "2026-05-10 18:00"), tz = "UTC")
    ),
    x, y, t, crs = 4326
  )
  expect_equal(as.character(time_of_day(trk_multi)$tod_), c("day", "night", "day"))

  stp <- steps(trk_denver)
  stp_both <- time_of_day(stp, where = "both")
  expect_equal(as.character(stp_both$tod_start_), c("night", "night", "day", "night"))
  expect_equal(as.character(stp_both$tod_end_), c("night", "day", "night", "night"))
}
