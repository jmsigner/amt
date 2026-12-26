library(amt)
library(dplyr)

dat <- tibble(x = 1:6, y = 1:6, id = rep(1:2, each = 3),
              time = as.POSIXct("2021-05-01", tz = "UTC") + 1:6)
trk <- make_track(dat, x, y, time, id = id, crs = 32632)
stp <- steps(trk, keep_cols = "start")

# Counts are summaries. They no longer contain the track or step coordinates.
for (x in list(trk, stp)) {
  totals <- count(x, id)
  expect_equal(totals, summarise(group_by(x, id), n = n()))
  expect_false(inherits(totals, "track_xy"))
  expect_false(inherits(totals, "steps_xy"))
  expect_true(is.null(attr(totals, "crs_")))

  grouped <- group_by(x, id)
  weighted <- count(grouped, wt = id, name = "total", sort = TRUE)
  expect_equal(group_vars(weighted), "id")
  expect_equal(weighted$total, sort(totals$n * totals$id, decreasing = TRUE))
}
