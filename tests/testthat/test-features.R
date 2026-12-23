hours <- function(default, ...) {
  values <- rep(default, 24)
  at <- c(...)
  values[as.integer(names(at)) + 1] <- at
  values
}

line <- function(...) sf::st_linestring(rbind(...))

# one mile of road along the equator: half in zone A, half in zone B
mile <- 1609.344 / 111319.49
road <- function() {
  exposure(sf::st_sf(aadt = 1000, length_miles = 1, road_class = "interstate", geometry = sf::st_sfc(line(c(0, 0.001), c(mile, 0.001)), crs = 4326)))
}
box <- function(west, east) sf::st_polygon(list(rbind(c(west, -1), c(east, -1), c(east, 1), c(west, 1), c(west, -1))))
zones <- function() sf::st_sf(zone = c("A", "B"), geometry = sf::st_sfc(box(-1, mile / 2), box(mile / 2, 1), crs = 4326))

test_that("exposure is volume times length and rejects bad input", {
  expect_equal(exposure(data.frame(aadt = 20000, length_miles = 0.5))$vmt_per_day, 10000)
  expect_error(exposure(data.frame(aadt = 1)), "length_miles")
  expect_error(exposure(data.frame(aadt = -1, length_miles = 1)), "negative")
})

test_that("night share is weighted by vehicles", {
  x <- data.frame(id = 1)
  x$volume_by_hour <- list(hours(0, "12" = 90, "23" = 10))
  expect_equal(hourly_features(x)$night_share, 0.1)
})

test_that("speed features skip hours without a speed", {
  x <- data.frame(speed_limit_mph = 65)
  x$volume_by_hour <- list(hours(0, "3" = 10, "8" = 60, "12" = 30))
  x$median_mph_by_hour <- list(hours(NA, "3" = 60, "8" = 20)) # noon has vehicles but no speed
  x$p85_mph_by_hour <- list(hours(NA, "3" = 70, "8" = 30))
  out <- hourly_features(x)
  expect_equal(out$free_flow_mph, 60)
  expect_equal(out$jam_share, 60 / 70)
  expect_equal(out$over_limit_share, 10 / 70)
  expect_equal(out$speed_coverage, 0.7)
})

test_that("a road without speeds gets NA and a wrong number of hours is an error", {
  x <- data.frame(id = 1)
  x$volume_by_hour <- list(rep(1, 24))
  x$median_mph_by_hour <- list(NA)
  expect_true(is.na(hourly_features(x)$jam_share))
  x$volume_by_hour <- list(rep(1, 23))
  expect_error(hourly_features(x), "24 values")
})

test_that("a segment is split over the zones it crosses", {
  out <- to_zones(road(), zones(), "zone")
  expect_equal(out$zone, c("A", "B"))
  expect_equal(out$vmt_per_day, c(500, 500))
  expect_equal(out$freeway_vmt_share, c(1, 1))
})

test_that("H3 cells keep the total exposure", {
  expect_equal(sum(to_h3(road(), 9)$vmt_per_day), 1000)
})

test_that("points along bent and multi-part lines are in the right place", {
  bent <- sf::st_sfc(line(c(0, 0), c(3, 0), c(3, 1)), line(c(10, 0), c(10, 2)))
  expect_equal(unname(points_along(bent, c(1, 1, 2), c(0.5, 0.875, 0.25))), rbind(c(2, 0), c(3, 0.5), c(10, 0.5)))
  parts <- sf::st_sfc(sf::st_multilinestring(list(rbind(c(0, 0), c(1, 0)), rbind(c(5, 5), c(5, 6)))))
  expect_equal(unname(points_along(parts, c(1, 1), c(0.25, 0.75))), rbind(c(0.5, 0), c(5, 5.5)))
})

test_that("credibility pulls thin territories to the overall rate", {
  t <- data.frame(zone = c("A", "B", "C", "D"), vmt_per_day = c(5e6, 5e6, 5e6, 1e4))
  out <- crash_rates(t, c(A = 10, B = 100, C = 40, D = 1), "zone", years = 1)
  overall <- 151 / (sum(t$vmt_per_day) * 365.25 / 1e8)
  expect_lt(out$credibility[4], 0.1)
  expect_gt(out$credibility[1], 0.8)
  expect_lt(abs(out$rate_weighted[4] - overall), abs(out$rate_raw[4] - overall) / 5)
})

test_that("equal territories get zero credibility and zero exposure is an error", {
  t <- data.frame(zone = c("A", "B"), vmt_per_day = c(1e6, 1e6))
  expect_equal(crash_rates(t, c(A = 5, B = 5), "zone", 1)$credibility, c(0, 0))
  t$vmt_per_day[1] <- 0
  expect_error(crash_rates(t, c(A = 5), "zone", 1), "above zero")
})

test_that("crashes without a position are left out", {
  crashes <- sf::st_sf(geometry = sf::st_sfc(sf::st_point(c(0, 0)), sf::st_point(), crs = 4326))
  expect_equal(count_crashes(crashes, zones(), "zone"), c(A = 1L))
})
