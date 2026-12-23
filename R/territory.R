# The point at each fraction (0 to 1) along each line, in the plane of the coordinates.
points_along <- function(lines, row, fraction) {
  xy <- sf::st_coordinates(lines)
  line <- xy[, ncol(xy)]
  part <- if (ncol(xy) > 3) xy[, "L1"] else rep(1, nrow(xy))
  n <- nrow(xy)
  # step from each vertex to the next one, zero across the gap between two lines or parts
  same <- c(line[-1] == line[-n] & part[-1] == part[-n], FALSE)
  dx <- c(diff(xy[, 1]), 0) * same
  dy <- c(diff(xy[, 2]), 0) * same
  step <- sqrt(dx^2 + dy^2)
  before <- c(0, cumsum(step)[-n])
  first <- match(seq_along(lines), line)
  start <- before[first]
  total <- as.numeric(rowsum(step, line, reorder = TRUE))
  at <- start[row] + fraction * total[row]
  i <- pmax(findInterval(at, before), first[row])
  t <- ifelse(step[i] > 0, (at - before[i]) / step[i], 0)
  cbind(x = xy[i, 1] + t * dx[i], y = xy[i, 2] + t * dy[i])
}

# Cut each segment into equal pieces of at most step_miles and keep the midpoint of each piece.
# A long segment then counts in every territory it crosses, in proportion to its length there.
pieces <- function(segments, step_miles) {
  need_columns(segments, c("vmt_per_day", "length_miles"))
  if (!inherits(segments, "sf")) stop("segments must be an sf object with lines", call. = FALSE)
  n <- pmax(ceiling(segments$length_miles / step_miles), 1)
  row <- rep(seq_len(nrow(segments)), n)
  k <- sequence(n) - 1
  points <- points_along(sf::st_geometry(segments), row, (k + 0.5) / n[row])
  keep <- intersect(c("vmt_per_day", "length_miles", "road_class", SHARES), names(segments))
  part <- sf::st_drop_geometry(segments)[row, keep, drop = FALSE]
  part$vmt_per_day <- part$vmt_per_day / n[row]
  part$length_miles <- part$length_miles / n[row]
  list(data = part, points = points)
}

aggregate_pieces <- function(part, id, key) {
  groups <- sort(unique(id), method = "radix")
  total <- function(x) as.numeric(rowsum(x, factor(id, levels = groups), reorder = TRUE))
  out <- data.frame(groups, stringsAsFactors = FALSE)
  names(out) <- key
  out$road_miles <- total(part$length_miles)
  out$vmt_per_day <- total(part$vmt_per_day)
  out$vmt_per_road_mile <- out$vmt_per_day / out$road_miles
  if ("road_class" %in% names(part)) {
    out$freeway_vmt_share <- total(part$vmt_per_day * (part$road_class %in% FREEWAY_CLASSES)) / out$vmt_per_day
  }
  for (column in intersect(SHARES, names(part))) {
    known <- !is.na(part[[column]])
    weight <- total(part$vmt_per_day * known)
    out[[column]] <- ifelse(weight > 0, total(ifelse(known, part[[column]], 0) * part$vmt_per_day) / weight, NA_real_)
  }
  out
}

cells <- function(xy, resolution) {
  h3r::latLngToCell(lat = xy[, 2], lng = xy[, 1], resolution = rep(as.integer(resolution), nrow(xy)))
}

# Zone of each point, tested in the plane of the zone coordinates. Returns point and zone row numbers.
in_zone <- function(points, zones) {
  points <- sf::st_set_crs(sf::st_transform(points, sf::st_crs(zones)), NA)
  hits <- sf::st_within(points, sf::st_set_crs(sf::st_geometry(zones), NA))
  list(point = rep(seq_along(hits), lengths(hits)), zone = unlist(hits))
}

#' Roll road segments up to territories
#'
#' `to_h3()` gives one row per H3 cell. Resolution 7 is about 2 square miles,
#' resolution 8 about 0.3. `to_zones()` gives one row per polygon, for example
#' ZIP Code Tabulation Areas. Each segment is cut into short pieces first, so a
#' long road counts in every territory it crosses.
#'
#' @param segments An `sf` object with lines and the columns `vmt_per_day` (see
#'   [exposure()]) and `length_miles`. `road_class` and the shares from
#'   [hourly_features()] are used when present.
#' @param resolution H3 resolution.
#' @param step_miles Longest piece a segment is cut into.
#' @param zones An `sf` object with polygons that do not overlap.
#' @param key Name of the id column in `zones`.
#' @return A data frame with `road_miles`, `vmt_per_day`, `vmt_per_road_mile`,
#'   `freeway_vmt_share` and the hourly shares, weighted by vehicle-miles.
#' @examples
#' road <- sf::st_sf(
#'   aadt = 10000, length_miles = 5.8, road_class = "interstate",
#'   geometry = sf::st_sfc(sf::st_linestring(rbind(c(-118.3, 34), c(-118.2, 34))), crs = 4326)
#' )
#' to_h3(exposure(road), resolution = 7)
#' @export
to_h3 <- function(segments, resolution = 7, step_miles = 0.05) {
  part <- pieces(sf::st_transform(segments, 4326), step_miles)
  aggregate_pieces(part$data, cells(part$points, resolution), "h3")
}

#' @rdname to_h3
#' @export
to_zones <- function(segments, zones, key, step_miles = 0.05) {
  need_columns(zones, key)
  part <- pieces(segments, step_miles)
  points <- sf::st_as_sf(as.data.frame(part$points), coords = c("x", "y"), crs = sf::st_crs(segments))
  hit <- in_zone(sf::st_geometry(points), zones)
  aggregate_pieces(part$data[hit$point, , drop = FALSE], zones[[key]][hit$zone], key)
}

#' Crashes per territory
#'
#' Crashes without a position are not counted.
#'
#' @param crashes An `sf` object with one point per crash.
#' @param zones An `sf` object with polygons, or `NULL` to count per H3 cell.
#' @param key Name of the id column in `zones`.
#' @param resolution H3 resolution, used when `zones` is `NULL`.
#' @return A named integer vector: the count per territory id. Territories
#'   without a crash are not in it.
#' @examples
#' crash <- sf::st_sf(geometry = sf::st_sfc(sf::st_point(c(-118.25, 34.05)), crs = 4326))
#' count_crashes(crash, resolution = 7)
#' @export
count_crashes <- function(crashes, zones = NULL, key = "h3", resolution = 7) {
  placed <- sf::st_geometry(crashes)
  placed <- sf::st_transform(placed[!sf::st_is_empty(placed)], 4326)
  id <- if (is.null(zones)) {
    cells(sf::st_coordinates(placed), resolution)
  } else {
    need_columns(zones, key)
    zones <- sf::st_transform(zones, 4326)
    zones[[key]][in_zone(placed, zones)$zone]
  }
  counts <- table(id)
  stats::setNames(as.integer(counts), names(counts))
}

#' Crash rates with credibility
#'
#' Adds crash rates per 100 million vehicle-miles, raw and
#' credibility-weighted. The weighting is Buhlmann-Straub: credibility is
#' exposure / (exposure + K) and the weighted rate is credibility times the raw
#' rate plus (1 - credibility) times the overall rate. K is estimated from the
#' data. When the territories differ no more than chance would make them, every
#' credibility is 0.
#'
#' @param territories A data frame from [to_h3()] or [to_zones()].
#' @param crashes A named count per territory from [count_crashes()].
#' @param key Name of the id column in `territories`.
#' @param years Number of years the crashes cover.
#' @return `territories` with `crashes`, `rate_raw`, `credibility` and
#'   `rate_weighted`.
#' @examples
#' areas <- data.frame(zone = c("A", "B", "C"), vmt_per_day = c(5e6, 5e6, 1e4))
#' crash_rates(areas, c(A = 10, B = 100, C = 1), key = "zone", years = 1)
#' @export
crash_rates <- function(territories, crashes, key, years) {
  need_columns(territories, c(key, "vmt_per_day"))
  count <- as.numeric(crashes[match(as.character(territories[[key]]), names(crashes))])
  count[is.na(count)] <- 0
  e <- territories$vmt_per_day * 365.25 * years / 1e8
  if (anyNA(e) || any(e <= 0)) {
    stop("every territory needs traffic exposure above zero", call. = FALSE)
  }
  raw <- count / e
  overall <- sum(count) / sum(e)
  # variance of the true rates between territories, on top of Poisson noise (method of moments)
  between <- (sum(e * (raw - overall)^2) - (length(e) - 1) * overall) / (sum(e) - sum(e^2) / sum(e))
  z <- if (isTRUE(between > 0)) e / (e + overall / between) else rep(0, length(e))
  territories$crashes <- as.integer(count)
  territories$rate_raw <- raw
  territories$credibility <- z
  territories$rate_weighted <- z * raw + (1 - z) * overall
  territories
}
