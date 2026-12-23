NIGHT_HOURS <- c(22, 23, 0, 1, 2, 3, 4) # 10 pm to 5 am local time
FREEWAY_CLASSES <- c("interstate", "freeway")
SHARES <- c("night_share", "over_limit_share", "jam_share")

#' Traffic exposure per road segment
#'
#' Adds `vmt_per_day`: AADT (annual average daily traffic) times length, the
#' vehicle-miles driven on the segment on an average day.
#'
#' Use each road once. If your table has one row per direction, `aadt` must be
#' the volume of that direction. A two-way AADT on both rows counts every
#' vehicle twice.
#'
#' @param segments A data frame or `sf` object with the columns `aadt` and
#'   `length_miles`.
#' @return `segments` with the column `vmt_per_day`.
#' @examples
#' exposure(data.frame(aadt = 20000, length_miles = 0.5))
#' @export
exposure <- function(segments) {
  need_columns(segments, c("aadt", "length_miles"))
  if (any(segments$aadt < 0, na.rm = TRUE) || any(segments$length_miles < 0, na.rm = TRUE)) {
    stop("aadt and length_miles cannot be negative", call. = FALSE)
  }
  segments$vmt_per_day <- segments$aadt * segments$length_miles
  segments
}

need_columns <- function(x, columns) {
  missing <- setdiff(columns, names(x))
  if (length(missing)) {
    stop("missing columns: ", paste(missing, collapse = ", "), call. = FALSE)
  }
}

# A list column of 24 values per row as a matrix with 24 columns. NULL and a single NA become a row of NA.
hour_matrix <- function(column, what) {
  rows <- lapply(column, function(v) if (is.null(v) || (length(v) == 1 && is.na(v))) rep(NA_real_, 24) else as.numeric(v))
  if (any(lengths(rows) != 24)) {
    stop(what, " needs 24 values per segment, one per local hour from 0 to 23", call. = FALSE)
  }
  matrix(as.numeric(unlist(rows)), ncol = 24, byrow = TRUE)
}

#' Night, congestion and speeding shares from hourly data
#'
#' Every share is weighted by the vehicles in each weekday hour. Hourly columns
#' are list columns with 24 numbers per segment, for local hours 0 to 23. Use
#' `NA` for an hour without a value.
#'
#' Read the speed features next to `speed_coverage`. An hour without a speed is
#' unknown, not safe, and is left out of both sides of each share.
#'
#' @param segments A data frame or `sf` object with the list column
#'   `volume_by_hour`. The optional columns are `median_mph_by_hour`,
#'   `p85_mph_by_hour` (the speed that 85% of vehicles stay at or under) and
#'   `speed_limit_mph`.
#' @param over_limit_mph An hour counts as over the limit when the 85th
#'   percentile speed is at least this many mph above the limit.
#' @param jam_ratio An hour counts as a jam when the median speed is under this
#'   share of free flow, the highest hourly median of the segment.
#' @return `segments` with these columns, each only when its input is there:
#'   \item{night_share}{share of weekday vehicles between 10 pm and 5 am}
#'   \item{free_flow_mph}{highest hourly median speed}
#'   \item{jam_share}{share of vehicles in hours with a jam}
#'   \item{speed_coverage}{share of vehicles in hours that have a median speed}
#'   \item{over_limit_share}{share of vehicles in hours over the limit}
#' @examples
#' volume <- c(rep(10, 22), 50, 50)
#' road <- data.frame(segment_id = 1)
#' road$volume_by_hour <- list(volume)
#' hourly_features(road)$night_share
#' @export
hourly_features <- function(segments, over_limit_mph = 5, jam_ratio = 0.5) {
  need_columns(segments, "volume_by_hour")
  volume <- hour_matrix(segments$volume_by_hour, "volume_by_hour")
  volume[is.na(volume)] <- 0
  share <- function(hours, known = matrix(TRUE, nrow(volume), 24)) {
    base <- rowSums(volume * known)
    top <- rowSums(volume * (known & hours %in% TRUE))
    ifelse(base > 0, top / base, NA_real_)
  }
  segments$night_share <- share(col(volume) %in% (NIGHT_HOURS + 1))
  if ("median_mph_by_hour" %in% names(segments)) {
    median <- hour_matrix(segments$median_mph_by_hour, "median_mph_by_hour")
    known <- !is.na(median)
    free_flow <- apply(median, 1, function(v) if (all(is.na(v))) NA_real_ else max(v, na.rm = TRUE))
    segments$free_flow_mph <- as.numeric(free_flow)
    segments$jam_share <- share(median < jam_ratio * segments$free_flow_mph, known)
    segments$speed_coverage <- share(known)
  }
  if (all(c("p85_mph_by_hour", "speed_limit_mph") %in% names(segments))) {
    p85 <- hour_matrix(segments$p85_mph_by_hour, "p85_mph_by_hour")
    limit <- matrix(as.numeric(segments$speed_limit_mph), nrow(p85), 24)
    segments$over_limit_share <- share(p85 >= limit + over_limit_mph, !is.na(p85) & !is.na(limit))
  }
  segments
}
