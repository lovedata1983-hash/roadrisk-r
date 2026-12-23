HPMS_URL <- "https://geo.dot.gov/server/rest/services/Hosted/HPMS_FULL_%s_%d/FeatureServer/0/query"
FARS_URL <- "https://static.nhtsa.gov/nhtsa/downloads/FARS/%d/National/FARS%dNationalCSV.zip"
USER_AGENT <- "roadrisk-r/0.1"
HPMS_FIELDS <- paste0("objectid,route_id,routename,begin_point,end_point,f_system,facility_type,",
                      "through_lanes,aadt,speed_limit,county_id")
ROAD_CLASS <- c("interstate", "freeway", "principal arterial", "minor arterial", "major collector", "minor collector", "local")

post <- function(url, fields, tries = 4) {
  body <- paste(names(fields), curl::curl_escape(unlist(fields)), sep = "=", collapse = "&")
  for (attempt in seq_len(tries)) {
    text <- tryCatch({
      handle <- curl::new_handle(useragent = USER_AGENT, postfields = body, timeout = 300)
      answer <- curl::curl_fetch_memory(url, handle)
      if (answer$status_code >= 400) stop("HTTP status ", answer$status_code)
      text <- rawToChar(answer$content)
      Encoding(text) <- "UTF-8"
      if (startsWith(text, "{\"error\"")) stop(substr(text, 1, 300))
      text
    }, error = identity)
    if (!inherits(text, "error")) return(text)
    if (attempt < tries) Sys.sleep(5 * attempt)
  }
  stop("the road data service did not answer: ", conditionMessage(text), call. = FALSE)
}

# Length in miles in the UTM zone of the middle of the data
miles <- function(lines) {
  box <- sf::st_bbox(lines)
  zone <- floor(((box[["xmin"]] + box[["xmax"]]) / 2 + 180) / 6) + 1
  epsg <- (if ((box[["ymin"]] + box[["ymax"]]) / 2 >= 0) 32600 else 32700) + zone
  as.numeric(sf::st_length(sf::st_transform(lines, epsg))) / 1609.344
}

#' Road sections with traffic counts from HPMS
#'
#' Reads the Highway Performance Monitoring System from the public service of
#' the Federal Highway Administration. The first call downloads one county and
#' can take a few minutes. Later calls read the file in `cache`.
#'
#' @param state Two-letter state code, for example `"CA"`.
#' @param county_fips County code as a number, 37 for Los Angeles County.
#' @param year Data year.
#' @param cache Folder for the downloaded file.
#' @return An `sf` object with one line per road section: `segment_id`,
#'   `route_id`, `road_class`, `through_lanes`, `speed_limit_mph`, `aadt`
#'   (vehicles a day in both directions unless `facility_type` is 1, one-way)
#'   and `length_miles`.
#' @examples
#' \dontrun{
#' segments <- exposure(load_hpms("CA", 37))
#' }
#' @export
load_hpms <- function(state, county_fips, year = 2024, cache = "data/raw") {
  dir.create(cache, recursive = TRUE, showWarnings = FALSE)
  path <- file.path(cache, sprintf("hpms_%s_%03d_%d.rds", tolower(state), as.integer(county_fips), as.integer(year)))
  if (!file.exists(path)) {
    url <- sprintf(HPMS_URL, toupper(state), as.integer(year))
    where <- sprintf("county_id=%d AND aadt>0", as.integer(county_fips))
    ids <- sort(jsonlite::fromJSON(post(url, list(where = where, returnIdsOnly = "true", f = "json")))$objectIds)
    if (!length(ids)) stop("no road sections for this state, county and year", call. = FALSE)
    batches <- split(ids, ceiling(seq_along(ids) / 1000))
    parts <- lapply(batches, function(batch) {
      fields <- list(objectIds = paste(format(batch, scientific = FALSE, trim = TRUE), collapse = ","),
                     outFields = HPMS_FIELDS, outSR = 4326, f = "geojson")
      file <- tempfile(fileext = ".geojson")
      on.exit(unlink(file))
      writeLines(post(url, fields), file, useBytes = TRUE)
      part <- sf::st_read(file, quiet = TRUE, stringsAsFactors = FALSE)
      part$routename <- as.character(part$routename)
      part[!sf::st_is_empty(part), ]
    })
    saveRDS(do.call(rbind, unname(parts)), path)
  }
  prepare_hpms(readRDS(path))
}

prepare_hpms <- function(roads) {
  roads$length_miles <- miles(sf::st_geometry(roads))
  roads$road_class <- ifelse(roads$facility_type %in% 4, "ramp", ROAD_CLASS[roads$f_system])
  names(roads)[match(c("objectid", "speed_limit"), names(roads))] <- c("segment_id", "speed_limit_mph")
  roads$f_system <- NULL
  roads
}

#' Fatal crashes from FARS
#'
#' Reads the Fatality Analysis Reporting System of the National Highway Traffic
#' Safety Administration. Each year is a download of about 33 MB, kept in
#' `cache`.
#'
#' @param years Years to read.
#' @param state_fips State code as a number, 6 for California.
#' @param county_fips County code as a number, or `NULL` for the whole state.
#' @param cache Folder for the downloaded files.
#' @return An `sf` object with one point per crash. Crashes without a usable
#'   position have an empty point: count them before you drop them.
#' @examples
#' \dontrun{
#' crashes <- load_fars(2020:2023, state_fips = 6, county_fips = 37)
#' }
#' @export
load_fars <- function(years, state_fips, county_fips = NULL, cache = "data/raw") {
  dir.create(cache, recursive = TRUE, showWarnings = FALSE)
  columns <- c("ST_CASE", "STATE", "COUNTY", "YEAR", "MONTH", "DAY_WEEK", "HOUR", "FATALS", "TWAY_ID", "LATITUDE", "LONGITUD")
  frames <- lapply(as.integer(years), function(year) {
    path <- file.path(cache, sprintf("FARS%dNationalCSV.zip", year))
    if (!file.exists(path)) {
      partial <- paste0(path, ".part")
      curl::curl_download(sprintf(FARS_URL, year, year), partial, handle = curl::new_handle(useragent = USER_AGENT))
      file.rename(partial, path)
    }
    inside <- utils::unzip(path, list = TRUE)$Name
    name <- inside[tolower(basename(inside)) == "accident.csv"][1]
    folder <- tempfile("fars")
    on.exit(unlink(folder, recursive = TRUE))
    file <- utils::unzip(path, files = name, exdir = folder, junkpaths = TRUE)
    # some years start with a byte order mark and some street names are not valid UTF-8
    data <- utils::read.csv(file, encoding = "latin1", check.names = FALSE, stringsAsFactors = FALSE)
    names(data) <- toupper(sub("^[^A-Za-z]+", "", iconv(names(data), "latin1", "ASCII", sub = "")))
    data <- data[data$STATE == state_fips, columns]
    data$TWAY_ID <- as.character(data$TWAY_ID)
    data
  })
  data <- do.call(rbind, frames)
  if (!is.null(county_fips)) data <- data[data$COUNTY == county_fips, ]
  # 77.7777, 88.8888 and 99.9999 (and their longitude twins) are FARS codes for unknown positions
  ok <- data$LATITUDE >= 15 & data$LATITUDE <= 72 & data$LONGITUD >= -180 & data$LONGITUD <= -60
  ok <- ok %in% TRUE
  data$LATITUDE[!ok] <- NA
  data$LONGITUD[!ok] <- NA
  names(data) <- tolower(names(data))
  rownames(data) <- NULL
  sf::st_as_sf(data, coords = c("longitud", "latitude"), crs = 4326, na.fail = FALSE)
}
