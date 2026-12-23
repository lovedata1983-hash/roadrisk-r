# Compare every result for Los Angeles County with the Python package road-risk-features on the same input.
#
#   python scripts/python_reference.py data/raw     # first, writes data/out
#   Rscript scripts/compare_with_python.R
library(roadrisk)

read <- function(name) {
  out <- utils::read.csv(file.path("data/out", name))
  if ("zcta" %in% names(out)) out$zcta <- as.character(out$zcta)
  out
}
rows <- list()
compare <- function(table, actual, expected, key) {
  same <- nrow(actual) == nrow(expected) && all(as.character(actual[[key]]) == as.character(expected[[key]]))
  stopifnot(same)
  for (column in setdiff(names(expected), key)) {
    a <- actual[[column]]
    b <- expected[[column]]
    if (is.character(b)) {
      difference <- as.numeric(any(a != b))
    } else {
      stopifnot(identical(is.na(a), is.na(b)))
      difference <- max(abs(a - b) / pmax(abs(b), 1e-12), na.rm = TRUE)
    }
    rows[[length(rows) + 1]] <<- data.frame(table, rows = nrow(expected), column, largest_relative_difference = signif(difference, 2))
  }
}

segments <- exposure(roadrisk:::prepare_hpms(sf::st_read("data/out/roads.gpkg", quiet = TRUE)))
zones <- sf::st_read("data/out/zones.gpkg", quiet = TRUE)
crashes <- load_fars(2020:2023, 6, 37)
compare("road sections", segments, read("expected_segments.csv"), "segment_id")

placed <- crashes[!sf::st_is_empty(crashes), ]
position <- sf::st_coordinates(placed)
compare("crashes with a position", data.frame(st_case = placed$st_case, year = placed$year, x = position[, 1], y = position[, 2]), read("expected_crashes.csv"), "st_case")

for (resolution in 7:8) {
  cells <- to_h3(segments, resolution)
  rated <- crash_rates(cells[cells$vmt_per_day > 0, ], count_crashes(crashes, resolution = resolution), "h3", years = 4)
  compare(paste("H3 resolution", resolution), rated, read(sprintf("expected_h3_%d.csv", resolution)), "h3")
}
areas <- to_zones(segments, zones, "zcta")
rated <- crash_rates(areas[areas$vmt_per_day > 0, ], count_crashes(crashes, zones, "zcta"), "zcta", years = 4)
compare("ZIP Code Tabulation Areas", rated, read("expected_zcta.csv"), "zcta")

out <- do.call(rbind, rows)
utils::write.csv(out, "results/python_comparison.csv", row.names = FALSE)
print(out)
