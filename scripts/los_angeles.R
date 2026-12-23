# Los Angeles County on public data: HPMS 2024 exposure and FARS fatal crashes 2020 to 2023.
#
#   Rscript scripts/los_angeles.R
#
# Downloads about 170 MB into data/raw on the first run and writes the tables in results/.
library(roadrisk)

segments <- exposure(load_hpms("CA", 37))
crashes <- load_fars(2020:2023, state_fips = 6, county_fips = 37)
cat(nrow(segments), "road sections,", nrow(crashes), "fatal crashes\n")

by_class <- stats::aggregate(cbind(road_miles = length_miles, vmt_per_day) ~ road_class, sf::st_drop_geometry(segments), sum)
by_class$share_of_vmt <- by_class$vmt_per_day / sum(by_class$vmt_per_day)
by_class <- by_class[order(-by_class$vmt_per_day), ]
by_class[-1] <- round(by_class[-1], 4)
utils::write.csv(by_class, "results/la_exposure_by_road_class.csv", row.names = FALSE)
print(by_class)

cells <- to_h3(segments, resolution = 7)
rated <- crash_rates(cells[cells$vmt_per_day >= 1000, ], count_crashes(crashes, resolution = 7), "h3", years = 4)
rated[-1] <- round(rated[-1], 6)
utils::write.csv(rated, "results/la_h3_resolution_7.csv", row.names = FALSE)
print(summary(rated))
