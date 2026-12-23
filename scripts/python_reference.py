"""Write the reference results of the Python package road-risk-features that the R tests compare with.

  python scripts/python_reference.py FOLDER_WITH_RAW_DOWNLOADS

Needs road-risk-features installed. Writes a small sample to tests/testthat/fixtures and the whole of
Los Angeles County to data/out. Roads are real HPMS sections. The hourly columns of the sample are made up.
"""
import pathlib
import sys

import geopandas as gpd
import numpy as np
import pandas as pd
import road_risk_features as rrf

ROOT = pathlib.Path(__file__).resolve().parents[1]
YEARS = [2020, 2021, 2022, 2023]


def write(table, folder, name):
  table.to_csv(folder / name, index=False, float_format='%.17g', lineterminator='\n')


def results(segments, crashes, zones, folder):
  for r in (7, 8):
    cells = rrf.to_h3(segments, r)
    write(rrf.crash_rates(cells[cells['vmt_per_day'] > 0], rrf.count_crashes(crashes, resolution=r), 'h3', years=len(YEARS)), folder, f'expected_h3_{r}.csv')
  table = rrf.to_zones(segments, zones, 'zcta')
  write(rrf.crash_rates(table[table['vmt_per_day'] > 0], rrf.count_crashes(crashes, zones, 'zcta'), 'zcta', years=len(YEARS)), folder, 'expected_zcta.csv')


raw = pathlib.Path(sys.argv[1])
segments = rrf.exposure(rrf.load_hpms('CA', 37, cache=raw))
crashes = rrf.load_fars(YEARS, 6, 37, cache=raw)
zones = rrf.load_zctas(tuple(segments.total_bounds), cache=raw)

# the whole county
out = ROOT / 'data' / 'out'
out.mkdir(parents=True, exist_ok=True)
(out / 'roads.gpkg').unlink(missing_ok=True)
(out / 'zones.gpkg').unlink(missing_ok=True)
gpd.read_parquet(raw / 'hpms_ca_037_2024.parquet').to_file(out / 'roads.gpkg')
zones.to_file(out / 'zones.gpkg')
write(segments[['segment_id', 'road_class', 'length_miles', 'vmt_per_day']], out, 'expected_segments.csv')
placed = crashes[crashes.geometry.notna()]
write(pd.DataFrame({'st_case': placed['st_case'], 'year': placed['year'], 'x': placed.geometry.x, 'y': placed.geometry.y}), out, 'expected_crashes.csv')
results(segments, crashes, zones, out)

# a small sample for the package tests: a box in the middle of the county with made-up hours
fixtures = ROOT / 'tests' / 'testthat' / 'fixtures'
west, south, east, north = -118.30, 34.00, -118.22, 34.08
small = segments[segments.geometry.centroid.x.between(west, east) & segments.geometry.centroid.y.between(south, north)].iloc[::8].reset_index(drop=True)
rng = np.random.default_rng(0)
volume = rng.integers(0, 900, (len(small), 24)).astype(float)
median = np.where(rng.random((len(small), 24)) < 0.2, np.nan, rng.uniform(8, 70, (len(small), 24)).round(1))
p85 = (median + rng.uniform(0, 15, (len(small), 24))).round(1)
volume[0], median[1], p85[1] = 0, np.nan, np.nan  # a road without vehicles and a road without speeds
small['speed_limit_mph'] = np.where(rng.random(len(small)) < 0.2, np.nan, rng.choice([25, 35, 45, 65], len(small)))
small['volume_by_hour'], small['median_mph_by_hour'], small['p85_mph_by_hour'] = list(volume), list(median), list(p85)
featured = rrf.hourly_features(small)
table = pd.DataFrame({'segment_id': small['segment_id'], 'aadt': small['aadt'], 'length_miles': small['length_miles'], 'road_class': small['road_class'],
                      'speed_limit_mph': small['speed_limit_mph']})
for name, m in (('volume_by_hour', volume), ('median_mph_by_hour', median), ('p85_mph_by_hour', p85)):
  table[name] = [' '.join('NA' if np.isnan(v) else f'{v:g}' for v in row) for row in m]
table['wkt'] = small.geometry.to_wkt(rounding_precision=-1)
write(table, fixtures, 'segments.csv')
write(featured[['segment_id', 'vmt_per_day', 'night_share', 'free_flow_mph', 'jam_share', 'speed_coverage', 'over_limit_share']], fixtures, 'expected_segments.csv')
near = crashes.cx[west:east, south:north]
write(pd.DataFrame({'x': near.geometry.x, 'y': near.geometry.y}), fixtures, 'crashes.csv')
touching = zones[zones.intersects(small.union_all())].copy()
touching['geometry'] = touching.geometry.simplify(0.001)
write(pd.DataFrame({'zcta': touching['zcta'], 'wkt': touching.geometry.to_wkt(rounding_precision=-1)}), fixtures, 'zones.csv')
results(featured, near, touching, fixtures)
print(len(segments), 'sections in the county,', len(small), 'in the sample,', len(near), 'crashes,', len(touching), 'zones')
