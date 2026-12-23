# Data licenses

The code in this repository is under the Apache License 2.0 (see `LICENSE`). The tables in `results/` and the test files in `tests/testthat/fixtures/` are computed from US federal government data, which is not under copyright in the United States:

- **HPMS 2024**: Highway Performance Monitoring System, Federal Highway Administration, read from the public service `HPMS_FULL_CA_2024`. The volumes are prepared by the state (Caltrans for California).
- **FARS 2020 to 2023**: Fatality Analysis Reporting System, National Highway Traffic Safety Administration.
- **ZIP Code Tabulation Areas**: US Census Bureau, TIGERweb.

The hourly volumes, speeds and speed limits in the test files are made up. Downloads go to `data/raw/` and are not part of this repository.
