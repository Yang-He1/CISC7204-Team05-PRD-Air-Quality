# Analysis dataset

File: `PRD_AQI_weather_2020_2025.csv`  
SHA-256: `bb47db1c5575cadf38c9c51b29d0f3cd8102007ed84a13f7e5c5079a161157dd`

The team-supplied CSV contains 19,728 city-day rows (nine Pearl River Delta cities × 2,192 dates from 2020-01-01 through 2025-12-31) and 36 columns. It includes a daily AQI, pollutant concentrations, daily weather and calendar/model features. Ozone has 18 missing records; the city-date key has no duplicates. See `CODEBOOK.csv` for every column.

The team's report cites CNEMC observations through the Quotsoft archive and ERA5/ERA5-Land through Open-Meteo. The supplied ZIP did not contain the raw download files, source requests, or the upstream cleaning code. This CSV is the complete *analysis panel*, not an archive of the original external source files. Exact provenance and redistribution permissions for the raw observations should be confirmed with the team before public GitHub publication.
