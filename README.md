# Meteorological Drivers of Urban Air Quality in the Pearl River Delta

CISC7204 · Class E · Team 05 · Nine cities, daily data, 2020–2025

## What is here

- `data/PRD_AQI_weather_2020_2025.csv`: complete team-supplied analysis panel (19,728 city-days).
- `data/CODEBOOK.csv` and `data/DATASET_DESCRIPTION.md`: field definitions, units, coverage and provenance limits.
- `notebooks/Team05_PRD_AQI_Analysis.ipynb`: executed Python notebook that reproduces key descriptive values, OLS point estimates and four figures.
- `analysis/`: original team R script and a copy with a portable data path.
- `figures/`: four reproducible PNG visuals.
- `dashboard/`: offline interactive AQI dashboard with locally bundled Plotly JavaScript.
- `requirements.txt`: Python package list.

## Run the analysis

With Python 3.10 or newer, from the repository root:

```text
python -m pip install -r requirements.txt
jupyter notebook notebooks/Team05_PRD_AQI_Analysis.ipynb
```

Select a Python 3 kernel and choose **Run All**. The notebook checks the city-date grid and regenerates the PNG figures. To view the dashboard offline, open `dashboard/PRD_AQI_dashboard.html` while keeping `plotly.min.js` in the same folder.

For the team R analysis, install R plus `readr`, `dplyr`, `tidyr`, `ggplot2`, `scales`, `sandwich`, `lmtest`, `car`, `quantreg`, and `mgcv`. From the repository root, run `Rscript analysis/analysis_CISC7204_portable.R`. The R script was not rerun in the package preparation environment, which did not have R.

## Reproducibility and interpretation

The CSV is the complete **processed analysis panel**. Original CNEMC/Quotsoft and Open-Meteo downloads, acquisition requests and upstream cleaning logs were not supplied with the project ZIP. The repository therefore reproduces analysis from the processed panel onward, not the raw-to-panel pipeline. Do not read observational associations as causal effects or validated forecasts.

The Python notebook reproduces the main pooled OLS point estimates: wind speed about −7.13 AQI points per +1 m/s, log-precipitation about −8.84, and temperature about +0.48 per °C. Adding weather raises in-sample R² from about 0.088 to 0.302. The rainfall coefficient changes to about −4.02 when relative humidity is added. The team report's full R-based HAC, quantile and GAM results are not claimed as independently reproduced by this Python notebook.

The notebook explains each figure using Alberto Cairo's four visual-design questions: truthful, functional, beautiful and insightful.

## Sources

- Team 05. (2026). *Meteorological drivers of urban air quality in the Pearl River Delta* [Processed dataset and R analysis script]. CISC7204, Class E.
- [Quotsoft historical China air quality archive](https://quotsoft.net/air/), cited by the team for CNEMC measurements.
- [Open-Meteo Historical Weather API](https://open-meteo.com/en/docs/historical-weather-api), cited by the team for ERA5/ERA5-Land weather.
- Cairo, A. (2016). *The truthful art: Data, charts, and maps for communication*. New Riders.

## AI use

OpenAI Codex (GPT-6) assisted with a Python reproduction notebook, data checks, codebook, figures, dashboard and packaging. The team's original CSV and R script were supplied by the student.
