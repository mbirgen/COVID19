# Iowa COVID-19 Data

This repository contains historical COVID-19 data for Iowa, USA, along with R scripts and notebooks used to collect, clean, summarize, and visualize it. The collection began in 2020, when Iowa's public dashboards did not provide a convenient way to retrieve a consistent history. The data were generally recorded from the [Iowa COVID-19 public reporting site](https://coronavirus.iowa.gov/), with some later hospital measures drawn from the [U.S. Department of Health and Human Services hospital data feed](https://healthdata.gov/api/views/6xf2-c3ie/rows.csv).

The files are an archival research collection, not a maintained real-time feed. Coverage, update frequency, definitions, and completeness differ across files and over time. Check the dates and missing values in the specific file you use. Field names and reporting methods also changed during the pandemic; comparisons across dates may therefore need additional validation.

## Data files

- [`covid19.csv`](./covid19.csv) is the main statewide daily time series. It combines reported case, testing, recovery, death, hospitalization, and other measures collected at different times. Its columns are not uniformly populated across the full date range.
- [`CleanData.csv`](./CleanData.csv) is a derived version of the statewide series with calculated daily changes and positivity measures.
- [`SummaryData.csv`](./SummaryData.csv) and [`CountyData/StateData.csv`](./CountyData/StateData.csv) contain a narrower set of state dashboard indicators, including age and sex categories.
- [`CountyData/`](./CountyData/) contains dated county snapshots and county-by-date cumulative tables for positive cases, positive tests, deaths, recoveries, tests, and vaccination series completion. The individual county tables use one row per date and county names as columns.
- [`HospitalData.csv`](./HospitalData.csv) contains statewide hospital measures from the federal hospital data feed.

See the [data dictionary](./Dictionary.md) for field definitions, derived measures, and interpretation notes. CSVs may include an extra first column containing row numbers when they were written by R; use the named date and measure columns rather than treating that index as a data field.

## Analysis

The R scripts and R Markdown notebooks in the repository show examples of loading, processing, and plotting the data. They reflect the collection and analysis workflow at the time they were written and may depend on external data, packages, or services that are no longer available.

## Use and citation

You may use these files, but please cite this repository as the source and cite the original reporting source where applicable. When publishing results, identify the file and date range used, state how missing values were handled, and note that definitions may have changed. These observational counts are not a substitute for public-health guidance or an authoritative current data source.
