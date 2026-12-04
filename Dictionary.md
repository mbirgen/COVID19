# Data Dictionary

This dictionary describes the principal CSV datasets in this repository. The files are historical snapshots assembled from public reporting, not a single normalized database. Names, definitions, and availability can vary by date. Interpret a field using its source and date as well as the description below.

## General conventions

- Dates in `covid19.csv` and most county files use `YYYY-MM-DD`; `SummaryData.csv` uses `M/D/YYYY`.
- Blank cells and `NA` mean a value is missing or was not reported. They do not mean zero. A zero is a reported zero.
- Counts are generally people, tests, or hospital beds/patients, not rates. Rate fields are noted below.
- Some files contain an initial unnamed column written by R as a row index. It is not a measure and should not be used as an identifier.
- Many reported totals are cumulative, but the reporting method and case definitions changed over time. Do not assume every column is comparable across the entire archive.

## `covid19.csv` — statewide daily series

One row per reporting date. This is the main statewide file, combining measures collected from different Iowa reporting sources and periods. Some columns are legacy fields or appear only for part of the series. Names such as `positive`, `deaths`, and `Recovered` are preserved as they appear in the CSV.

### Date, testing, cases, and outcomes

| Field | Meaning |
|---|---|
| `date` | Reporting date. |
| `Total.Tested` | Reported cumulative total tests. Testing definitions may change over time. |
| `positive` | Reported cumulative positive cases. |
| `Recovered` | Reported recovered count. Availability and the definition of “recovered” changed over time. |
| `deaths` | Reported cumulative deaths. |
| `negative` | Reported negative tests when available; the derived `CleanData.csv` recalculates this as `Total.Tested - positive`. |
| `Percent.Pos` | Positivity measure. In the derived cleaning code it is calculated as `positive / Total.Tested * 100`; other source periods may use a different reporting convention. |
| `discharged` | Reported number of patients discharged. |
| `never_hospitalized` | Reported count of cases that were never hospitalized. |
| `New.Positive` | Daily increase in positive cases when derived; the source column may have been collected independently. |
| `New.Negative` | Daily increase in negative tests when derived. |
| `New.Percent.Positive` | Daily positivity fraction when derived: `New.Positive / Total.Daily.Tests`. This is a fraction, not a percent from 0 to 100. |
| `Week.Positivity.Rate` | Seven-day positive-case total divided by the seven-day test total in the derived data. |
| `Total.Daily.Tests` | Daily increase in the reported cumulative test total when derived. |
| `Still.Sick` | Reported estimate of currently active/sick cases. The underlying definition may vary by date. |
| `Percent.Hospitalized` | Reported or calculated hospitalization percentage; denominator and method may vary. |
| `New.Deaths` | Daily increase in deaths when derived; source reporting may use a different date attribution. |
| `TotalTested2`, `TotalPositive2`, `TotalRecovered2`, `TotalDeaths2` | Alternate/legacy totals retained from another reporting series. The repository does not establish that these are interchangeable with the similarly named primary totals. |
| `New.Positive.Tests` | Additional legacy daily positive-testing measure. Its precise relationship to the other positive-case and test fields is not consistent enough in the archive to assume equivalence. |
| `Individuals.Reported` | Count of individuals reported in the source. |
| `Individuals.Positive` | Count of individuals reported positive in the source. |
| `X` | Unexplained legacy/helper column; do not interpret as a measure without validating the specific records. |

### Hospital measures

| Field | Meaning |
|---|---|
| `hospitalized` | Reported number of COVID-19 patients hospitalized (a point-in-time count in the hospital-feed period). |
| `new.hospital` | New hospital admissions as reported in the hospital feed; the feed's adult confirmed admissions field is used by the collection script. |
| `ICU` | Reported ICU patient count. The federal feed used by the script supplies adult confirmed-and-suspected ICU patients for this field. |
| `Admit` | Admissions during the previous day. The collection script sums adult and pediatric confirmed and suspected admissions. |
| `RMCC6.Hospitalized`, `RMCC6.ICU`, `RMCC6.Admit`, `RMCC6.Leave` | Legacy hospitalization, ICU, admission, and leave measures associated with the `RMCC6` reporting label. The precise geographic/operational definition is not documented in the repository. |

### County and school-related measures

County abbreviations in these columns refer to **Bremer**, **Butler**, and **Black Hawk** counties. The abbreviated suffixes are retained from the source.

| Field(s) | Meaning |
|---|---|
| `Bremer.Positive`, `Butler.P`, `BlackHawk.P` | Reported positive/case counts for the named county. |
| `Bremer.Recovered`, `Butler.R`, `BlackHawk.R` | Reported recovered counts for the named county. |
| `Bremer.Death`, `Butler.D`, `BlackHawk.D` | Reported death counts for the named county. |
| `Bremer.SS`, `Butler.SS`, `BlackHawk.SS` | Reported "still sick" / active-case estimates for the named county. |
| `Knights.Positive` | Positive count associated with the `Knights` label; the exact population/source is not documented. |
| `Knights.Isolation`, `Kights.Quarantine` | Isolation and quarantine measures associated with the `Knights` label. `Kights` is the spelling in the file. |
| `Bremer.Rep`, `Black.Hawk.Rep`, `Butler.Rep` | County-level reported-individual counts from a later reporting series. |
| `Bremer.Pos`, `Black.Hawk.Pos`, `Butler.Pos` | County-level positive-individual counts from that series. |
| `Bremer.Pct`, `Black.Hawk.Pct`, `Butler.Pct` | County-level percentages from that reporting series; the exact numerator and denominator are not documented. |
| `State.7Day`, `State.14Day`, `Bremer.7Day`, `Black.Hawk.7Day`, `Butler.7Day` | Legacy 7- or 14-day measures. Their exact units and calculation are not documented consistently. |
| `Bremer.School`, `Black.Hawk.School`, `Butler.School` | School-related measures for the named counties; exact definitions are not documented. |

### Testing-method and county testing measures

`PCR` and `Antigen` identify test methods. County-prefixed fields refer to the named county; `BH` is used as an abbreviation for Black Hawk. These are source-specific fields, and similarly named fields should not be combined unless their definitions and units have been checked for the dates being analyzed.

| Field(s) | Meaning |
|---|---|
| `Total.Tests`, `Total.Positive.Tests` | Reported total tests and positive tests. |
| `PCR.Individuals`, `Antigen.Individuals` | Individuals tested by PCR and antigen methods. |
| `Positive.PCR.Individuals`, `Positive.Antigen.Individuals` | Individuals positive by PCR and antigen methods. |
| `Individuals.Tested`, `Individuals.Postive` | Reported individuals tested and positive. `Postive` is the spelling in the CSV. |
| `Bremer.Total.Tests`, `Bremer.Positive.Tests`, `Bremer.PCR.Individuals`, `Bremer.Antigen.Individuals`, `Bremer.Positive.PCR.Individuals`, `Bremer.Positive.Antigen.Individuals`, `Bremer.Individuals.Tested`, `Bremer.Individuals.Postive` | Bremer County versions of total tests, positive tests, method-specific individuals, and individuals tested/positive. |
| `Butler.Total.Tests`, `Butler.Positive.Tests`, `Butler.PCR.Individuals`, `ButlerAntigen.Individuals`, `Positive.Butler.PCR.Individuals`, `Positive.ButlerAntigen.Individuals`, `Butler.Individuals.Tested`, `Butler.Individuals.Postive` | Butler County versions of total tests, positive tests, method-specific individuals, and individuals tested/positive. The inconsistent word order is preserved from the file. |
| `Black.Hawk.Total.Tests`, `Black.Hawk.Positive.Tests`, `BH.PCR.Individuals`, `BH.Antigen.Individuals`, `Positive.BH.PCR.Individuals`, `Positive.BH.Antigen.Individuals`, `Positive.Positive.BH.PCR.Individuals`, `Positive.Positive.BH.Antigen.Individuals` | Black Hawk County testing measures. The duplicated `Positive` prefixes occur in the source and are not assumed to be distinct clinical definitions. |

## `CleanData.csv` — derived statewide data

This is a processed version of `covid19.csv`. It retains most source fields and adds or recalculates measures. The R code in the repository defines these calculations; they are not necessarily the definitions used in the original reporting.

| Field | Meaning in the cleaning code |
|---|---|
| `negative` | `Total.Tested - positive`. |
| `Percent.Pos` | `positive / Total.Tested * 100`. |
| `New.Positive` | Difference in `positive` from the preceding row. The first difference is missing. |
| `New.Negative` | Difference in `negative` from the preceding row. |
| `Total.Daily.Tests` | Difference in `Total.Tested` from the preceding row. |
| `New.Deaths` | Difference in `deaths` from the preceding row. |
| `New.Percent.Positive` | `New.Positive / Total.Daily.Tests`, represented as a fraction. |
| `np_7day` | Seven-observation rolling mean of `New.Positive`. |
| `Week.Positivity`, `Week.Tests` | Seven-observation rolling sums of new positives and daily tests, respectively. |
| `Week.Positivity.Rate` | `Week.Positivity / Week.Tests`, represented as a fraction. |
| `wktot` | Seven-day rolling sum of `New.Positive`. |
| `nd_7day` | Seven-observation rolling mean of the reported `deaths` column in the cleaning code. |
| `pp_7day` | Seven-observation rolling mean of `New.Percent.Positive`. |
| `Day.Total.Tests`, `Day.Positive.Tests`, `Day.Bremer.Total.Tests`, `Day.Bremer.Positive.Tests` | Daily test and positive-test measures retained from the source data. |
| `P2` | Legacy field with no documented definition. |

Rolling measures need enough preceding observations to be calculated; early rows may therefore be missing. Revisions to cumulative source totals can also produce negative daily differences.

## State summary CSVs

### `SummaryData.csv` and `CountyData/StateData.csv`

One row per date, with state-level dashboard measures. `SummaryData.csv` uses a date formatted as `M/D/YYYY`; `StateData.csv` uses `YYYY-MM-DD`.

| Field | Meaning |
|---|---|
| `Date` / `date` | Reporting date. Capitalization differs by file. |
| `Total.Confirmed.Cases` | Total confirmed cases. |
| `Deceased` | Reported deaths. |
| `Hospitalized` | Reported hospitalized patients. |
| `Recovering` | Reported recovering patients/cases. |
| `Child.Cases..0.17.` | Cases age 0-17. |
| `Adult.Cases..18.40.` | Cases age 18-40. |
| `Middle.Aged.Cases..41.60.` | Cases age 41-60. |
| `Older.Adult.Cases..61.80.` | Cases age 61-80. |
| `Elderly.Cases..81.or.Older.` | Cases age 81 or older. |
| `Male.Cases`, `Female.Cases` | Cases reported in the male and female categories. |
| `Individuals.Tested` | Individuals tested. |
| `COVID.19.Patients.Admitted.in.last.24.hrs` | Patients admitted during the preceding 24 hours. |
| `COVID.19.Patients.in.ICU` | COVID-19 patients in intensive care. |
| `Total.Ventilators.Available` | Total ventilators available. |
| `COVID.19.Patients.on.Ventilators` | COVID-19 patients on ventilators. |

Fields may be `NA` when the dashboard did not publish that measure on the corresponding date. These summary files can have a narrower or older reporting period than the main series.

## County CSVs

### `CountyData/CountyPositive.csv`, `CountyPositiveTests.csv`, `CountyDeaths.csv`, `CountyRecovered.csv`, `CountyTests.csv`, and `CountyActive.csv`

These are county-by-date tables: one row per date, a `date` column, one column per Iowa county, and a `Totals` column. County names may use periods instead of spaces (for example, `Black.Hawk`). The first column may be an R row index.

| File | Measure in county columns |
|---|---|
| `CountyPositive.csv` | Cumulative positive cases. |
| `CountyPositiveTests.csv` | Cumulative positive tests. |
| `CountyDeaths.csv` | Cumulative deaths. |
| `CountyRecovered.csv` | Recovered cases. Historical recovery data may be estimated or incomplete. |
| `CountyTests.csv` | Cumulative tests. |
| `CountyActive.csv` | Active-case counts when available; calculations in project code use positive cases minus recovered cases and deaths. |

The `Totals` column is the statewide sum across county columns in the relevant table. Some snapshots also include `Unknown` or `Pending Investigation`; these are reporting categories, not Iowa counties. Do not sum a `Totals` column together with its county values.

### Other county files

| File | Contents |
|---|---|
| `CountyData/YYYY-MM-DD CountyData.csv` | Dated snapshot of county totals. Common fields include `EventResidentCounty`, `Individuals.Tested`, `Individuals.Positive`, `Total.Recovered`, `Total.Deaths`, `Active`, `positivity`, and `date`; fields may vary by snapshot. |
| `CountyData/BremerData.csv` | Bremer County time series, including date, tests, positive cases, recoveries, deaths, active cases, and derived daily/7-day/14-day measures. Some fields are missing or estimated. |
| `CountyData/Vaccine.csv` | Date-by-county counts from the COVID-19 vaccine series-completion data. County columns are recipient county of residence; `Totals` is the reported statewide sum. |

## `HospitalData.csv` — federal hospital feed

This file is assembled from the HHS hospital data feed for Iowa. It contains daily hospital census, admissions, ICU, and utilization measures. Counts refer to reported patients or beds; utilization fields are proportions. `NA` can indicate unavailable data. The source schema may change.

| Field(s) | Meaning |
|---|---|
| `date` | Reporting date. |
| `hospital_onset_covid` | Hospitalized patients whose COVID-19 was hospital-onset. |
| `inpatient_beds_used_covid` | Inpatient beds occupied by COVID-19 patients. |
| `previous_day_admission_adult_covid_confirmed`, `previous_day_admission_adult_covid_suspected` | Previous-day adult admissions, confirmed and suspected. |
| `previous_day_admission_pediatric_covid_confirmed`, `previous_day_admission_pediatric_covid_suspected` | Previous-day pediatric admissions, confirmed and suspected. |
| `staffed_icu_adult_patients_confirmed_and_suspected_covid`, `staffed_icu_adult_patients_confirmed_covid` | Adult ICU patients with suspected or confirmed COVID-19, and confirmed COVID-19 patients, respectively. |
| `total_adult_patients_hospitalized_confirmed_and_suspected_covid`, `total_adult_patients_hospitalized_confirmed_covid` | Adult hospitalized patients with suspected or confirmed COVID-19, and confirmed COVID-19 patients, respectively. |
| `total_pediatric_patients_hospitalized_confirmed_and_suspected_covid`, `total_pediatric_patients_hospitalized_confirmed_covid` | Pediatric hospitalized patients with suspected or confirmed COVID-19, and confirmed COVID-19 patients, respectively. |
| `percent_of_inpatients_with_covid`, `percent_of_inpatients_with_covid_numerator`, `percent_of_inpatients_with_covid_denominator` | COVID-19 share of inpatients and its reported numerator and denominator. |
| `inpatient_bed_covid_utilization`, `inpatient_bed_covid_utilization_numerator`, `inpatient_bed_covid_utilization_denominator` | COVID-19 inpatient-bed utilization and its reported numerator and denominator. |
| `adult_icu_bed_covid_utilization`, `adult_icu_bed_covid_utilization_numerator`, `adult_icu_bed_covid_utilization_denominator` | COVID-19 adult ICU-bed utilization and its reported numerator and denominator. |
| `previous_day_admission_adult_covid_confirmed_<age>` | Previous-day confirmed adult admissions, one field per age suffix: `18_19`, `20_29`, `30_39`, `40_49`, `50_59`, `60_69`, `70_79`, `80_`, and `unknown`. `_80_` means age 80 and older. |
| `previous_day_admission_adult_covid_suspected_<age>` | Previous-day suspected adult admissions, one field per age suffix: `18_19`, `20_29`, `30_39`, `40_49`, `50_59`, `60_69`, `70_79`, `80`, and `unknown`. |
| `deaths_covid` | Reported COVID-19 deaths. |
| `previous_day_deaths_covid_and_influenza` | Previous-day deaths attributed to COVID-19 and influenza in the feed. |
| `total_patients_hospitalized_confirmed_influenza_and_covid` | Patients hospitalized with confirmed influenza and COVID-19. |
| `previous_day_admission_pediatric_covid_confirmed_<age>` | Previous-day confirmed pediatric admissions, one field per age suffix: `0_4`, `5_11`, `12_17`, and `unknown`. |
| `staffed_icu_pediatric_patients_confirmed_covid` | Pediatric ICU patients with confirmed COVID-19. |
| `total_ICU` | Derived by the collection code as adult plus pediatric confirmed ICU patients. |

## `CountyData/Vaccine.csv`

The file is described in the repository as vaccine series completion by recipient county of residence. It uses `Date`, county-name columns, and `Totals`. Values are counts reported by county, not population-adjusted rates. See the accompanying source file [`Vaccine Series Completion by Recipient County of Residence.csv`](./Vaccine%20Series%20Completion%20by%20Recipient%20County%20of%20Residence.csv) for the corresponding source export.
