# Data sources and required inputs

This repository contains analysis code and documentation. Study input data, saved practice-level datasets, bootstrap draws and geographic caches are not included. The data sources are identified in the manuscript, particularly Methods, “Data sources and measures”, and Supplementary Table S1a.

## Manuscript source

**Beyond regional averages: a cross-sectional ecological study of cardiovascular prevention inequalities and priorities in England**, clean working manuscript and supplementary appendix, checked on 18 December 2026. The repository citation should be updated when the article's final citation is available.

The descriptive study covers 254 practices in NHS Surrey Heartlands and NHS Sussex, with 3,003,422 registered patients. The prioritisation sample excludes the university practice; the common regression sample also excludes Brighton Station Health Centre and requires complete covariates. The code retains these study-specific rules.

## Source datasets

| Source | Information used | Period or version recorded in the manuscript |
| --- | --- | --- |
| OHID Fingertips primary-care profile | Practice-level cardiovascular prevalence, blood-pressure management, life expectancy, age, ethnicity and contextual indicators; long-form counts and denominators where available | Indicator-specific periods below |
| NHS England GP Attribution Dataset / GP registration LSOA data | Registered practice populations and their residential LSOA distributions | April 2026 is listed for list size in Table S1a; registered-patient geography was downloaded on 8 May 2026 |
| English Index of Multiple Deprivation | LSOA deprivation scores and national deprivation fifths | IMD 2025 |
| GP Patient Survey, accessed through Fingertips | Reported long-standing conditions, mental-health problems, caring, unemployment and learning disability | 2024 |

The final download date is an access date, not the observation period. Table S1a does not give a confirmed download date for every Fingertips indicator; the geography date should not be assigned to those indicators.

## Indicator definitions from Supplementary Table S1a

| Indicator | Definition or analytical use | Source and period |
| --- | --- | --- |
| Mean IMD score | Population-weighted mean of LSOA IMD 2025 scores across registered patients | NHS England GP registration LSOA data + IMD 2025 |
| Core20 patient share | Registered patients in the nationally most deprived 20% of LSOAs (%) | NHS England GP registration LSOA data + IMD 2025 |
| Hypertension prevalence | QOF recorded hypertension prevalence | Fingertips 219; QOF 2024/25 |
| Hypertension treated to target | Patients aged 18+ with GP-recorded hypertension whose latest BP reading in the preceding 12 months met the age- and setting-specific threshold: clinic, <=140/90 mmHg at ages <=79 and <=150/90 at ages 80+; home/ambulatory, <=135/85 and <=145/85, respectively. | Fingertips 94140, 2025 |
| Hypertension recent BP reading | Patients aged 18+ with GP-recorded hypertension with a BP reading recorded in the preceding 12 months (%) | Fingertips 94138, 2025 |
| BP recorded in 45+ | Patients aged 45+ with a recorded BP reading in the preceding five years; source denominator includes personalised care adjustments (%) | Fingertips 91262; QOF 2024/25 |
| QRISK lipid therapy | Patients aged 18+ without recorded CVD, with a recorded QRISK score >=20% at least three months before the audit end date, prescribed lipid-lowering therapy in the preceding six months (%) | Fingertips 94141, 2025 |
| Recorded morbidity | CHD, stroke/TIA, heart failure and diabetes prevalence; age-structure residualised for the burden score | Fingertips 273, 212, 262 and 241; QOF 2024/25 |
| Life expectancy | Female and male practice-level estimates; arithmetic mean for descriptive outcomes, with separately standardised negative estimates averaged for the burden component | Fingertips 650; 2019–2023 |
| List size, age, ethnicity, LTC | Practice structure and covariates | Age: 93468 (2025); ethnicity: 1679 (2025); LTC: 94118 (2024); list size: GP attribution April 2026 |

The contextual-measure identifiers supplied in the Table S1a note are:

| Indicator | Fingertips ID | Period | Interpretation |
| --- | --- | --- | --- |
| Long-standing health condition | 94118 | 2024 | Percentage of survey respondents |
| Long-term mental-health problem | 93444 | 2024 | Percentage of survey respondents |
| Caring responsibilities | 352 | 2024 | Percentage of survey respondents |
| Unemployment | 354 | 2024 | Percentage of survey respondents |
| Learning disability | 93443 | 2024 | Percentage of survey respondents |

These percentages do not use the whole registered practice list as their denominator. Detailed age sensitivities use under-18, 65–74, 75–84 and 85+ proportions; intermediate bands are calculated from the available cumulative percentages. Table S1a groups the age indicators rather than specifying a separate identifier for every band.

The practice-level hypertension prevalence measure is recorded prevalence. It is not an estimate of undiagnosed hypertension. The life-expectancy observation window is 2019–2023; female and male estimates are combined as described in the manuscript.

## Preparing the inputs

The code expects the three local inputs described in `data/README.md`. They are prepared analysis inputs, not three interchangeable downloads from the public sources. To use the study code, obtain the relevant source releases, preserve indicator IDs, ages, sexes and periods, and assemble the required workbook layouts and practice-deprivation columns. Retain source metadata and missing values.

For practice deprivation, link registered-patient residential LSOA distributions to IMD 2025, calculate the patient-weighted mean IMD score and the percentage in the nationally most deprived fifth, and retain the practice list size. The upstream preparation script and full lookup/version provenance are not included in this repository. The current analysis scripts start from the prepared deprivation file, so the manuscript description alone does not supply a complete executable reconstruction of that input.

No row-level data or numerical input snapshot is distributed here. The runner generates its own analysis results from the three prepared local inputs, without a reference archive. Export-only and sensitivity-only modes use a selected previous local run. New downloads may differ from the source versions used for the article. Input preparation, including the derived deprivation file, is still required; this repository does not automate that upstream work.

## Supplementary map

The map script identifies its external services directly: NHS ODS practice-directory data, postcode coordinates obtained through postcodes.io, ONS July 2022 ICB boundaries, official IMD 2025 and LSOA geometry from the MMO ArcGIS service. Its geographic cache is omitted and the map is disabled by default. Enable it in `config.R` with a local cache or online retrieval. Map inputs are distinct from the registered-patient residential distributions used to calculate deprivation. The map script retains geographic source attribution.

## Draft data availability wording

“This study used publicly available, aggregate practice-level and neighbourhood data. Data sources, indicator definitions and observation periods are reported in Supplementary Table S1a. The analysis code and documentation identifying the required inputs are available at [repository citation]. Source data are available from the original providers and are not redistributed with the code.”

Replace the repository placeholder only after deposit. This statement describes code and source documentation availability. The scripts require prepared local inputs and do not automate upstream data assembly.
