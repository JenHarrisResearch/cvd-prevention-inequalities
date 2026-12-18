# Required local inputs

Study input data are not included. The manuscript and Supplementary Table S1a identify the sources, definitions and periods; `docs/DATA_SOURCES.md` collects those details.

| Filename | Required structure |
| --- | --- |
| `Copy of CVD fingertips data.xlsx` | Prepared wide workbook. Yellow, Orange and Blue have two header rows; Purple has three. The first five columns identify row type, practice code, practice name, ICB code and ICB name. `R/01_primary.R` specifies indicator column names and order. |
| `CVD Raw data.xlsx` | Long-format Fingertips workbook with indicator IDs, practices, age/sex groups, periods, published values, counts and denominators. `read_long()` matches the required indicator IDs and groups. |
| `practice_deprivation` | CSV without an extension. Required columns: `PRACTICE_CODE`, `list_size`, `imd_mean`, `pct_top_quintile`. One row per practice; percentages are on a 0–100 scale. |

The deprivation file is derived from registered-patient residential LSOA distributions and IMD 2025. Its upstream assembly is outside the analysis scripts. The geography download date in the supplement is 8 May 2026; Table S1a lists April 2026 for list size. Download dates and observation periods are distinct.

Full mode starts from these three prepared inputs and generates its own results. No saved reference results are required. Export-only and sensitivity-only modes read results generated locally by a previous run, selected with `--input-run`.

The map is disabled by default. To include it, configure `include_map`, `map_cache_dir` and `allow_downloads` in `config.R`. Local cache files or downloaded geographic inputs remain excluded from the repository.
