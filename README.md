# Cardiovascular prevention inequalities in Surrey and Sussex

R analysis code accompanying *Beyond regional averages: a cross-sectional ecological study of cardiovascular prevention inequalities and priorities in England*.

The scripts cover descriptive and inequality analyses, the burden–prevention framework, treatment models, classification uncertainty and sensitivity analyses. Study input data are not included. Sources, periods, indicator definitions and required formats are described in `docs/DATA_SOURCES.md` and `data/README.md`.

## Check the code

Use R 4.3 or later. From a terminal in the project folder:

```sh
Rscript --vanilla tests/test_runner.R
Rscript --vanilla run_analysis.R --mode=check
```

The tests use temporary synthetic files. They check the runner and output collection, and do not fit the study models. `check` parses the R scripts, validates the output metadata and reports local data and package availability. It can run without study data or the analysis packages; success does not mean those inputs and packages are available for a full run. GitHub Actions runs these checks on each push.

## Run the study

Prepare the three local inputs described in `data/README.md` and install the packages listed in `docs/dependencies.csv`. The successful study reproduction used R 4.6.2 and PHEindicatormethods 2.1.1; that package version is required for the inequality calculations. The recorded session is in `docs/reproduced_sessionInfo.txt`.

```sh
Rscript --vanilla run_analysis.R --mode=full --run-name=full
```

`full` reads the prepared inputs, calculates the primary and sensitivity results, formats the tables and figures, and collects them under `outputs/full/manuscript/`. It requires no archived reference results. Existing run folders are not overwritten.

The default excludes supplementary Figure S2, which uses separate geographic inputs. Its omission is recorded in the output index. The other 35 numbered items remain required. To generate the map, set `include_map = TRUE` in `config.R` and either supply the local map cache or enable online retrieval with `allow_downloads = TRUE`. Current online data can differ from the study versions. Missing offline map inputs stop preflight before models run.

The primary bootstraps use 1,000 replicates and sensitivity analyses use 5,000. Inequality calculations use one million repetitions, with a separate identity/logit diagnostic. Model specifications, scores and seeds are retained from the reproduced analysis.

## Reuse a completed local run

To reformat results without repeating the models or bootstraps:

```sh
Rscript --vanilla run_analysis.R --mode=exports --input-run=full --run-name=exports
```

To repeat only the sensitivity analyses from that run:

```sh
Rscript --vanilla run_analysis.R --mode=sensitivities --input-run=full --run-name=sensitivity_repeat
```

`--input-run` names a folder under `outputs/` and defaults to `full`. `--run-name` names the new output folder. Export-only operation uses the primary and sensitivity results in the chosen input run. It does not require raw workbooks or a separate reference archive.

For a previously completed `fullcheck2` run, put its existing folder under this project's `outputs/`, then use:

```sh
Rscript --vanilla run_analysis.R --mode=exports --input-run=fullcheck2 --run-name=release_exports
```

## Data and adaptation

Original providers remain the route to the source data. Public downloads require preparation before they match the workbook layouts and derived deprivation file used here. The upstream deprivation preparation is outside these scripts; the source guide describes the patient-weighting method and this limitation. This is reproducible analysis from prepared inputs, rather than an automated download-and-rebuild pipeline.

The count checks, exclusions, geographic labels and thresholds are specific to the study. Review them when adapting the code. Input checksums are recorded during preflight; `verify_study_checksums = TRUE` optionally requires exact matches to the study files. The default allows independently prepared inputs, while retaining the study's sample and model checks.

## Project structure

| Location | Purpose |
| --- | --- |
| `run_analysis.R`, `config.R` | Running order and paths |
| `R/01_primary.R` | Input assembly, descriptive results, inequalities, classification and primary bootstraps |
| `R/02_supplementary.R` | Supplementary contextual and model analyses |
| `R/03_inequality_validation.R` | Inequality validation |
| `R/04_sensitivity.R` | Targeting comparisons, model and uncertainty sensitivities |
| `R/05_publication_exports.R` | Table and figure formatting |
| `R/06_map.R` | Supplementary map |
| `R/07_collect_outputs.R`, `R/preflight.R` | Output collection and file checks |
| `authored_tables/` | Four authored manuscript tables, separate from calculated results |
| `docs/output_map.csv`, `docs/manuscript_notes.csv` | Numbering, notes and legends for the 36 manuscript items |
| `tests/test_runner.R` | Base-R tests of the runner using synthetic files |

## Release status

This is a release candidate for https://github.com/JenHarrisResearch/cvd-prevention-inequalities. The earlier full study run was reproduced and compared with the manuscript. The analytical scripts are unchanged from the cleaned edition; this edition changes orchestration, preflight and output collection. The author subsequently ran the corrected runner tests, the syntax/metadata check and an export check from the completed fullcheck2 results successfully on macOS. The export check created 18 formatted tables and four figures. These checks reused existing analysis results and did not repeat models or bootstraps. Checks are recorded in `docs/release_checks.json`.

See `docs/GITHUB_ZENODO.md` for the publication steps. The code citation credits Jenny Harris and Christian Heiss on behalf of the Surrey and Sussex CVD inequalities team. Data and generated local outputs are excluded from Git by `.gitignore`.

## Licence

The code and accompanying documentation are available under the [MIT licence](LICENSE). Third-party source datasets retain their own terms.
