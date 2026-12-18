# Release candidate, 18 December 2026

The runner now starts a full analysis from prepared local inputs. Preflight checks source code, output metadata, input availability and packages without requiring archived reference results. Export and sensitivity modes select an existing local run using `--input-run`.

The map is optional and disabled by default. Its omission is recorded in the output index. All other mapped outputs remain mandatory. Offline map inputs are checked before models run.

The six analytical, inequality, export and map scripts are unchanged from the preceding cleaned edition. The changes are limited to orchestration, configuration, preflight, output collection, tests and documentation. No models or bootstraps have been repeated in this preparation environment.

Synthetic tests and a GitHub Actions workflow are included. The author ran the corrected tests, syntax/metadata check and real export check successfully on macOS. The export check reused fullcheck2 results and created 18 formatted tables and four figures without repeating models or bootstraps.

The earlier manuscript comparison identified two display points to check: the Table 1 median treatment rate is 70.55% before rounding, displayed as 70.6% in Word and 70.5% by the current formatter; the final Table S10b coefficient heading should be B. Underlying numerical values are unchanged. Figure S3 percentage facet labels were corrected in the preceding cleaned edition.

Source datasets, numerical input snapshots, saved practice-level results and geographic caches are not included. Source documentation follows the manuscript and Supplementary Table S1a. The upstream preparation of the derived deprivation file remains outside these analysis scripts.

The first macOS runner test exposed Rscript encoding spaces in its --file argument as ~+~. Path resolution now decodes these markers when the original path does not exist. The synthetic fixture retains spaces to check this case and the corrected tests passed. Statistical scripts are unchanged.
