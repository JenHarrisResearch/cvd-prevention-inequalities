# GitHub and Zenodo publication steps

## 1. Check this candidate locally

Keep the original working analysis folder intact. Extract this release candidate into a new local folder outside OneDrive. Open Terminal in that folder and run:

```sh
Rscript --vanilla tests/test_runner.R
Rscript --vanilla run_analysis.R --mode=check
```

The first command tests the runner with synthetic files, without bootstraps or study data. The second checks code and metadata and reports missing local inputs and dependencies. A result of 0/3 prepared inputs is expected in a code-only folder.

For a real export check, copy the existing completed `fullcheck2` folder into `outputs/` in this new project. The resulting path should be `outputs/fullcheck2/primary/`, with `sensitivity/` alongside it. Run:

```sh
Rscript --vanilla run_analysis.R --mode=exports --input-run=fullcheck2 --run-name=release_exports
```

This uses the existing results and does not repeat models or bootstraps. With the map disabled, the output index should report 35 collected items and one explicitly omitted map. These local results remain outside Git.

## 2. Create a private GitHub repository

Suggested name: `cvd-prevention-inequalities`.

Suggested description: “R analysis code for the Surrey and Sussex ecological study of cardiovascular prevention inequalities and practice-level prioritisation.”

Create the repository at https://github.com/new and select Private while the checks and metadata are being finalised. The package includes a README and .gitignore. Extract the ZIP and upload the files and folders inside it, rather than uploading the ZIP or nesting the whole project inside an extra directory. The repository root should show `run_analysis.R`, `config.R`, `README.md`, `R/`, `docs/` and `tests/`.

GitHub's browser upload accepts files and folders, but hidden dotfiles need care on a Mac. Press Command–Shift–full stop in Finder to reveal `.gitignore` and `.github/`; include both in the upload. GitHub Desktop is an alternative that includes them automatically. The `.github/workflows/check.yml` file runs the synthetic tests and code-only checks in GitHub Actions. Check for a successful run under the Actions tab.

The browser uploader does not apply .gitignore to files dragged into it. Upload only this code-only package. Do not drag a local data folder, a completed run, the full working archive or any generated outputs into the browser uploader.

Official guide: https://docs.github.com/en/repositories/working-with-files/managing-files/adding-a-file-to-a-repository

## 3. Finalise attribution and licence

`CITATION.cff` currently credits the Surrey and Sussex CVD inequalities team as a group. Confirm whether the software citation should name individual contributors before release. Add the GitHub URL when it exists. Do not add a DOI or article publication details before they have been assigned.

MIT is a suggested code licence if the intended permission is for others to use, modify and redistribute the code while retaining its copyright and licence notice. The applicable code copyright holder still needs to be confirmed. Add the selected licence using GitHub's licence template before making the code available for reuse. The code licence does not license third-party source datasets. No licence is selected automatically in this candidate.

Official guides:

- https://docs.github.com/en/repositories/managing-your-repositorys-settings-and-features/customizing-your-repository/about-citation-files
- https://choosealicense.com/licenses/mit/

## 4. Make the repository public and link Zenodo

After the checks pass and the citation and licence are agreed, make the repository public. In Zenodo, connect the GitHub account, open the GitHub integration page, click Sync now if needed, and enable this repository. Enable the integration before publishing the first GitHub release.

Official guide: https://help.zenodo.org/docs/vcs/enable-repository/

## 5. Publish a versioned release

Update `CITATION.cff` from `1.0.0-rc1` to `1.0.0` and add the real release date. Create a GitHub release tagged `v1.0.0`, titled “Code accompanying the Surrey and Sussex CVD prevention inequalities study”. Zenodo then processes the release and assigns its DOI. Check the archived files and metadata after processing.

Suggested release description:

“Analysis code for the Surrey and Sussex ecological study, including the primary analyses, targeting comparisons, uncertainty analyses and publication exports. Input data are not included. Data sources and required input formats are documented. The supplementary geographic map requires separate inputs and is disabled by default.”

Official guide: https://help.zenodo.org/docs/vcs/archive-software/vcs-upload/

## 6. Add the final citation to the manuscript

Use the DOI identifying the archived code version accompanying the submission. Replace the repository placeholder in the data/code availability statement with the real URL and DOI. Keep the raw data and completed study runs privately for your own records. Later substantive code changes should receive a new versioned release.
