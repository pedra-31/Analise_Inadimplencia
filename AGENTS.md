# Repository Guidelines

## Language and naming

- Write code, code comments and Markdown files in English. The user-facing guide that explains how to run scripts in `workflows/` may be written in Portuguese.
- Use `snake_case` for variable names in R and other code. Follow the existing numbered, descriptive filenames in `R/analysis/` when adding analysis stages.
- Keep documentation and comments concise and consistent with the code's actual behavior.

## Project layout

- `workflows/` contains runnable entry points. Run these scripts from the repository root; they configure a dataset and source the shared analysis scripts. Explain workflow usage here in the workflow guide, including required preparation scripts, input/output configuration, and run commands.
- `R/analysis/` contains the ordered, reusable analysis stages sourced by workflows. Keep dataset-specific paths and settings in the workflow rather than duplicating them in analysis stages.
- `R/utils/` contains shared helpers used by analysis stages and workflows. Put plotting, reporting, transformations, temporal cross-validation, and similar reusable behavior here rather than duplicating it.
- `R/data/` and `R/visualization/` are reserved for future code dedicated to data handling and visualization, respectively. Use these locations when those responsibilities grow beyond shared utility functions.
- `tidymodels/` is the location for the future tidymodels implementation. Keep its scripts organized by responsibility and provide a corresponding runnable entry point in `workflows/` when it is ready to use.
- `scripts/preparation/` contains scripts that convert source files into analysis-ready datasets. Preparation scripts should read from `data/raw/` and write derived datasets to `data/processed/`.
- `data/raw/` contains input/source data and should not be overwritten by analysis. `data/processed/` contains prepared datasets and generated analysis outputs; these files are reproducible artifacts, not source code.

## Time-series evaluation and data leakage

- Use the training series only to select, tune, and compare candidate models, including transformations and model settings. Cross-validation folds must also be drawn only from training data.
- Do not use the full series or the final test series to choose a model, tune parameters, select transformations, or make other modeling decisions.
- The full series and final test series may be used for plots. After the final model and all its settings have been fixed using only the training series, the test series may be used for the final evaluation; the full series may be used for post-selection reporting or analysis at that point.
- Preserve the final test set as an untouched holdout until model selection is complete. If existing code violates this rule, do not copy that behavior into new or modified code; correct it when working in the affected area.

## R source files

- Save every R source file as **UTF-8 without BOM**. R on this setup rejects UTF-8 files with a byte order mark before the first line. In PowerShell, use `[System.Text.UTF8Encoding]::new($false)` when writing files programmatically.
- Keep file paths relative to the repository root because workflows are intended to run from there.
- Use the existing explicit input validation and clear error messages when extending preparation or workflow scripts.

## Running workflows

Run commands from the repository root. Prepare the selected dataset first when needed, then run the matching workflow. For example:

```powershell
Rscript scripts/preparation/prepare_btc.R
Rscript workflows/btc.R
```

Other dataset workflows and preparation scripts follow the same pairing pattern. Workflows write generated results under `data/processed/`. Install the packages listed in `README.md` before running the existing R workflows.
