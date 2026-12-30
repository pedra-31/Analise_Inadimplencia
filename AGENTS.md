# Repository Guidelines

## Language, naming, and comments

- Write code, code comments and Markdown files in English. The user-facing guide that explains how to run scripts in `workflows/` may be written in Portuguese.
- Use `snake_case` for variable and function names in R and other code. Follow the existing numbered, descriptive lowercase `snake_case` filenames in `R/analysis/` (`01_series_setup.R` through `10_sarima_cross_validation.R`) when adding or modifying analysis stages.
- Keep documentation and comments concise, dataset-agnostic, and consistent with the code's actual behavior.
- Organize multi-step scripts in `R/` with numbered hierarchical topic banners:

```r
# ============================================================
# 1. MAJOR SECTION TITLE
# ============================================================

# ------------------------------------------------------------
# 1.1. Subsection title
# ------------------------------------------------------------
```

- Add concise explanatory inline comments for non-obvious logic and package-specific or less common `forecast` functions (such as `forecast::BoxCox.lambda()`, `forecast::InvBoxCox()`, `forecast::findfrequency()`, `forecast::ndiffs()` / `nsdiffs()`, `forecast::remainder()`, or `forecast::ets()` `"ZZN"` fallbacks for frequencies above 24).

## Project layout

- `workflows/` contains runnable entry points. Run these scripts from the repository root; they configure dataset-specific paths and parameters (`input_file`, `series_frequency`, `seasonal_frequency`, `boxcox_transformation`, `nonseasonal_differencing`, `test_ratio`, etc.) and source the shared analysis stages `01` through `10`. Keep shared object construction in `R/analysis/01_series_setup.R` rather than duplicating setup boilerplate across workflows. Explain workflow usage in the workflow guide, including required preparation scripts, input/output configuration, and run commands.
- `R/analysis/` contains the ordered, reusable 10-stage analysis pipeline sourced by workflows:
  - `01_series_setup.R`: validates workflow settings, builds the train/test split, creates shared raw and Box-Cox series objects once, resolves `seasonal_frequency` and differencing orders on training data, and derives shared cross-validation and future forecast horizons.
  - `02_full_series_overview.R`: visualizes and describes the full series and train/test split (including dual original and Box-Cox views when Box-Cox is active).
  - `03_stationarity_and_differencing.R`: runs STL remainder, ACF, PACF, differencing (`d = 1`, `d = 2`), and ADF/KPSS stationarity diagnostics strictly on the active training series (`train_series`).
  - `04_regression_model_analysis.R` to `10_sarima_cross_validation.R`: linear trend regression, initial model grids, and rolling-origin temporal cross-validation for ETS, ARIMA, and SARIMA.
- `R/utils/` contains shared helpers used by analysis stages and workflows (`boxcox_transform.R`, `seasonal_frequency.R`, `time_series_cv.R`, `plot_output.R`, `report_output.R`). Put plotting, reporting, transformations, temporal cross-validation, and similar reusable behavior here rather than duplicating it.
- `R/data/` and `R/visualization/` are reserved for future code dedicated to data handling and visualization, respectively. Use these locations when those responsibilities grow beyond shared utility functions.
- `tidymodels/` is the location for the future tidymodels implementation. Keep its scripts organized by responsibility and provide a corresponding runnable entry point in `workflows/` when it is ready to use.
- `scripts/preparation/` contains scripts that convert source files into analysis-ready datasets. Preparation scripts should read from `data/raw/` and write derived datasets to `data/processed/`.
- `data/raw/` contains input/source data and should not be overwritten by analysis. `data/processed/` contains prepared datasets and generated analysis outputs; these files are reproducible artifacts, not source code.

## Time-series evaluation, data leakage, and Box-Cox transformations

- Use the training series only to select, tune, and compare candidate models, including transformations (`boxcox_lambda`), seasonal periods, differencing orders, and model specifications. Cross-validation folds and internal holdout refinements must also be drawn only from training data.
- Do not use the full series or the final test series to choose a model, tune parameters, select transformations, or make other modeling decisions.
- Configure and apply Box-Cox transformations **once** in `01_series_setup.R` via `build_boxcox_series_bundle()` (estimating `lambda` strictly on `train_series_raw`). Downstream stages must consume the shared series objects (`train_series`, `test_series`, `train_series_raw`, `test_series_raw`, `full_series_raw`, `full_series_boxcox`) instead of calling `boxcox_transform_series()` repeatedly.
- When `boxcox_transformation` is `"auto"` or `"log"`, produce dual visualizations (the Box-Cox modeling scale and the original scale inverted via `forecast::InvBoxCox()`) in Stage `02` and Stages `05`–`10`, while keeping residual diagnostics, cross-validation metrics, and model comparison tables on the modeling scale.
- Preserve the final test set as an untouched holdout until model selection is complete. After the final model specification and `boxcox_lambda` have been fixed using only training data and evaluated once on the final test set, refit the fixed specification on the full series (`full_series_boxcox` when Box-Cox is active, otherwise `full_series_raw`) to generate post-selection future forecasts. If existing code violates these rules, correct it when working in the affected area.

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
