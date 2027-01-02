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

- `workflows/` contains runnable entry points. Run these scripts from the repository root; they configure dataset-specific paths and parameters (`input_file`, `date_column`, `date_granularity`, `seasonal_frequency`, `boxcox_transformation`, `arima_differencing`, `seasonal_differencing`, `sarima_differencing`, `test_ratio`, `future_horizon`, etc.) and source the shared analysis stages `01` through `10`. Keep shared object construction in `R/analysis/01_series_setup.R` rather than duplicating setup boilerplate across workflows.
  - `seasonal_frequency` is the sole `ts` modeling frequency (e.g., `7` on daily series with weekly seasonality, `12` on monthly series, or `-1` for automatic training-only estimation); calendar timestamps are stored separately in companion `Date` vectors (`full_dates`, `train_dates`, `test_dates`, `future_dates`).
  - `future_horizon = -1L` applies calendar-aware defaults (`60L` for `"daily"`, `12L` for `"monthly"`, and `2L * seasonal_frequency` otherwise); any positive integer explicitly overrides the forecast horizon.
- `R/analysis/` contains the ordered, reusable 10-stage analysis pipeline sourced by workflows:
  - `01_series_setup.R`: validates workflow settings and calendar dates, splits raw vectors and `Date` indices into training and holdout test sets, resolves `seasonal_frequency` on raw training values, builds `ts(..., frequency = seasonal_frequency)`, creates the one-time Box-Cox series bundle, estimates post-Box-Cox ARIMA and SARIMA differencing orders on training data, and derives shared cross-validation and future forecast horizons.
  - `02_full_series_overview.R`: visualizes and describes the full series and train/test split over calendar dates (including dual original and Box-Cox views when Box-Cox is active).
  - `03_stationarity_and_differencing.R`: runs STL remainder, ACF, PACF, non-seasonal differencing (`d = 1`, `d = 2`), seasonal differencing (`D = 1`, `lag = seasonal_frequency`), and ADF/KPSS stationarity diagnostics strictly on the active post-Box-Cox training series (`train_series`).
  - `04_regression_model_analysis.R` to `10_sarima_cross_validation.R`: linear trend regression, initial model grids, and rolling-origin temporal cross-validation for ETS, ARIMA, and SARIMA.
- `R/utils/` contains shared helpers used by analysis stages and workflows (`boxcox_transform.R`, `seasonal_frequency.R`, `time_series_cv.R`, `plot_output.R`, `report_output.R`). Put reporting, transformations, temporal cross-validation, and similar reusable behavior here rather than duplicating it.
- `R/visualization/` contains calendar-indexed `ggplot2` plotting helpers (`time_series_plots.R`: `plot_dated_series()`, `plot_dated_split()`, `plot_seasonal_cycle()`, `plot_dated_stl()`, `plot_dated_holdout_forecast()`, `plot_dated_future_forecast()`) mapping `ts` values, STL components, and `forecast` intervals onto `Date` axes via `ggplot2::scale_x_date()`. `R/data/` remains reserved for dedicated data-handling extensions.
- `tidymodels/` is the location for the future tidymodels implementation. Keep its scripts organized by responsibility and provide a corresponding runnable entry point in `workflows/` when it is ready to use.
- `scripts/preparation/` contains scripts that convert source files into analysis-ready datasets. Preparation scripts should read from `data/raw/` and write derived datasets to `data/processed/`.
- `data/raw/` contains input/source data and should not be overwritten by analysis. `data/processed/` contains prepared datasets and generated analysis outputs; these files are reproducible artifacts, not source code.

## Time-series evaluation, data leakage, Box-Cox, and differencing

- Use the training series only to select, tune, and compare candidate models, including transformations (`boxcox_lambda`), seasonal periods, differencing orders, and model specifications. Cross-validation folds and internal holdout refinements must also be drawn only from training data.
- Do not use the full series or the final test series to choose a model, tune parameters, select transformations, or make other modeling decisions.
- Configure and apply Box-Cox transformations **once** in `01_series_setup.R` via `build_boxcox_series_bundle()` (estimating `lambda` strictly on `train_series_raw`) **before** any differencing or unit-root testing. Downstream stages must consume the shared series objects (`train_series`, `test_series`, `train_series_raw`, `test_series_raw`, `full_series_raw`, `full_series_boxcox`) instead of calling `boxcox_transform_series()` repeatedly.
- Estimate differencing orders **after** Box-Cox on `train_series`, separately for ARIMA and SARIMA:
  - **ARIMA (`07`–`08`)**: `arima_d_order` is estimated directly on `train_series` via `forecast::ndiffs()` (unless forced via `arima_differencing >= 0`).
  - **SARIMA (`09`–`10`)**: `seasonal_d_order` ($D$) is estimated first at `seasonal_frequency` via `forecast::nsdiffs(train_series)`; `train_series` is seasonally differenced at `lag = seasonal_frequency` when $D > 0$; and `sarima_d_order` ($d$) is then estimated via `forecast::ndiffs()` on that seasonally differenced series to avoid over-differencing (unless forced via `seasonal_differencing` / `sarima_differencing >= 0`).
- When `boxcox_transformation` is `"auto"` or `"log"`, produce dual visualizations (the Box-Cox modeling scale and the original scale inverted via `forecast::InvBoxCox()`) in Stage `02` and Stages `05`–`10`, while keeping residual diagnostics, cross-validation metrics, and model comparison tables on the modeling scale.
- Preserve the final test set as an untouched holdout until model selection is complete. After the final model specification and `boxcox_lambda` have been fixed using only training data and evaluated once on the final test set, refit the fixed specification on the full series (`full_series_boxcox` when Box-Cox is active, otherwise `full_series_raw`) to generate post-selection future forecasts only in the cross-validation stages (`06`, `08`, and `10`), never in the pre-CV initial analysis stages (`05`, `07`, and `09`). If existing code violates these rules, correct it when working in the affected area.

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
