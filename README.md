# Time Series Analysis

## Project structure

- `workflows/`: entry points for BTC, default-risk, and website-visit analyses.
- `R/analysis/`: numbered scripts sourced by each workflow.
- `R/data/`, `R/visualization/`, and `R/utils/`: reserved for code dedicated to those responsibilities as the project grows.
- `scripts/preparation/`: scripts that convert raw files into processed data.
- `data/raw/` and `data/processed/`: source data and generated datasets/results.

## Run a workflow

Run commands from the repository root. Prepare the selected dataset first, when needed:

```powershell
Rscript scripts/preparation/prepare_btc.R
Rscript workflows/btc.R
```

For the other datasets, use `prepare_inadimplencia.R` with `workflows/inadimplencia.R`, or `prepare_webvisits.R` with `workflows/webvisits.R`.

Each workflow loads the shared analysis scripts in `R/analysis/` and writes generated results under `data/processed/`.

## Editing R files

Save every R source file as **UTF-8 without BOM**. R on this setup rejects UTF-8 files with a byte order mark before the first line. In PowerShell, use `[System.Text.UTF8Encoding]::new($false)` when writing files programmatically.

## Dependencies

Install the R packages `forecast`, `ggplot2`, `dplyr`, and `tseries` before running the workflows.


bug do tempo X; manter 2 visualizações X; tirar grafico da transformada; residuo no transformado, o resto na escala original X; graficos coloridos; wide format TESTES DE CV E BUSCA DE ARIMA E SARIMA X; SEM p q e d na tabela; Quebrar 01 em 2 X;