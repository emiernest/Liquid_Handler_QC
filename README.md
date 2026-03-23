# Liquid Handler — Dispensing QC Pipeline

A fluorescence-based data analysis pipeline for liquid handler qualification,
built in R using real-world compound management workflows.

## Project overview

This project simulates the QC monitoring pipeline used to validate dispensing
performance of a liquid handler in a pharmaceutical compound
management environment.

The pipeline covers three stages:
1. **Data cleaning** — blank subtraction, well validation, Hampel outlier detection
2. **Data analysis** — accuracy (inaccuracy %), precision (CV%), volume estimation
3. **Data visualisation** — trend plots (inaccuracy & precision over time), inaccuracy vs precision scatter, and plate heatmaps

## Repository structure

```
Tecan-QC/
├── data/input/        # Input CSV files (not included — see Data section)
├── output/
│   ├── plots/         # Generated visualisations
│   └── tables/        # Intermediate and final CSV outputs
└── scripts/
    ├── 01_data_cleaning.R
    ├── 02_data_analysis.R
    └── 03_data_visualization.R
```

## How to run

Run the scripts in order from the project root directory:

```r
source("scripts/01_data_cleaning.R")
source("scripts/02_data_analysis.R")
source("scripts/03_data_visualization.R")
```

## Dependencies

```r
install.packages(c("data.table", "ggplot2"))
```

## Data

Input data is not included in this repository.
The pipeline expects CSV files in `data/input/` with the following columns:

| Column     | Description                        |
|------------|------------------------------------|
| Barcode    | Unique plate identifier            |
| Date       | Run date (format: YYYYMMDD)        |
| Well       | Well position (e.g. A1, B12)       |
| Plate_Type | 96 or 384                          |
| Type       | Blank / Standard / Sample          |
| RFU        | Raw fluorescence units             |

## Author

Emiliano Cuadrado Rodríguez
[linkedin.com/in/emiliano-cuadrado-rodriguez](https://linkedin.com/in/emiliano-cuadrado-rodriguez)
