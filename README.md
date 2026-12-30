# Children's productivity and pay, evidence from farm families in Malawi: replication package

Emmanuel Tolani, Technical University of Munich (emmanuel.tolani@tum.de)

Archived on Zenodo: [10.5281/zenodo.25804182](https://doi.org/10.5281/zenodo.25804182).

## Overview

The R scripts in this package reproduce all results from cleaned data. `Results/` holds the results reported in the paper; a run writes the same files to `output/`.

**The survey records and the map layers are not part of this package, because the terms of their providers do not allow passing them on.** The links below lead to the original files. `data/codebook.csv` describes every variable of the cleaned files that the scripts read.

## Data

| File in `data/` | Content |
|------------|----------------------------------------|
| `clean/farms.rds` | One row per farm and season: value of the harvest, area, days of children, adults and hired workers, household members by age, characteristics of the head, inputs |
| `clean/plots_est.rds` | One row per plot: harvest, area, crop, soil, inputs, days of work |
| `clean/plots_hired.rds` | One row per plot: days and daily pay of hired men, women and children |
| `clean/labour.rds` | One row per person, plot and task: days and hours of work |
| `clean/persons.rds` | One row per person: age, schooling, farm work, casual work and its pay |
| `clean/households.rds` | One row per household: district, interview date, weight, consumption, poverty, food security |
| `clean/children.rds` | One row per child aged 5-17: schooling and work |
| `clean/programmes.rds` | One row per household: cash transfer, public works, input coupons |
| `clean/price_index.csv` | Consumer prices by month |
| `clean/farm_counts.csv` | Farms with plots left out for lack of harvest value or area |
| `clean/corrections_*.csv` | Number of records corrected or left out by each rule of the data cleaning |
| `spatial/*.gpkg` | Districts, neighbouring countries and lakes for the map |
| `codebook.csv` | Every variable of the cleaned files |

The files in `data/clean/` ending in `.rds` and the map layers in `data/spatial/` have to be placed there before a run. The other files are included. The scripts that build the cleaned files from the original survey files are available from the author on request.

The surveys were carried out by the National Statistical Office of Malawi and can be downloaded after registration. Positions of households, places below the district and dates of birth are not in the cleaned files.

| Data | Source |
|----------------------------|--------------------------------------------------------------|
| Integrated Household Survey, cross-sections | World Bank Microdata Library: [2010/11](https://microdata.worldbank.org/index.php/catalog/1003), [2016/17](https://microdata.worldbank.org/index.php/catalog/2936), [2019/20](https://microdata.worldbank.org/index.php/catalog/3818), [2024/25](https://microdata.worldbank.org/index.php/catalog/8507) |
| Integrated Household Panel Survey | World Bank Microdata Library: [2010-2013](https://microdata.worldbank.org/index.php/catalog/2248), [2010-2019](https://microdata.worldbank.org/index.php/catalog/3819), [2024](https://microdata.worldbank.org/index.php/catalog/8520) |
| Consumer prices | [International Monetary Fund](https://data.imf.org/en/datasets/IMF.STA:CPI) through [DBnomics](https://db.nomics.world/IMF/CPI/M.MW.PCPI_IX) to April 2025, then [Reserve Bank of Malawi](https://www.rbm.mw/Statistics/InflationRates/) |
| Rainfall | [CHIRPS](https://www.chc.ucsb.edu/data/chirps) |
| Borders of the districts | [GADM 4.1](https://gadm.org/download_country.html) |
| Lakes and neighbouring countries | Natural Earth: [lakes](https://www.naturalearthdata.com/downloads/10m-physical-vectors/10m-lakes/), [countries](https://www.naturalearthdata.com/downloads/50m-cultural-vectors/50m-admin-0-countries-2/) |

## Software

Windows, R 4.5.2 and packages data.table 1.18.6.1, fixest 0.14.2, xgboost 3.2.1.1,
ranger 0.18.0, grf 2.6.1, ggplot2 4.0.3, patchwork 1.3.2, sf 1.1.2.
The run time was measured on the machine below.

| | Laptop |
|---|---|
| Processor | AMD Ryzen AI 5 PRO 340, 6 cores, 12 logical processors, 2.0 GHz (up to 4.8 GHz) |
| Memory | 32 GB DDR5-5600 (28 GB usable) |
| Drive | 2 TB |
| System | Windows 11 Enterprise LTSC 2024, R 4.5.2 |
| Full run | 12 min |

## Instructions

From the package root, run `Rscript run_all.R`. In PowerShell, `powershell -ExecutionPolicy Bypass -File run_all.ps1` does the same.
Both write one log per script to `logs/`. The scripts can also be run one by one in the order below with `Rscript code/<script>` from the package root.

## Scripts

| Script | What it does | Writes | Results in the paper |
|----------|--------------------|---------------|-------------|
| `01_theta.R` | Days of work and output with one more household member; a child's day in adult days | `output/estimates/` | Tables 3, 4, A2 and A6; Figure 3 |
| `02_theta_reported.R` | Estimates that take reported days as exact; children's days across plots; daily pay | `output/estimates/` | Tables 2, 7, A3, A5, A7 and A8 |
| `03_value.R` | Value of a child's day by crop and type of farm; harvest and poverty without children's work | `output/estimates/` | Tables A4, A8, A10 and A11; Figures 1 and 4 |
| `04_theta_ml.R` | Boosted trees and causal forest | `output/estimates/` | Tables 4 and A11; Figure 3 |
| `05_theta_controls.R` | A child's day in adult days with other controls | `output/estimates/` | Table 4 |
| `06_value_controls.R` | Value of the day and harvest with other controls | `output/estimates/` | Tables 3 and 6; Figure 3 |
| `07_farm_sample.R` | Description of the farms, hours of work | `output/estimates/` | Tables 1, 2 and 4 |
| `08_theta_rounds.R` | Without the panel round of 2019; rural farms only | `output/estimates/` | Table 4 |
| `09_theta_family.R` | Own children of the head | `output/estimates/` | Table 4 |
| `10_programmes.R` | Public programmes, children's farm work and harvests | `output/estimates/` | Table 10 |
| `11_compensation.R` | Need of each family, families covered by a payment, its cost, inflation | `output/estimates/` | Tables 9 and A9; Figure 5 |
| `12_sensitivity.R` | Other assumptions, strength of the instruments, family composition | `output/estimates/` | Tables 8 and A1 |
| `13_reporting_error.R` | Simulated errors in the reported days | `output/estimates/` | Table A2 |
| `14_productivity_pay.R` | Productivity and pay relative to adults, by day and by hour | `output/estimates/` | Tables 2 and 5; Figure 2 |
| `15_labour_market.R` | Family members and farm labour; value on the farm and local casual pay; casual work | `output/estimates/` | Tables 2, 3 and 7 |
| `16_tables.R` | Every table and every number in the text | `output/tables/` | All tables (`output/tables/latex/`); `numbers.tex` |
| `17_figures.R` | Figures | `output/figures/` | Figures 1-5 and A1 |

`code/00_setup.R` (paths and helpers) is sourced by every script, `code/00_functions_theta.R` (the estimators), `code/00_functions_programmes.R`,
`code/00_functions_tables.R` and `code/00_functions_figures.R` by the scripts that use them.
