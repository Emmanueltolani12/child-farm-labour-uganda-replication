# The Cost of Ending Child Farm Labour in Uganda: Losses and Compensation Rules

Replication package. Emmanuel Tolani, Technical University of Munich (emmanuel.tolani@tum.de)

The code runs on the cleaned data and reproduces all results of the paper.

## How to run

1. Install R (4.5.2 was used) and the packages `data.table`, `fixest`, `ggplot2`, `patchwork` and `sf`.
2. Run `Rscript run_all.R` or open the file in RStudio and click "Source". It takes about four minutes.

## Folders

| Folder | Content |
|---|---|
| `code` | scripts, numbered in the order in which they run |
| `data/clean` | place for the cleaned survey data (sources below) |
| `data/spatial` | place for the map layers (sources below) |
| `data/codebook.csv` | description of every variable |
| `output/tables` | results as CSV files, `tex/` holds the tables of the paper, `numbers.tex` the numbers in the text |
| `output/figures` | figures as PDF and PNG |
| `output/logs` | messages of the scripts |

## Scripts

`run_all.R` runs the scripts in this order and stops if one of them fails.

| Script | What it does | Results |
|---|---|---|
| `00_settings.R` | folders, prices, groups of crops and helper functions, read by all other scripts | |
| `00_model.R` | equations for pay and harvest, value of the work on each plot, comparison of payments; read by 01, 02, 08 and 09 | |
| `01_wages_and_productivity.R` | value of a day of a child relative to a day of a man | Tables 3, A5, A6 |
| `02_value_by_crop.R` | work of children by crop, value of this work | Tables 2, 4, Figure 1 |
| `03_labour_demand.R` | children and hired workers | Tables 7, A10 |
| `04_school_calendar.R` | farm work in term, holiday and closure 2019/20, siblings, return to schooling | Tables 8, 9, A11, A12, A18, Figure 3 |
| `05_panel_children.R` | the same children over time | Tables 8-10, A13-A15, Figure 3 |
| `06_crop_areas.R` | schooling in areas with cash crops, check of the crop map | Tables 8, A4, A16, A17 |
| `07_costs.R` | value of a year of work and break-even delay in school | Table A18, Figure A2 |
| `08_transfers.R` | loss of each household, payment rules with and without hired workers, wage subsidy, other assumptions | Tables 5, 6, A7, A9, Figure 2 |
| `09_bootstrap.R` | intervals from 999 bootstrap samples of villages | Tables 4-6 |
| `10_tables.R` | all tables and the numbers in the text, also Tables 1, A1, A2, A3, A8 | |
| `11_figures.R` | all figures, also Figure A1 | |

## Files of the tables and figures

| Paper | File in `output/tables/tex` | Paper | File in `output/tables/tex` |
|---|---|---|---|
| Table 1 | `tab_sample.tex` | Table A5 | `tab_wages.tex` |
| Table 2 | `tab_crops.tex` | Table A6 | `tab_value_alt.tex` |
| Table 3 | `tab_value.tex` | Table A7 | `tab_amounts.tex` |
| Table 4 | `tab_cost.tex` | Table A8 | `tab_studies.tex` |
| Table 5 | `tab_transfer.tex` | Table A9 | `tab_sensitivity.tex` |
| Table 6 | `tab_rules.tex` | Table A10 | `tab_labour_alt.tex` |
| Table 7 | `tab_labour.tex` | Table A11 | `tab_balance.tex` |
| Table 8 | `tab_calendar.tex` | Table A12 | `tab_calendar_alt.tex` |
| Table 9 | `tab_children.tex` | Table A13 | `tab_panel_calendar.tex` |
| Table 10 | `tab_progress.tex` | Table A14 | `tab_days.tex` |
| Table A1 | `tab_sources.tex` | Table A15 | `tab_later.tex` |
| Table A2 | `tab_cleaning.tex` | Table A16 | `tab_areas.tex` |
| Table A3 | `tab_spatial.tex` | Table A17 | `tab_areas_alt.tex` |
| Table A4 | `tab_cropmap.tex` | Table A18 | `tab_breakeven.tex` |

| Paper | File in `output/figures` |
|---|---|
| Figure 1 | `fig1_who_works` |
| Figure 2 | `fig2_transfers` |
| Figure 3 | `fig3_calendar` |
| Figure A1 | `figA1_maps` |
| Figure A2 | `figA2_delay` |

## Data

| Data | Source |
|---|---|
| Uganda National Panel Survey 2010-2020 | World Bank Microdata Library: [2010/11](https://microdata.worldbank.org/index.php/catalog/2166), [2011/12](https://microdata.worldbank.org/index.php/catalog/2059), [2013/14](https://microdata.worldbank.org/index.php/catalog/2663), [2015/16](https://microdata.worldbank.org/index.php/catalog/3460), [2018/19](https://microdata.worldbank.org/index.php/catalog/3795), [2019/20](https://microdata.worldbank.org/index.php/catalog/3902) |
| Uganda National Household Survey 2019/20, full sample | requested from the [Uganda Bureau of Statistics](https://microdata.ubos.org:7070/index.php/catalog/82) |
| Demographic and Health Surveys 2000-2016 | [DHS Program](https://dhsprogram.com/data/available-datasets.cfm) |
| Crop map | [MapSPAM 2017](https://doi.org/10.7910/DVN/FSSKBW) |
| Travel time, terrain, soil, rainfall, population | see Table A3 of the paper |
| Borders of the regions | geoBoundaries |

- Households and persons have new numbers. The original survey codes and all positions of households and villages were removed.
- The four files `cleaning_log_*.csv` in `data/clean` list the corrections to the data (Table A2). `harvest_check.csv` compares the harvest values with the harmonised LSMS data of Bentze and Wollburg (2025).
