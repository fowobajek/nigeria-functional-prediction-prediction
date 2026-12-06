# Adult functional difficulty in Nigeria, 2018 and 2024

This repository contains the R analysis and reconciliation code for the repeated cross-sectional analysis of six reported functional domains among de facto household members aged 15 years and older in the Nigeria Demographic and Health Surveys (NDHS). The two rounds use a fixed 2018 age–sex standard. The analysis reports design-based national and state estimates, threshold and domain contrasts, secondary associations and descriptive spatial smoothing.

## Inputs

Obtain authorised access to the Nigeria 2018 and 2024 household member (PR) SPSS recodes through [The DHS Program](https://dhsprogram.com/data/available-datasets.cfm). Within an input directory, place each extracted PR file under its corresponding year, for example `data/unpacked/2018/NGPR7BSV/NGPR7BFL.SAV` and `data/unpacked/2024/NGPR8BSV/NGPR8BFL.SAV`. Each year must contain exactly one PR survey file. Place the two wave-specific zipped DHS subnational boundary packages in `shape files/` under the same input directory. Their names must begin with `Nigeria 2018 DHS` and `Nigeria 2024 DHS`, respectively. The scripts use the 37 `shstate` areas in each package. Individual records and boundary files remain in the authorised analysis environment.

For the report comparison, save the [2018 report](https://dhsprogram.com/pubs/pdf/FR359/FR359.pdf) as `reports/FR359.pdf` and the [2024 report](https://dhsprogram.com/pubs/pdf/FR395/FR395.pdf) as `reports/FR395.pdf` inside the repository checkout.

## Software

The primary run used R 4.6.1, survey 4.5, data.table 1.18.6.1, haven 2.6.0, sf 1.1-3, spdep 1.4-3, INLA 26.08.07 and ggplot2 4.0.4. The code also uses tidyselect, jsonlite, ggrepel, svglite and ragg. Report extraction uses pdftools. Install INLA through [R-INLA](https://www.r-inla.org/download-install). Python 3 and its standard library generate the report benchmarks and editable table files. R needs Cairo graphics support.

## Running the analysis

From the repository root, set `DHS_PROJECT_ROOT` to the absolute path of the input directory. If inputs are in the checkout itself, the default is the current directory. Run the following in a fresh shell. The primary analysis writes its own output directory and refuses to replace a nonempty one.

```sh
Rscript R/01_disability.R --mode=audit --output=results/audit
Rscript R/01_disability.R --mode=run --bootstrap=1000 --spatial=true --output=results/primary
Rscript verification/prepare_report_text.R
python3 verification/extract_official_tables.py
Rscript verification/reconcile.R
python3 verification/extract_official_tables.py
Rscript verification/state_residence_sensitivity.R
Rscript verification/maps.R
```

The bootstrap argument records the configuration used by the shared entry point. The direct prevalence and change intervals in this study use the complex survey design and Taylor linearisation. The primary run requires the boundary packages for its maps. Its output includes design-based estimates, regression results and BYM2 and independent-area fits. Reconciliation checks compare report estimates with matching definitions and populations and assess state-level precision and influence. The residence analysis is post hoc. The final script draws maps of direct state estimates on a common scale with labels, confidence intervals and precision flags. Final graphics are written under `results/reconciliation/publication/`.

The main analysis and shared functions preserve the study code; the verification scripts use repository-relative paths for portability. Derived analysis objects and outputs, including internal identifiers or local path metadata, are kept outside version control.
