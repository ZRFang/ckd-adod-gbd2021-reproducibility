# Reproducibility package for CKD-ADOD GBD 2021 comparative analysis

This repository contains the code, public-source data extracts, processed outputs, figure source data, and final table exports used for the manuscript:

**Divergent global burden patterns of chronic kidney disease and Alzheimer's disease and other dementias among adults aged 40 years and older, 1990-2021: a comparative analysis of GBD 2021 estimates**

The package is organized for journal review and eventual public release through GitHub and Zenodo.

## Repository contents

- `code/gbd/`: scripts used for GBD burden tables, maps, age-sex plots, decomposition, inequality/frontier analyses, risk-factor heatmaps, ecological analyses, APC outputs, and ARIMA extensions.
- `code/nhanes/`: scripts used for the NHANES 2011-2014 secondary CKD-cognition analysis and Supplementary Figure S8.
- `data/raw_public/gbd/`: public GBD/IHME exports and analysis input files used by the scripts.
- `data/raw_public/nhanes_xpt/`: NHANES 2011-2012 and 2013-2014 public-use XPT files used for the secondary individual-level analysis.
- `data/processed/gbd/`: processed GBD source data and analysis outputs supporting the main and supplementary figures/tables.
- `data/processed/nhanes/`: merged/analysis-ready NHANES public-use outputs and model result tables.
- `tables/final/`: final manuscript table CSV exports and final Supplementary Tables workbook plus per-sheet CSV exports.
- `figures/final_previews/`: downsampled previews generated from the final submitted TIFF figures.
- `docs/file_manifest.csv`: file-level provenance, role, associated output, and SHA-256 checksums.
- `docs/data_dictionary_draft.csv`: draft column dictionary generated from included CSV files.

## Important note about full-resolution figures

The final TIFF folder includes files larger than GitHub's ordinary single-file limit of 100 MB, especially `Figure2.tif` and `Figure S7.tif`. This audited repository includes preview images plus a compressed high-resolution figure archive at `figures/full_resolution_archive/ckd-adod-gbd2021-full-resolution-figures-for-zenodo.zip`. The archive file itself is below GitHub's ordinary single-file limit and should be included in the GitHub release that Zenodo archives.

## Reproduction order

The original scripts were preserved as much as possible. Some working folders used earlier figure numbers, so the manifest maps source folders to final manuscript outputs.

1. Run the GBD table and Figure 1 scripts in `code/gbd/01_*` to `03_*` using `data/raw_public/gbd/GBD2021_CKD_ADOD_40plus_table_map_part*.csv`.
2. Run `code/gbd/04_figure2_age_sex_burden.py` using `data/raw_public/gbd/gbd_figure2_daly_number_rate_global_age_sex.csv`.
3. Run `code/gbd/05a_*` and `05b_*` using `figure3_input_heatmap.csv` and `figure3_input_rate.csv`.
4. Run `code/gbd/06_figure4_das_gupta_decomposition.py` using the Figure 4 DALY and population inputs.
5. Run `code/gbd/07_figure5_sii_ci_frontier.R` using the country ASDR, population, and SDI files.
6. Run `code/gbd/08_figure6_risk_factor_heatmaps.py` using `risk_ckd.csv` and `risk_adod.csv`.
7. Run supplementary scripts for ecological, APC, and ARIMA analyses as needed.
8. Run `code/nhanes/01_nhanes_ckd_cognition_full_revision.R` using the XPT files in `data/raw_public/nhanes_xpt/`.

The public-facing Python scripts use repository-relative default input paths and write regenerated outputs to `reproduced_outputs/`. The included processed outputs and final tables provide audit targets for comparison.

## Public data sources

- Global Burden of Disease Study 2021 estimates: IHME GBD Results Tool / Global Health Data Exchange.
- Socio-demographic Index estimates: IHME GBD SDI public files.
- NHANES 2011-2012 and 2013-2014 public-use files: National Center for Health Statistics.

No new primary participant data were collected for this study. NHANES data are public-use, de-identified files.

## Software

Python dependencies are listed in `requirements.txt`. Install them with `python -m pip install -r requirements.txt` in a clean environment before running the Python figure scripts.

The manuscript reports R version 4.5.2 and Python version 3.13. The scripts use common R packages including `tidyverse`, `openxlsx`, `countrycode`, `sf`, `rnaturalearth`, `cowplot`, `ggrepel`, `patchwork`, `forecast`, `tseries`, `haven`, `survey`, `broom`, `readr`, and Python packages including `pandas`, `numpy`, `matplotlib`, and `seaborn`.

See `data/processed/nhanes/R_session_info.txt` for the saved NHANES R session info.

## Citation

If using this repository before publication, cite the manuscript and the Zenodo DOI once available.

## License

Code in `code/` is released under the MIT License in `LICENSE`. Author-generated derived data, final tables, figure previews, and documentation are released under CC BY 4.0 as described in `LICENSE-DATA.md`. Third-party public-source data from IHME/GBD and NCHS/NHANES are not relicensed by the authors and remain subject to their original source terms.
