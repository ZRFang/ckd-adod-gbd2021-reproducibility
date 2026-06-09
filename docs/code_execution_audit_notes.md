# Code execution audit notes

This audited copy removes local runtime cache files and adjusts the public Python scripts so they can be run from the repository root using repository-relative input paths.

Python smoke-test status after these changes:

- `code/gbd/04_figure2_age_sex_burden.py`: expected to run with included Figure 2 input CSV.
- `code/gbd/05a_figure3_absolute_daly_heatmaps.py`: expected to run with `data/raw_public/gbd/figure3_input_heatmap.csv`.
- `code/gbd/05b_figure3_standardized_rate_trajectories.py`: expected to run with `data/raw_public/gbd/figure3_input_rate.csv`.
- `code/gbd/06_figure4_das_gupta_decomposition.py`: expected to run with Figure 4 DALY and population input CSV files.
- `code/gbd/08_figure6_risk_factor_heatmaps.py`: expected to run with `risk_ckd.csv` and `risk_adod.csv`.
- `code/gbd/10a_supp_figure_s2_apc_estimates.py`: expected to run with APC CSV files.
- `code/gbd/10b_supp_figure_s3_descriptive_apc_inputs.py`: expected to run with `CKD_Global_APC_results.xlsx`.
