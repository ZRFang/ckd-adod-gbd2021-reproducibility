# Reproducibility Notes

This package was assembled from the author's working folders and final manuscript materials on 2026-06-09.

## Final-output alignment

- The final manuscript includes Figures 1-6 and Tables 1-2.
- The appendix includes Supplementary Figures S1-S9 and Supplementary Tables S1-S17.
- `docs/file_manifest.csv` maps each included repository file to the final output it supports.

## Known working-folder naming mismatch

Earlier working folders used different figure numbering. In particular:

- Working folder `Figure5` contains GBD-attributable risk heatmap materials for final manuscript **Figure 6**.
- Working folder `Figure6` and `my_project - 副本` contain SII/CI and frontier materials for final manuscript **Figure 5** and Supplementary Figure S4.

## Reviewer-facing limitations

The package contains original analysis scripts and final outputs. Some original scripts still contain local path assumptions or interactive file-pickers from the working phase. For submission, this is usually acceptable if the repository also includes the input data, processed output files, and clear manifest; however, before public release, it would be stronger to refactor scripts into a fully relative-path pipeline.

## Large figures

Full-resolution final TIFF files are stored separately in `ckd-adod-gbd2021-full-resolution-figures-for-zenodo.zip` because GitHub ordinary uploads do not permit files larger than 100 MB.
