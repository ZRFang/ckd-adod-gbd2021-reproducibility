# GitHub and Zenodo Release Checklist

## GitHub

1. Create a new repository, suggested name: `ckd-adod-gbd2021-reproducibility`.
2. Upload the contents of this GitHub-ready folder.
3. Do not upload `ckd-adod-gbd2021-full-resolution-figures-for-zenodo.zip` to normal GitHub unless using Git LFS.
4. Confirm `docs/file_manifest.csv` renders and the README paths are correct.
5. Create a release, suggested tag: `v1.0.0`.
6. Release title: `Reproducibility package for CKD-ADOD GBD 2021 comparative analysis`.

## Zenodo automatic GitHub integration

1. Log in to Zenodo.
2. Connect GitHub under account settings.
3. Enable archiving for the GitHub repository.
4. Create the GitHub release after the Zenodo switch is enabled.
5. Copy the generated DOI into the manuscript data sharing statement.

## Zenodo large-figure supplement

Because some final TIFF files exceed GitHub's 100 MB single-file limit, upload `ckd-adod-gbd2021-full-resolution-figures-for-zenodo.zip` manually to the same Zenodo record if Zenodo allows editing the deposition files after GitHub archiving. If not, create a separate Zenodo dataset record for the full-resolution figure files and cite both DOIs in the data sharing statement.

## Metadata to confirm before release

- Repository owner and URL.
- Zenodo DOI.
- License choice.
- Whether the manuscript has been submitted, posted as preprint, or accepted.
- Whether full-resolution figures are uploaded in the same Zenodo record or separate record.
