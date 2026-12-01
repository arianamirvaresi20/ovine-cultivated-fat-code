# Changes in repository version 1.0.0 (draft)

- Renamed the seven supplied scripts to match final manuscript figure numbering; corrected stale GO and KEGG filenames and output prefixes.
- Added optional command-line input/output paths, preserving interactive file selection in RStudio. The model script accepts a sheet index and writes its existing `final_model` folder under the specified output directory.
- Added explicit PDF and PNG exports for growth kinetics, heatmap and volcano plots; named each volcano by contrast. Added session information outputs where absent.
- Updated the heatmap's display-only column labels to manuscript abbreviations; preserved the input column names and row scaling.
- Moved package installation to a shared setup script where automatic installation previously occurred. Added a parse-only check and CI workflow.
- Added warnings for existing zero-p-value and volcano x-axis behavior; no changes to statistical thresholds, model settings, cleaning criteria, desirability or prediction algorithms.
- Added documentation, input schemas, figure coverage, source-file checksums and draft citation metadata. No raw data, final figure images, license or DOI was added.

See `docs/SCRIPT_MANIFEST.csv` for original and packaged SHA-256 hashes. The original names and hashes permit the research team to track the seven input files. The supplied scripts were not run or scientifically validated during packaging.
