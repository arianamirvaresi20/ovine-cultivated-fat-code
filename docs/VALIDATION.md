# Validation and scientific limitations

## Status

The archive was assembled and inspected statically. No R interpreter was available in the packaging environment. No analysis was rerun, no historical dependency versions were verified, and no final plots were reproduced. The supplied code is not asserted to be error-free. The syntax check and GitHub workflow are provided for subsequent execution.

## Key review points before release

- **Growth kinetics:** supplied plot limits the y-axis to 15–50 h; values outside this range may be excluded. Check the original workbook and figure. The script does not calculate doubling times from counts.
- **FPKM:** shared filter is max FPKM >= 1 and nonzero in at least two samples. Permutation testing remains off. Colors are unchanged from the supplied script and may differ from other panels. The descriptive violin plot is not a gene-level statistical test.
- **Heatmap:** row Z-scoring is applied directly to the supplied matrix. Confirm that the input was already log-transformed if the manuscript states this. Constant rows can cause nonfinite Z-scores. Sample display labels were changed to manuscript abbreviations.
- **Volcano:** the source uses -log10(padj) directly and limits visible log2 fold change to [-10, 10]. Zero adjusted p-values become infinite and may be plotted at boundaries; this needs a documented final display policy. The code now warns but does not silently replace zeros or change the original clipping. Some manually annotated manuscript genes exceed these limits. Supply the actual final plot script or document postprocessing. Missing adjusted p-values are not inferential evidence. No DESeq2 model is fitted here.
- **GO/KEGG:** the code displays terms supplied in the selected spreadsheets; no original enrichment model is run. Both use adjusted p <= 0.05, unlike the manuscript Methods' strict < 0.05. Reconcile the threshold. Missing p-values are treated as not significant in the visualization. The original GO code retains the first duplicated GO ID within a contrast. Verify source uniqueness and term-selection criteria.
- **Media modeling:** the supplied script sets `use_hyperparameter_tuning <- FALSE` by default for the cleaning path. It explicitly permits target-seeking removal of high-CV-error observations (up to 50%, with forced removals) and uses CV performance to choose the cleaned dataset. It also blends RSM and RF predictions using 0.80 and 0.20 weights and applies 0.50/0.50 proliferation/morphology desirability weights. Hybrid ranking incorporates disagreement/distance penalties and diversity. These are important deviations from any description of an RF-only optimization or a tuned model without qualification. Preserve the original input data, excluded-row logs and actual settings. Report the true workflow; evaluate predictive performance with untouched validation or nested procedures. Selection and performance estimation using the same observations can produce optimistic estimates. No scientific algorithm changes were made in this archive. This script does not establish independent validation or exact agreement with the reported LF7 or LF8 results.
- **Media 3D plots:** default x and y factors are the first two predictors, not automatically the factors displayed in the manuscript. Confirm the predictor order and final factor selections. The supplied script does not generate the independent CyQUANT comparison or MATLAB segmentation panel.

## Suggested validation sequence

1. Install dependencies and parse all scripts using `setup/Check_Syntax.R`.
2. Run each script on the original input workbook(s), in separate clean output folders.
3. Record the exact R/package versions, input SHA-256 hashes, exclusions, and actual runtime settings; retain logs and sessionInfo files.
4. Compare all generated outputs against the final figures/tables and resolve discrepancies.
5. Add the missing scripts and original source data or documented repository links (see `FIGURE_MAP.md`).
6. Confirm citation metadata and licensing with the research team; only then publish the release.
