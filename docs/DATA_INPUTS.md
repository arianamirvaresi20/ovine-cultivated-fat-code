# Input workbook specifications

All input files are Excel workbooks read by `readxl`. Unless specified, the first sheet is read. Filenames in README are suggestions, not bundled datasets. Preserve original data and supply the exact inputs used for publication.

| Script | Expected input |
|---|---|
| Figure 02g | One workbook, exactly three columns in order: passage, primary doubling time (h), immortalized doubling time (h). The script renames these columns. Missing observations may be blank. |
| Figure 03a | One workbook, sheet `gene_fpkm`, columns `gene_id`, `FatControl1`, `FatControl2`, `FatTRT1_1`, `FatTRT1_2`, `FatTRT2_1`, `FatTRT2_2`. Unique gene IDs; finite nonnegative FPKM values. |
| Figure 03b | One workbook with six numeric sample columns named `PrimaryFat`, `PrimaryFat2`, `ImmFatEP`, `ImmFatEP2`, `ImmFatLP`, `ImmFatLP2`. Use the exact preselected DEG matrix; no DEG selection or log transformation is performed by this script. Avoid nonnumeric extra columns and zero-variance rows. |
| Figure 04 | One workbook per comparison, columns `log2FoldChange`, `padj`. Optional gene labels in the workbook are not used by the supplied plotting code. |
| Figure 05 | Three workbooks, ordered EPILF/PLF, LPILF/PLF, LPILF/EPILF. Columns `Category` (BP/CC/MF), `GOID`, `Description`, `GeneRatio`, `padj`, `Up`, `Down`, optional `Count` (otherwise Up + Down). |
| Figure 06 | Three workbooks in the same contrast order; columns `KEGGID` (or `keggID`, `ID`, `PathwayID`, `pathway_id`), `Description`, `GeneRatio`, `padj`, `Up`, `Down`, optional `Count`. |
| Figure 09 | One workbook per formulation dataset. Row 1: factor/response labels; row 2: variable names; row 3: units; row 4 onward: numeric observations. Include one proliferation response and one morphology/viability score. All other numeric columns may be treated as predictors, so exclude run IDs, unrelated columns and cost unless the original model explicitly used them. Sheet index is selected separately. |

## Sample mapping for FPKM and heatmap

| Manuscript | FPKM header | Heatmap header |
|---|---|---|
| PLF1 | FatControl1 | PrimaryFat |
| PLF2 | FatControl2 | PrimaryFat2 |
| EPILF1 | FatTRT1_1 | ImmFatEP |
| EPILF2 | FatTRT1_2 | ImmFatEP2 |
| LPILF1 | FatTRT2_1 | ImmFatLP |
| LPILF2 | FatTRT2_2 | ImmFatLP2 |

PLF = primary lamb fat cells; EPILF = early-passage immortalized lamb fat cells; LPILF = late-passage immortalized lamb fat cells. GeneRatio accepts numeric proportions or strings like `10/250`. GO/KEGG fill = Up/(Up + Down), with 0.5 assigned when the sum is zero. Significance is adjusted p <= 0.05 in the supplied visualization scripts. The denominator of the gene ratio and the enrichment background come from the upstream analysis and must be documented separately. These scripts plot the selected terms already present in the spreadsheets; they do not perform enrichment testing or term selection upstream.

For Figure 09, confirm detected response names in the exported response mapping before interpreting results. Do not use the suggested example filenames as evidence of the actual experimental workbook names.
