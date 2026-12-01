# Ovine cultivated fat — analysis and figure code

**Version 1.0.0 (pre-deposit draft)** | R research scripts | Code-only archive

Companion code for the manuscript *Transcriptomic, Lipidomic, and Functional Characterization of an hTERT-Immortalized Ovine Adipose Cell Line and Machine-Learning-Assisted Serum-Free Media Development for Cultivated Fat Production* (Arian Amirvaresi and Reza Ovissipour, Texas A&M University). Confirm software authorship before release.

## Repository layout

- `scripts/` — seven renamed R scripts, mapped to the final manuscript figure numbering.
- `setup/` — dependency installer and syntax checker.
- `docs/` — figure coverage, input schemas, provenance, validation limitations and release checklist.
- `data/` — instructions for supplying original input workbooks; no experimental data are bundled.
- `outputs/` — suggested destination for generated figures and analysis outputs.
- `CITATION.cff` — draft software citation metadata for GitHub and Zenodo.
- `.github/workflows/syntax-check.yml` — parse-only check for future GitHub commits.

## Quick start

Use R 4.5.1 (the version reported in the manuscript) and optionally RStudio. From the repository root run:

```sh
Rscript setup/Install_Dependencies.R
Rscript setup/Check_Syntax.R
```

The original scripts are interactive. In RStudio, open a script and click **Source**, then select the requested Excel file(s). For scripted execution, use the commands below, replacing filenames with the actual input files. Commands assume the repository root is the working directory. Each output directory is created automatically. See [input specifications](docs/DATA_INPUTS.md) for required headers and ordering.

```sh
Rscript scripts/Figure_02g_Growth_Kinetics.R data/growth.xlsx outputs/figure_02g
Rscript scripts/Figure_03a_FPKM_Distributions.R data/fpkm.xlsx outputs/figure_03a
Rscript scripts/Figure_03b_DEG_Heatmap.R data/heatmap.xlsx outputs/figure_03b
Rscript scripts/Figure_04_Volcano_Plots.R data/deg_epilf_vs_plf.xlsx EPILF_vs_PLF outputs/figure_04
Rscript scripts/Figure_04_Volcano_Plots.R data/deg_lpilf_vs_plf.xlsx LPILF_vs_PLF outputs/figure_04
Rscript scripts/Figure_04_Volcano_Plots.R data/deg_lpilf_vs_epilf.xlsx LPILF_vs_EPILF outputs/figure_04
Rscript scripts/Figure_05_GO_Enrichment.R data/go_epilf_vs_plf.xlsx data/go_lpilf_vs_plf.xlsx data/go_lpilf_vs_epilf.xlsx outputs/figure_05
Rscript scripts/Figure_06_KEGG_Enrichment.R data/kegg_epilf_vs_plf.xlsx data/kegg_lpilf_vs_plf.xlsx data/kegg_lpilf_vs_epilf.xlsx outputs/figure_06
Rscript scripts/Figure_09_Media_Modeling_and_Optimization.R data/lf8_design.xlsx 1 outputs/lf8
```

The last script performs extensive model fitting, repeated cross-validation, candidate searching and optimization. It may require substantial computational resources. Use distinct output directories for separate runs; rerunning may overwrite output files. Argument 2 for the media script is the **1-based Excel sheet index**; argument 3 is the output parent (the script creates `final_model/` within it). It changes its working directory to that parent during execution. Relative input paths are resolved before this change.

## Figure coverage

| Figure | Script | Scope |
|---|---|---|
| 2g | `Figure_02g_Growth_Kinetics.R` | Passage-level growth kinetics plot |
| 3a | `Figure_03a_FPKM_Distributions.R` | Six individual sample violins; additional descriptive plots |
| 3b | `Figure_03b_DEG_Heatmap.R` | Clustered, row-standardized input matrix |
| 4a–c | `Figure_04_Volcano_Plots.R` | Run separately for each contrast; manual labels/composite not generated |
| 5 | `Figure_05_GO_Enrichment.R` | Combined GO bubble plot |
| 6 | `Figure_06_KEGG_Enrichment.R` | Combined KEGG bubble plot |
| 9 (partial) | `Figure_09_Media_Modeling_and_Optimization.R` | Predictive models, surrogate ANOVA, formulation search and related plots; not an exact reconstruction of all panels |

See [full figure coverage](docs/FIGURE_MAP.md) and [validation notes](docs/VALIDATION.md). This is a collection of research scripts, not an installable R package. The seven uploaded scripts are represented; missing source code and data for other panels have not been invented.

## Reproducibility and provenance

Original statistical/modeling settings were retained; repository changes are documented in [CHANGELOG.md](CHANGELOG.md). Scripts export session information. Historical package versions and a verified lockfile were not supplied. Record package versions and original input checksums when reproducing final results, then archive an `renv.lock` if desired. A dependency installer is not a frozen environment.

**Validation status:** static packaging only. R was not available in the packaging environment, and the original complete experimental inputs were not supplied with these scripts. The GitHub workflow parses the scripts on a future run; it does not validate the analysis or reproduce the figures.

## Citation and release

See [CITATION.cff](CITATION.cff) and [release checklist](docs/RELEASE_CHECKLIST.md). A GitHub URL, Zenodo DOI, publication DOI, and license have not yet been assigned in this draft. Confirm ownership and select a software license with the authors/institution before public release. No license has been applied without authorization.
