# Indigenous populations and the oral microbiome

Study-level data and R scripts for a systematic review of 37 studies across 17 countries. The repository reproduces individual plots and numerical summaries. The manuscript figures also include manual layout, labels and map callouts.

## Reproduction

Tested with R 4.5.2 on Windows. Install the packages below in R. Arial is used for several plots.

```r
install.packages(c("ggplot2", "dplyr", "tidyr", "patchwork", "scales", "svglite",
                   "sf", "units", "rnaturalearth", "rnaturalearthdata", "metafor"))
```

From the repository root, run `Rscript run_all.R`. Add `--svg` to also export vector files locally. Each script can be run separately with Rscript. The scripts read CSVs from `data/`, write PNGs to `figures/` and save summary CSVs in `results/`. File access uses paths relative to the repository. No source workbooks are needed.

| Manuscript | Folder | Contents |
| --- | --- | --- |
| Figure 1 | `evidence_mapping` | Country coverage, health conditions, sample types and profiling methods |
| Figure 2A | `alpha_diversity` | Four main metrics and an extended eight-metric plot |
| Figure 2B and 2C | `meta_analysis` | Shannon diversity and Faith's phylogenetic diversity in generally healthy adults |
| Figure 3 | `taxa_direction` | Generally healthy adult and child comparisons, plus a separate overall top-ten analysis |
| Figure 4 | `care_principles` | Reporting of 12 CARE indicators |
| Appendix | `risk_of_bias` and `meta_analysis` | Design-specific assessments and leave-one-study-out plots |

## Reading the data

- Figure 1 counts each study once per applicable category. Countries, sample types, methods and conditions can overlap. The map uses Natural Earth boundaries. The country, sample and method files provide aggregate counts. The health summary includes study IDs and coding rules.
- Figure 1 records reported conditions. The diversity analyses classify comparison groups by recruitment context. For example, the Uganda study has no specific condition reported in Figure 1 and contributes a community-based adult comparison to Figure 2.
- Alpha diversity and taxonomic directions refer to the Indigenous population relative to its comparator. A study may contribute several comparisons. Use the comparison order within each file and the study ID across files.
- The overall taxa plot ranks taxa by comparison count, then study count. The generally healthy analysis ranks within age groups by study count, comparison count and significant findings, retaining ten adult and all eight child taxa. Stars follow the extracted significance codes. The overall file records the coding basis, including provisional P < 0.05 coding where study-specific corrections were not independently verified. A missing star does not establish absence of a difference.
- Meta-analysis inputs contain one row per study per outcome. Group 1 is Indigenous and group 0 is the comparator. The model uses Hedges' g, REML and standard Hartung-Knapp inference. Each outcome includes five studies. The Uganda extraction file documents the digitised quartiles and supplied estimates used for Faith's PD. Reproduction starts from the study-level means and SDs.
- Risk-of-bias files contain domain scores, totals and overall judgements for 34 cross-sectional and three longitudinal studies. The script checks the domain totals and tabulates the supplied judgements.

### CARE principles

The CARE heatmap reports whether each study described practices corresponding to 12 subprinciples:

- C1: for inclusive development and innovation
- C2: for improved governance and citizen engagement
- C3: for equitable outcomes
- A1: recognizing rights and interests
- A2: data for governance
- A3: governance of data
- R1: for positive relationships
- R2: for expanding capability and capacity
- R3: for Indigenous languages and worldviews
- E1: for minimizing harm and maximizing benefit
- E2: for justice
- E3: for future use

`Y` means the indicator was reported and `NR` means it was not reported.
