# Indigenous populations and the oral microbiome

This repository contains the study-level data, statistical analysis and visualization code supporting a systematic review of the oral microbiome of Indigenous populations.

## Overview

The repository includes six analytical components:

1. **Evidence mapping** — Geographic distribution and study characteristics
2. **Alpha diversity** — Direction-of-effect synthesis
3. **Meta-analysis** — Random-effects meta-analyses and leave-one-study-out sensitivity analyses
4. **Taxonomic differences** — Direction-of-effect synthesis
5. **CARE Principles** — Assessment of CARE-aligned reporting
6. **Risk of bias** — Study-level methodological assessment

## Repository structure

```text
.
├── data/        # Study-level data and analysis inputs
├── scripts/     # Statistical analysis and visualization scripts
├── figures/     # Generated figures
├── results/     # Statistical results and summary tables
├── run_all.R    # Run all analyses
└── README.md
```

## Reproducibility

All analyses and visualizations were performed in R. To reproduce the results, run the following command from the repository root:

```bash
Rscript run_all.R
```

All data are derived from publicly available studies. No individual-level participant data are included.
