# LSABD group project – NHANES 2021–2023 (group 11)

**The laboratory footprint of obesity in US adults: inflammation, multiple testing and prediction**

Course: Large Scale Analysis of Biomedical Data (Ghent University, 2026–2027)
Authors: Yoni Watté, Yentl Vanhoeijen, Robbe Huys, Anke Gosseye

This repository contains the annotated code and results of our group project on the NHANES August 2021–August 2023 cycle (11,933 participants, 486 variables):

| Part | Question | Where |
|---|---|---|
| 1 | Exploration, preprocessing and quality control | `LSABD_NHANES_analysis.Rmd` |
| 2 | Is BMI associated with hs-CRP independently of age and cotinine, and does the association differ between women and men? (linear regression with BMI × sex interaction) | `LSABD_NHANES_analysis.Rmd` |
| 3 | Which of 109 laboratory features differ between adults with and without obesity? (feature-wise linear models, Benjamini–Hochberg and Bonferroni correction) | `LSABD_NHANES_analysis.Rmd` |
| 4 | Can the laboratory profile predict obesity? (logistic regression, random forest, gradient boosting, neural network; cross-validation and a held-out test set) | `notebook/Part4_machine_learning.ipynb` |

## Folder structure

```
LSABD-/
├── README.md
└── final_versions/
    ├── LSABD_NHANES_analysis.Rmd     # Parts 1–3: annotated R Markdown (code + explanation)
    ├── LSABD_NHANES_analysis.html    # knitted version of the .Rmd, with all output and figures
    ├── data/                         # NHANES data and codebook (input, not included, see below)
    ├── out/                          # output: cleaned datasets, result tables (.csv) and figures (.png)
    └── notebook/
        └── Part4_machine_learning.ipynb   # Part 4: annotated Jupyter notebook
```

## Data

The NHANES data files are **not included** in this repository (they are excluded via `.gitignore`). To run the code, place the following two files in `final_versions/data/`:

- `NHANES_20212023_merged_filtered 1.csv`
- `NHANES_20212023_codebook_filtered 1.csv`

These files were provided for the course; the underlying data are publicly available from NHANES (see *Data source* below).

## How to reproduce

The analysis must be run **in this order**, because Part 4 uses files that Parts 1–3 write to `out/`.

**1. Parts 1–3 (R)**
- Open `final_versions/LSABD_NHANES_analysis.Rmd` in RStudio. It must stay in the same folder as `data/` and `out/`.
- Click **Knit**. This runs Parts 1 to 3, writes the cleaned data, tables and figures to `out/`, and creates the HTML file.

**2. Part 4 (Python)**
- Open `final_versions/notebook/Part4_machine_learning.ipynb` in Jupyter or VS Code.
- Run all cells from top to bottom (*Restart & Run All*). The notebook automatically uses the parent folder, so it finds `data/` and `out/`.
- It reads `out/nhanes_clean_not_imputed.csv` and `out/part3_results.csv` (created in step 1). A full run takes about 15–20 minutes.

## Software

- **R 4.6.1** with tidyverse, impute (Bioconductor), pheatmap, cluster, Rtsne, ggrepel, lmtest and sandwich:
  ```r
  install.packages(c("tidyverse", "pheatmap", "cluster", "Rtsne", "ggrepel", "lmtest", "sandwich"))
  install.packages("BiocManager"); BiocManager::install("impute")
  ```
- **Python 3** with numpy, pandas, matplotlib, seaborn and scikit-learn:
  ```bash
  pip install numpy pandas matplotlib seaborn scikit-learn
  ```
- Random seeds are fixed in the code, so results are reproducible. Exact package versions for R are listed at the end of the HTML file (`sessionInfo()`).

## Data source

Centers for Disease Control and Prevention, National Center for Health Statistics. National Health and Nutrition Examination Survey (NHANES), August 2021–August 2023. https://wwwn.cdc.gov/nchs/nhanes/