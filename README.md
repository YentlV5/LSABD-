# LSABD group project – NHANES 2021–2023 (group 11)

**The laboratory footprint of obesity in US adults: inflammation, multiple testing and prediction**

Course: Large Scale Analysis of Biomedical Data (Ghent University, 2026–2027)
Authors: Yoni Watté, Yentl Vanhoeijen, Robbe Huys, Anke Gosseye

This repository contains the report, the annotated code and the results of our group project on the NHANES August 2021–August 2023 cycle (11,933 participants, 486 variables):

| Part | Question | Where |
|---|---|---|
| 1 | Exploration, preprocessing and quality control | `LSABD_NHANES_analysis.Rmd` |
| 2 | Is BMI associated with hs-CRP independently of age and cotinine, and does the association differ between women and men? (linear regression with BMI × sex interaction) | `LSABD_NHANES_analysis.Rmd` |
| 3 | Which of 109 laboratory features differ between adults with and without obesity? (feature-wise linear models, Benjamini–Hochberg and Bonferroni correction) | `LSABD_NHANES_analysis.Rmd` |
| 4 | Can the laboratory profile predict obesity? (logistic regression, random forest, gradient boosting, neural network; cross-validation and a held-out test set) | `notebook/Part4_machine_learning.ipynb` |

The results of all four parts are summarised in the report `LSABD_report_group11.docx`.

## Folder structure

```
LSABD-/
├── README.md
└── final_versions/
    ├── LSABD_report_group11.docx     # final report (max. 5 pages + references)
    ├── LSABD_NHANES_analysis.Rmd     # Parts 1–3: annotated R Markdown (code + explanation)
    ├── LSABD_NHANES_analysis.html    # knitted version of the .Rmd, with all output and figures
    ├── data/                         # NHANES data and codebook (input, not included, see below)
    ├── out/                          # output: cleaned datasets, result tables (.csv) and figures (.png)
    └── notebook/
        └── Part4_machine_learning.ipynb   # Part 4: annotated Jupyter notebook
```

## Report

`final_versions/LSABD_report_group11.docx` contains the introduction, methods, results, discussion and conclusion of the project. All numbers and figures in the report are produced by the code in this repository:

- Figure 1: PCA coloured by age (Part 1) and hs-CRP versus BMI by sex (Part 2), from `LSABD_NHANES_analysis.Rmd`
- Figure 2: volcano plot (Part 3), from `LSABD_NHANES_analysis.Rmd`
- Figure 3: model comparison, ROC curve on the test set and permutation importance (Part 4), from the last section of `Part4_machine_learning.ipynb` (`out/fig_report_part4.png`)

To view the results without running anything, open `LSABD_NHANES_analysis.html` in a browser (Parts 1–3) and `Part4_machine_learning.ipynb` on GitHub (Part 4); both show the code with its output.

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
- **Python 3** with numpy, pandas, matplotlib, seaborn and scikit-learn (version 1.0.2 was used for the report):
  ```bash
  pip install numpy pandas matplotlib seaborn scikit-learn
  ```
- Random seeds are fixed in the code, so results are reproducible. Exact package versions for R are listed at the end of the HTML file (`sessionInfo()`).

## Data source

Centers for Disease Control and Prevention, National Center for Health Statistics. National Health and Nutrition Examination Survey (NHANES), August 2021–August 2023. https://wwwn.cdc.gov/nchs/nhanes/