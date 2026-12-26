Autophagy Pathway & Gene Expression Analysis in R

An R-based computational workflow for analyzing autophagy-related gene expression, pathway enrichment, and cellular markers across experimental conditions.

Overview

This repository contains R scripts developed to investigate autophagy mechanisms—including autophagosome formation, lysosomal degradation, and key regulatory markers (e.g., mTOR, AMPK, ULK1, LC3/MAP1LC3B, SQSTM1/p62). It covers data preprocessing, differential gene expression (DGE) analysis, pathway enrichment, and publication-grade visualizations.

Repository Structure

Show Code
Download diagram SVG

Key Features

• Data Ingestion & Quality Control: Automated loading of expression matrices and metadata (.csv, .xlsx, .rds), low-count filtering, and normalization.
• Differential Expression & Statistics: Statistical comparison of autophagy gene sets across control and treatment/infection conditions with false discovery rate (FDR) correction.
• Single-Cell & Bulk Support: Compatible with count matrices, single-cell objects (Seurat), or normalized expression tables.
• Pathway Enrichment & Scoring: Functional enrichment and gene set scoring for autophagy-related pathways.
• Publication-Ready Visualizations: High-resolution clustered heatmaps, volcano plots, dot plots, and dimensionality reduction plots.

Prerequisites & Installation

1. Ensure R (version ≥ 4.2.0) and RStudio (optional) are installed on your system.
2. Clone this repository:bash
git clone https://github.com/your-username/your-repository-name.git
cd your-repository-name
Use code with caution.
3. Install the required CRAN and Bioconductor packages in your R console:r
# CRAN packages
install.packages(c("tidyverse", "ggplot2", "pheatmap", "ggrepel", "readxl", "dplyr"))

# Bioconductor packages (if applicable)
if (!require("BiocManager", quietly = TRUE))
    install.packages("BiocManager")
BiocManager::install(c("DESeq2", "limma", "clusterProfiler", "org.Hs.eg.db"))

# Single-cell analysis (if applicable)
# install.packages("Seurat")
Use code with caution.

Usage

1. Place your raw count matrix and sample metadata files into the data/ directory.
2. Open the R project or set your working directory to the repository root:r
setwd("path/to/your-repository-name")
Use code with caution.
3. Run the analysis pipeline sequentially from the R console or terminal:bash
Rscript scripts/01_preprocess.R
Rscript scripts/02_dge_analysis.R
Rscript scripts/03_enrichment.R
Rscript scripts/04_visualize.R
Use code with caution.

Results & Outputs

• Statistical Tables: Differential expression results (log2FoldChange, pvalue, padj) and enrichment scores saved to results/.
• Figures: High-resolution (300 DPI) heatmaps, volcano plots, and summary charts exported to results/.

Citation & Acknowledgments

If you use or adapt these R scripts in your research, please cite this repository or the associated study:
bibtex
@misc{autophagy_r_analysis,
  author = {Your Name},
  title = {Autophagy Pathway & Gene Expression Analysis in R},
  year = {2026},
  publisher = {GitHub},
  journal = {GitHub repository}
}
Use code with caution.

License

This project is licensed under the MIT License. See the LICENSE file for details.
