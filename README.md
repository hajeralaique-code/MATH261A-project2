# MATH 261A Project 2

**Author:** Hajera Laique  
**Date:** December 2026

## Project Description

This project examines the association between socioeconomic disadvantage and student stability rates among California public schools during the 2025–26 academic year. The analysis uses regression modeling to account for other school characteristics and examines whether the association between socioeconomic disadvantage and student stability differs by school level.

## Project Structure

- `analysis/00_clean-data.R` imports, filters, joins, and cleans the datasets.
- `analysis/01_exploratory-analysis.R` contains exploratory analysis, candidate models, regression diagnostics, and model comparison.
- `analysis/02_final-analysis.R` contains the final weighted least squares analysis and produces the final results and figure.
- `paper/paper.qmd` contains the Quarto source for the final report.
- `paper/references.bib` contains references used in the report.
- `paper/paper.pdf` contains the final rendered report.
- `data/` contains the datasets used in the analysis.

## Data

This project uses two 2025–26 datasets from the California Department of Education (CDE):

- **California Public Schools 2025–26:** https://gis.data.ca.gov/datasets/CDEGIS::california-public-schools-2025-26/about
- **Student Stability Rate Data:** https://www.cde.ca.gov/ds/ad/fssr.asp

The datasets are joined using the CDE School Code. Information about the datasets and their applicable terms of use is available through the California Department of Education and California Open Data websites.

## External Resources

ChatGPT was used as a support tool during the project to discuss the statistical workflow, troubleshoot and aid with developing portions of R code, interpret regression diagnostics, and review implementations of statistical methods covered in MATH 261A. Code and suggestions provided by ChatGPT were reviewed and modified before being used in the project.

Additional resources used include MATH 261A course materials, R and R package documentation, and California Department of Education documentation.
