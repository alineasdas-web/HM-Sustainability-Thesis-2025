# H&M Group – Environmental Sustainability Disclosure Analysis

## About this repository

This repository contains the R script developed as part of a bachelor's thesis at Aalto University School of Business in 2026.

The research examines the comparability, temporal availability and granularity of environmental sustainability information publicly disclosed by H&M Group. The R script specifically supports the analysis of information granularity across the company's upstream supplier network.

## Data source

- H&M Group Public Supplier List, March 2025
- Original dataset: 6,111 records
- Unique factory identifiers after data processing: 1,585

The original dataset is not included in this repository.

## Analytical procedures

The script includes:

- Data cleaning and standardization
- Construction of unique factory identifiers
- Analysis of supplier–factory relationships
- Geographical distribution of factories
- Classification of factory activities
- Analysis of information availability
- Analysis of listed material certifications
- Export of analytical results

## Software

The analysis was conducted using R version 4.5.2 and RStudio.

## Methodological considerations

Unique factory identifiers are constructed using standardized factory names, countries and addresses. Factory activity categories are not mutually exclusive.

The analysis of material certifications concerns the availability of publicly disclosed certification information rather than independently verified certification status or actual environmental performance.

## Purpose

The script is made publicly available to support the methodological transparency and reproducibility of the research.
