# ADA Final Project: Association Between History of GDM and CVD

## Project Description
This repository includes the survey dataset and R code used to analyze the association between a history of gestational diabetes mellitus (GDM) and cardiovascular disease (CVD) in women aged 40–64 in the United States during 2023. The analysis also explores effect modification by lifestyle and socioeconomic factors and evaluates mediation by BMI, physical activity, and cholesterol medication use.

## Files Included
- `brfss_2023_women.csv`: BRFSS 2023 dataset for women aged 40–64
- `gdm_cvd_analysis.R`: R script used to perform logistic regression, effect modification, and mediation analysis
- `README.md`

## What the Code Does
- Reads in the BRFSS 2023 dataset
- Performs data cleaning and variable recoding (e.g., CVD, GDM, BMI, physical activity)
- Conducts descriptive statistics and frequency tables
- Runs multivariable logistic regression to estimate odds ratios for GDM and CVD
- Tests effect modification using interaction terms and stratum-specific ORs
- Performs mediation analysis to decompose the total effect of GDM on CVD via BMI, physical activity, and cholesterol medication use
- Generates summary tables and visualizations

## How to Run the Code
1. Download or clone this repository to your computer
2. Open `gdm_cvd_analysis.R` in RStudio
3. Set your working directory to the folder where the files are saved
4. Run the script step by step to reproduce the analyses and tables

## Key Findings
- Overall, 38.7% of women reported CVD, and 1.7% reported a history of GDM
- History of GDM was associated with 41% higher odds of CVD (OR = 1.41; 95% CI: 1.24–1.61)
- Effect modification was observed: the association was stronger among alcohol users (aOR = 1.65; 95% CI: 1.40–1.95) and high-income women (aOR = 1.60; 95% CI: 1.35–1.89)
- BMI mediated 10% of the effect of GDM on CVD; other mediators were not significant

## Author
- Name: Steven Sebide
- Course: ADA
- Date: December 2025
