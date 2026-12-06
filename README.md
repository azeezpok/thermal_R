# Thermal Tolerance Analysis of Silver Pompano (*Trachinotus blochii*)

## Overview

This repository contains R scripts for the statistical analysis and visualisation of thermal tolerance data of silver pompano (*Trachinotus blochii*). The analytical workflow examines the relationship between acclimation temperature and critical thermal limits, particularly Critical Thermal Maximum (CTmax) and Critical Thermal Minimum (CTmin).

The programme integrates descriptive statistics, exploratory data analysis, normality assessment, non-parametric statistical tests, correlation analysis, linear regression, Generalized Additive Models (GAM), thermal polygon visualisation and geographical mapping of thermal tolerance information.

The workflow is intended to support research on thermal physiology, temperature adaptation and climate-related responses of marine aquaculture species.

## Objectives

- Analyse the thermal tolerance limits of silver pompano under different acclimation temperatures.
- Examine the relationship between acclimation temperature and critical thermal limits (CTmax and CTmin).
- Evaluate variations in fish length and weight across acclimation temperature groups.
- Quantify relationships between thermal tolerance parameters using statistical modelling.
- Visualise thermal tolerance patterns through thermal polygons and geographical maps.

## Analytical Workflow

### 1. Data preparation and descriptive statistics

- Import and organise thermal tolerance and kernel density datasets.
- Examine data structure and variable distributions.
- Calculate descriptive statistics using the `psych` package.
- Summarise CTmax, CTmin, fish length and weight across acclimation temperature groups.

### 2. Exploratory data analysis

- Normality assessment using the Shapiro-Wilk test.
- Normal quantile (Q-Q) plots.
- Kernel density estimation and density plots.
- Boxplots to examine variations in fish length and weight across acclimation temperatures.

### 3. Statistical analysis

- Kruskal-Wallis tests to evaluate differences in CTmax and CTmin among acclimation temperature groups.
- Pairwise Wilcoxon rank-sum tests with Bonferroni adjustment for multiple comparisons.
- Correlation analysis to examine relationships among acclimation temperature, CTmax and CTmin.

### 4. Thermal polygon analysis

Thermal polygon analysis is used to visualise the relationship between upper and lower critical thermal limits across acclimation temperatures.

The workflow includes:
- Visualisation of CTmax and CTmin against acclimation temperature.
- Representation of thermal tolerance boundaries.
- Estimation and graphical presentation of the thermal polygon area.

### 5. Regression and Generalized Additive Models

The programme includes linear regression and Generalized Additive Models (GAM) to investigate relationships between acclimation temperature and critical thermal limits.

Models include:
- Linear regression of acclimation temperature against CTmax and CTmin.
- GAM models incorporating smooth functions of CTmax and CTmin.
- Three-dimensional visualisation of modelled relationships using `vis.gam()`.

### 6. Geographical visualisation of thermal tolerance

The programme also includes geographical mapping of thermal tolerance information using world map data.

- Preparation of geographical thermal tolerance datasets.
- Integration of thermal information with geographical coordinates.
- Mapping of summer and winter thermal tolerance information.
- Visualisation using the Viridis colour palette.

## Data Requirements

The R scripts are designed to work with the following input datasets:

| Dataset | Description |
|---|---|
| `silver_pompano.csv` | Main thermal tolerance dataset containing acclimation temperature, CTmax, CTmin, fish length and weight |
| `silver_pompano_kd.csv` | Kernel density-related dataset |
| `silver_pompano_thermal.csv` | Geographical thermal tolerance information for mapping |

The main dataset should contain the relevant variables used in the analysis, including:

- `TankID`
- `Acc_Temp`
- `CT_max`
- `CT_min`
- `Length_mm1`
- `Weight_g1`

The geographical dataset should contain region names and corresponding summer and winter thermal tolerance values.

**Note:** The original datasets are not included in this repository unless separately uploaded. Users should ensure that the input files are available in the working directory before running the scripts.

## R Packages Required

The analysis uses the following R packages:

```r
install.packages(c(
  "readr",
  "psych",
  "readxl",
  "RcppDynProg",
  "dplyr",
  "ggpubr",
  "pROC",
  "ggplot2",
  "reshape2",
  "tidyverse",
  "maps",
  "viridis",
  "Hmisc",
  "ggcorrplot",
  "mgcv",
  "cowplot",
  "visreg",
  "ggExtra",
  "sf"
))
```

Load the required packages before running the analysis.

## How to Use

1. Clone or download this repository.
2. Install the required R packages.
3. Place the input CSV files in the project directory.
4. Open the R script in RStudio.
5. Update the working directory or use a project-relative file path.
6. Run the script section by section to perform the analysis and generate graphical outputs.

## Expected Outputs

The analytical workflow generates:

- Descriptive statistical summaries.
- Normality assessment plots and density distributions.
- Boxplots of fish length and weight across acclimation temperatures.
- Kruskal-Wallis and pairwise Wilcoxon test results.
- Correlation analysis and correlation matrices.
- Thermal polygon visualisation.
- Linear regression and GAM model summaries.
- Three-dimensional GAM visualisations.
- Geographical maps showing thermal tolerance patterns.

## Applications

This analytical programme can support:

- Thermal physiology research in marine aquaculture species.
- Assessment of thermal tolerance variability under different acclimation conditions.
- Evaluation of temperature-related responses in silver pompano.
- Research on climate change vulnerability and thermal adaptation in aquaculture.
- Identification of potential geographical patterns in thermal tolerance.

## Software

- **Programming language:** R
- **Recommended environment:** RStudio
- **Statistical modelling:** Linear regression and Generalized Additive Models
- **Data visualisation:** ggplot2 and related R packages

## Developer

**Dr. Abdul Azeez P.**  
Scientist  
ICAR-Central Marine Fisheries Research Institute (ICAR-CMFRI)  
Field Laboratory, Kavaratti, Lakshadweep, India

## Repository

GitHub: https://github.com/azeezpok/

## Acknowledgement

This analytical workflow was developed for research on the thermal tolerance characteristics of silver pompano (*Trachinotus blochii*) and contributes to research on environmental physiology and sustainable marine aquaculture.

## Citation

If you use or adapt this analytical workflow, please acknowledge the repository and its developer.

## License

Please refer to the repository's licence information before reusing or redistributing the code.
