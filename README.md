# Capstone Data Analytics Project: Esophageal Cancer Analysis

## Project Overview

This project analyzes the relationship between alcohol consumption, tobacco use, and esophageal cancer using the built-in R dataset `esoph`. The analysis follows a comprehensive workflow from data exploration to interactive visualization.

## Dataset

The `esoph` dataset is a built-in R dataset that contains data on esophageal cancer cases in Ille-et-Vilaine, France. It includes information about:
- Age groups
- Alcohol consumption levels
- Tobacco consumption levels
- Number of cases and controls

## Project Structure

```
.
├── data/           # Raw and processed data files
├── scripts/        # R, Power BI, and Shiny scripts
│   ├── 01_data_loading.R
│   ├── 02_data_cleaning.R
│   ├── 03_eda.R
│   ├── 04_statistical_analysis.R
│   ├── 05_interactive_viz.R (or Shiny app)
│   └── 06_insights_conclusion.R
├── outputs/        # Generated figures and results
├── docs/           # Reports and documentation
└── README.md       # This file
```

## Scripts Overview

1. **01_data_loading.R**: Load and explore the structure of the esoph dataset
2. **02_data_cleaning.R**: Clean, preprocess, and prepare the data
3. **03_eda.R**: Exploratory data analysis with visualizations
4. **04_statistical_analysis.R**: Statistical modeling and hypothesis testing
5. **05_interactive_viz.R**: Interactive visualization (Shiny app or Power BI)
6. **06_insights_conclusion.R**: Generate final insights and conclusions

## Requirements

### R Packages
- `tidyverse` (dplyr, ggplot2, tidyr)
- `shiny` (for interactive visualization)
- `DT` (for interactive tables)
- `corrplot` (for correlation plots)
- `knitr` (for reporting)

### Installation
```r
install.packages(c("tidyverse", "shiny", "DT", "corrplot", "knitr"))
```

## How to Run

### Quick Start (Run All Scripts)

```r
# Set working directory
setwd("D:/Capstone Project")

# Run all scripts at once
source("run_all_scripts.R")
```

This will execute all analysis scripts and generate all outputs automatically.

### Run Scripts Individually

1. Open R or RStudio
2. Set your working directory to the project folder: `setwd("D:/Capstone Project")`
3. Run scripts in numerical order:
   ```r
   source("scripts/01_data_loading.R")
   source("scripts/02_data_cleaning_preprocessing.R")
   source("scripts/03_eda.R")
   source("scripts/04_statistical_analysis.R")
   ```
4. Outputs will be saved in the `outputs/` folder

### Interactive Dashboard

```r
source("scripts/05_rshiny_dashboard.R")
shinyApp(ui = ui, server = server)
```

### Final Report

```r
rmarkdown::render("scripts/06_insights_conclusion.Rmd")
```

**For detailed instructions, see `HOW_TO_RUN.md`**

## Notes

- All scripts are well-documented with comments
- Each script can be run independently (after previous scripts have been run)
- Results are saved to the `outputs/` folder for easy access
- The project follows best practices for reproducibility

