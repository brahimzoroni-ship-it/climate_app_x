# Climate-Sensitive Mortality Intelligence System

An advanced data science and machine learning platform developed at ENSSEA for analyzing climate-sensitive mortality dynamics, environmental stress factors, epidemiological vulnerability, and real-time risk prediction.

---

## Project Overview

Climate change introduces acute and chronic health stressors—ranging from extreme heatwaves and temperature differentials to precipitation anomalies and vegetative stress. The **Climate-Sensitive Mortality Intelligence System** provides a comprehensive end-to-end analytics and decision-support solution comprising:
1. **Robust Data Ingestion & Cleaning**: Automated handling of 4,176 mortality and environmental records.
2. **Advanced Feature Engineering**: Extraction of age cohorts, temperature differentials ($T_{7d} - T_{30d}$), rainfall anomalies, and composite heat stress indices.
3. **Exploratory Data Analysis & Statistical Testing**: Parametric (t-tests), non-parametric (Mann-Whitney), and categorical ($\chi^2$) associations across climatic and demographic dimensions.
4. **Supervised Machine Learning Pipeline**: Training and evaluation of 5 classification models (Logistic Regression, Naive Bayes, LDA, QDA, KNN) with ROC-AUC and PR-AUC validation.
5. **Interactive Shiny Dashboard**: A production-grade dashboard built with `bslib` featuring a modern minimalist light SaaS theme (`#F8FAFC` background, `#FFFFFF` cards, `#2563EB` primary blue, `#0D9488` teal accent), interactive light Leaflet maps, Plotly visualizations, DT data tables, and real-time inference.

---

## Directory Structure

```text
climate_app_x/
├── app.R                     # Main Shiny dashboard application (9 interactive tabs)
├── PROJECT_STATUS.md         # Project milestones and task tracking
├── README.md                 # Project documentation
├── data/
│   └── raw/
│       └── climate.csv       # Raw climate and mortality dataset (4,176 records)
├── models/
│   └── model_results.rds     # Serialized trained ML models, preprocessors, and evaluation metrics
├── R/
│   ├── data_loading.R        # Data ingestion utilities
│   ├── data_cleaning.R       # Data cleaning and factorization
│   ├── feature_engineering.R # Environmental and epidemiological feature extraction
│   ├── eda_analysis.R        # Summary statistics and demographic breakdowns
│   ├── statistical_tests.R   # Hypothesis testing (t-test, Wilcoxon, Chi-Square)
│   ├── model_training.R      # Machine learning model training and evaluation script
│   └── helpers.R             # UI formatters, age categorization, and color palettes
└── tests/
    └── run_tests.R           # Comprehensive test suite for data, cleaning, and model artifacts
```

---

## Installation & Prerequisites

### 1. Required R Version
- R $\ge$ 4.0.0 recommended.

### 2. Required R Packages
Ensure the following packages are installed in your R environment:

```R
install.packages(c(
  "shiny", "bslib", "dplyr", "tidyr", "ggplot2", 
  "plotly", "leaflet", "DT", "lubridate", "caret", 
  "e1071", "pROC", "PRROC"
))
```

---

## Execution Instructions

To launch the interactive Shiny dashboard application:

1. Open R or RStudio in the project root directory (`climate_app_x/`).
2. Run the following command in your R console:

```R
shiny::runApp("app.R")
```

---

## Dashboard Features & Architecture

The Shiny application (`app.R`) utilizes a responsive `bslib` layout with 9 dedicated analytical modules:

1. **Executive Overview**: High-level KPI cards (Total Mortality, Climate-Sensitive Mortality, Mean Temperature, Peak Vulnerable Age) paired with key epidemiological insights and monthly trend charts.
2. **Demographic Analysis**: Multi-dimensional breakdown of mortality across age groups (<5, 5–14, 15–24, 25–44, 45–64, 65+), gender, and regional zones.
3. **Temporal Analysis**: Monthly and yearly mortality trajectories alongside seasonal heat stress density distributions.
4. **Climate & Environment**: Scatter analyses examining temperature vs. precipitation, regional heat stress boxplots, and NDVI (Normalized Difference Vegetation Index) lag impacts.
5. **Geographical Intelligence**: Interactive CARTO dark-themed Leaflet map displaying localized mortality incidents color-coded by climate sensitivity.
6. **Statistical Insights**: Automated t-tests, Wilcoxon Mann-Whitney tests, Chi-Square contingency tests, and interactive numerical correlation heatmaps.
7. **Machine Learning**: Comprehensive comparison table of 5 classifiers across Accuracy, Precision, Recall, Specificity, F1, Balanced Accuracy, ROC-AUC, and PR-AUC, accompanied by ROC curves and confusion matrices.
8. **Real-time Prediction**: Interactive patient and environmental parameter input form with real-time risk classification and probability gauge.
9. **Data Explorer**: Filterable and searchable master dataset data table with CSV export functionality.

---

## Running Validation Tests

To execute the unit test suite verifying data integrity, cleaning functions, feature engineering, and model persistence:

```R
Rscript tests/run_tests.R
```

---

## Authors & Acknowledgments

- **Institution**: ENSSEA (Ecole Nationale Superieure de Statistique et d'Economie Appliquee)
- **Course**: Data Science Master — Machine Learning & R Production Systems
- **Version**: 1.0.0
