# Gold Market Sentiment Analysis - Interactive Dashboard

> **A News-Driven Approach to Gold Price Direction Prediction**  
> Interactive web dashboard available in both **Python / Streamlit (`app.py`)** and **R / Shiny (`app.R`)**, built on the [Gold Market Sentiment dataset](https://www.kaggle.com/datasets/sid321axn/gold-price-prediction-dataset) (Sinha & Khandait, 2000-2019).

---

## Project Overview

This project investigates whether **headline semantics** — sentiment polarity, information time-horizon, and comparative asset framing — can reliably predict short-term gold price direction. The dashboard presents a comprehensive three-stage Exploratory Data Analysis (EDA) across 10,570 annotated financial news headlines spanning February 2000 to February 2019.

### Key Findings

| Finding | Value |
|---|---|
| Total Headlines | 10,570 |
| Positive Sentiment | 41.7% |
| Negative Sentiment | 36.1% |
| Future Information Prevalence | 3.0% (high-signal rarity) |
| Past Information Prevalence | 97.0% |
| Past Info <-> Future Info Correlation | -0.998 (mutually exclusive) |
| Price Up <-> Price Down Correlation | -0.61 (directional exclusivity) |

---

## Project Structure

```
Visu/
├── app.py                          # Main Streamlit application (Python)
├── app.R                           # Main Shiny application (R)
├── R/
│   ├── data_validation.R           # Schema, date, sentiment, duplicate & correlation validation
│   ├── gold_market_analysis.R      # Historical GC=F return matching & statistical tests
│   ├── insights_generator.R        # Dynamic insights, CSV findings, and dynamic plot notes
│   └── modeling.R                  # Chronological 80/20 Logistic Regression, RF, XGBoost
├── report_template.Rmd             # Parameterised R Markdown PDF report template
├── requirements.txt                # Python dependencies
├── README.md                       # Project documentation
├── .gitignore                      # Git exclusions
├── .streamlit/
│   └── config.toml                 # Streamlit theme configuration
├── data/
│   ├── gold-dataset-sinha-khandait.csv   # News corpus (10,570 raw / 10,405 valid-date rows)
│   └── gold_prices_historical.csv        # Historical COMEX Gold (GC=F) daily prices (2000-2026)
├── gold_eda_plots.R                # R script that generated static EDA figures
├── gold_proposal.tex               # LaTeX project proposal
├── gold_proposal_pdf.Rmd           # R Markdown version of the proposal
├── gold_market_sentiment_proposal.Rmd   # Extended R Markdown report
├── Fig01_Univariate_Sentiment_Distribution.png
├── Fig02_Univariate_Annual_Volume.png
├── Fig03_Univariate_Binary_Prevalence.png
├── Fig04_Univariate_Monthly_Seasonality.png
├── Fig05_Bivariate_Direction_by_Sentiment.png
├── Fig06_Bivariate_Sentiment_Over_Time.png
├── Fig07_Bivariate_AssetComparison_by_Sentiment.png
├── Fig08_Bivariate_Direction_Rate_by_Year.png
├── Fig09_Multivariate_Correlation_Heatmap.png
├── Fig10_Multivariate_Sentiment_Direction_InfoType.png
├── Fig11_Multivariate_Annual_Stacked_Sentiment.png
└── Fig12_Multivariate_Month_Sentiment_Heatmap.png
```

---

## Setup & Installation

### Option A: Python / Streamlit (`app.py`)

```bash
pip install -r requirements.txt
streamlit run app.py
```

The app opens at **http://localhost:8501**.

### Option B: R / Shiny (`app.R`)

Install the required R packages:

```r
install.packages(c(
  "shiny", "tidyverse", "ggplot2", "scales", "gridExtra",
  "corrplot", "GGally", "plotly", "rmarkdown", "knitr", "kableExtra",
  "DT", "lubridate", "randomForest", "xgboost", "pROC", "PRROC", "htmlwidgets"
))
```

Run the Shiny app:

```bash
Rscript -e "shiny::runApp('app.R', port = 8502, launch.browser = TRUE)"
```

The dataset is bundled at `data/gold-dataset-sinha-khandait.csv`, and both `app.py` and `app.R` also support uploading a CSV directly from the sidebar if needed.

---

## Dashboard Pages

### Home / Overview
- Project title, objective, and problem statement
- KPI cards with key metrics computed from the dataset
- EDA figure gallery (static R-generated plots)
- Methodology summary

### Data Exploration
- Dataset dimensions and variable dictionary
- Interactive filterable data table with keyword search and CSV export
- Descriptive statistics for all variables
- Missing value analysis
- Interactive Pearson correlation heatmap

### Analysis & Visualisations

**Univariate:**
- Sentiment distribution (bar chart)
- Annual headline volume with event annotations (GFC, Gold Peak)
- Binary indicator prevalence
- Monthly seasonality

**Bivariate:**
- Price direction by sentiment (stacked bar)
- Annual sentiment composition trend (line chart)
- Asset comparison rate by sentiment
- Annual price direction rate

**Multivariate:**
- Correlation heatmap of binary indicators
- Three-way facet: sentiment x direction x info time-horizon
- Annual stacked sentiment bar
- Month x sentiment heatmap

### Insights & Conclusions
- Structured findings from all three EDA stages
- Practical implications for modelling
- Future work: Logistic Regression, Random Forest/XGBoost, LSTM, FinBERT
- Downloadable findings summary CSV

---

## Deploy on Streamlit Community Cloud

1. Push this repository to GitHub (the `data/` CSV is already included).
2. Go to [share.streamlit.io](https://share.streamlit.io) and sign in.
3. Click **New app** -> select your repository, branch `main`, and set the main file path to `app.py`.
4. Click **Deploy**.

---

## Data Source

**Gold Market Sentiment Dataset**  
Sinha, N. & Khandait, T. (2019).  
Annotated corpus of 10,570 gold-market headlines from MarketWatch, spanning February 2000 - February 2019.  
Available at: [Kaggle](https://www.kaggle.com/datasets/sid321axn/gold-price-prediction-dataset)

---

## Tech Stack

| Tool | Purpose |
|---|---|
| **Python / Streamlit** | Web application framework (`app.py`) |
| **R / Shiny** | Web application framework (`app.R`) |
| **tidyverse / ggplot2 / scales / gridExtra** | Data wrangling & static/layered plots |
| **corrplot / GGally** | Correlation & multivariate analysis |
| **Plotly** | Interactive visualisations |
| **R Markdown / knitr / kableExtra** | Reporting & formatted tables |
