# Gold Market Sentiment Analysis – Interactive Dashboard

> **A News-Driven Approach to Gold Price Direction Prediction**  
> Interactive Streamlit web application built on the [Gold Market Sentiment dataset](https://www.kaggle.com/datasets/sid321axn/gold-price-prediction-dataset) (Sinha & Khandait, 2000–2019).

---

## 📌 Project Overview

This project investigates whether **headline semantics** — sentiment polarity, information time-horizon, and comparative asset framing — can reliably predict short-term gold price direction. The dashboard presents a comprehensive three-stage Exploratory Data Analysis (EDA) across 10,570 annotated financial news headlines spanning February 2000 to February 2019.

### Key Findings

| Finding | Value |
|---|---|
| Total Headlines | 10,570 |
| Positive Sentiment | 41.7% |
| Negative Sentiment | 36.1% |
| Sentiment–Direction Alignment | ~85% (Positive→Up), ~83% (Negative→Down) |
| Future Information Prevalence | ~3% (high-signal rarity) |
| Past Info ↔ Future Info Correlation | −0.998 (mutually exclusive) |
| Price Up ↔ Price Down Correlation | −0.61 (directional exclusivity) |

---

## 🗂️ Project Structure

```
Visu/
├── app.py                          # Main Streamlit application
├── requirements.txt                # Python dependencies
├── README.md                       # This file
├── .gitignore                      # Git exclusions
├── .streamlit/
│   └── config.toml                 # Streamlit theme & server config
├── data/
│   └── gold-dataset-sinha-khandait.csv   # Dataset (download separately — see below)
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

## ⚙️ Setup & Installation

### Prerequisites

- Python 3.9 or later
- pip

### 1. Clone the Repository

```bash
git clone <your-repository-url>
cd Visu
```

### 2. Install Dependencies

```bash
pip install -r requirements.txt
```

### 3. Add the Dataset

Download the dataset from Kaggle:

👉 [Gold Dataset – Sinha & Khandait (Kaggle)](https://www.kaggle.com/datasets/sid321axn/gold-price-prediction-dataset)

Place the CSV file at:

```
data/gold-dataset-sinha-khandait.csv
```

The app will also check the original R-script path as a fallback.

### 4. Run the Dashboard

```bash
streamlit run app.py
```

The app opens at **http://localhost:8501**

---

## 📊 Dashboard Pages

### 🏠 Home / Overview
- Project title, objective, and problem statement
- KPI cards with key metrics from the analysis
- EDA figure gallery (static R-generated plots)
- Methodology summary

### 🔍 Data Exploration
- Dataset dimensions and variable dictionary
- Interactive filterable data table with keyword search
- Descriptive statistics for all variables
- Missing value analysis
- Interactive Pearson correlation heatmap

### 📊 Analysis & Visualisations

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
- Three-way facet: sentiment × direction × info time-horizon
- Annual stacked sentiment bar
- Month × sentiment heatmap

### 📈 Insights & Conclusions
- Structured findings from all three EDA stages
- Practical implications for modelling
- Future work: Logistic Regression, Random Forest/XGBoost, LSTM, FinBERT
- Downloadable findings summary CSV

---

## 🌐 Deploy on Streamlit Community Cloud

1. Push this repository to GitHub (make sure the `data/` folder with the CSV is included, **or** document clearly that users must supply it).
2. Go to [share.streamlit.io](https://share.streamlit.io) and sign in.
3. Click **New app** → select your repository, branch `main`, and set the main file path to `app.py`.
4. Click **Deploy**.

> **Note on the dataset:** If you cannot commit the CSV to GitHub (file size / licensing), use Streamlit Secrets or load from an external URL. Update `DATA_PATHS` in `app.py` accordingly.

---

## 📚 Data Source

**Gold Market Sentiment Dataset**  
Sinha, N. & Khandait, T. (2019).  
Annotated corpus of 10,570 gold-market headlines from MarketWatch, spanning February 2000 – February 2019.  
Available at: [Kaggle](https://www.kaggle.com/datasets/sid321axn/gold-price-prediction-dataset)

---

## 🛠️ Tech Stack

| Tool | Purpose |
|---|---|
| **Python 3.x** | Core language |
| **Streamlit** | Web application framework |
| **Plotly** | Interactive visualisations |
| **Pandas** | Data manipulation |
| **NumPy** | Numerical operations |
| **R / ggplot2** | Static EDA figures (source: `gold_eda_plots.R`) |

---

*Dashboard built with Streamlit & Plotly · Proposal compiled with R Markdown and LaTeX*
