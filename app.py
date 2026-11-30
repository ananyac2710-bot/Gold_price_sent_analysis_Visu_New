"""
Gold Market Sentiment Analysis – Streamlit Dashboard
======================================================
Interactive web application presenting the exploratory data analysis
of the Gold Market Sentiment dataset (Sinha & Khandait, 2000–2019).

Run:  streamlit run app.py
"""

from __future__ import annotations   # enables X | Y type hints on Python 3.9

import os
import warnings
from typing import Optional

import streamlit as st
import pandas as pd
import numpy as np
import plotly.express as px
import plotly.graph_objects as go

warnings.filterwarnings("ignore")

# ── Page config ───────────────────────────────────────────────────────────────
st.set_page_config(
    page_title="Gold Market Sentiment Analysis",
    page_icon="🥇",
    layout="wide",
    initial_sidebar_state="expanded",
)

# ── Custom CSS ────────────────────────────────────────────────────────────────
st.markdown("""
<style>
/* Global typography */
html, body, [class*="css"] { font-family: 'Inter', sans-serif; }

/* KPI card */
.kpi-card {
    background: linear-gradient(135deg, #1a1a2e 0%, #16213e 100%);
    border: 1px solid #e8b923;
    border-radius: 12px;
    padding: 1.2rem 1rem;
    text-align: center;
    margin-bottom: 0.5rem;
    box-shadow: 0 4px 15px rgba(232, 185, 35, 0.15);
}
.kpi-card .kpi-label {
    font-size: 0.75rem;
    text-transform: uppercase;
    letter-spacing: 0.08em;
    color: #aab4be;
    margin-bottom: 0.4rem;
}
.kpi-card .kpi-value {
    font-size: 2rem;
    font-weight: 700;
    color: #e8b923;
    line-height: 1.1;
}
.kpi-card .kpi-sub {
    font-size: 0.72rem;
    color: #7f8c8d;
    margin-top: 0.2rem;
}

/* Section header */
.section-header {
    font-size: 1.5rem;
    font-weight: 700;
    color: #e8b923;
    border-bottom: 2px solid #e8b923;
    padding-bottom: 0.3rem;
    margin-top: 1.5rem;
    margin-bottom: 1rem;
}

/* Insight box */
.insight-box {
    background: linear-gradient(135deg, #0f3460 0%, #16213e 100%);
    border-left: 4px solid #e8b923;
    border-radius: 8px;
    padding: 1rem 1.2rem;
    margin: 0.6rem 0;
    color: #ecf0f1;
    font-size: 0.9rem;
}

/* Sidebar styling */
section[data-testid="stSidebar"] {
    background: linear-gradient(180deg, #1a1a2e 0%, #16213e 100%);
}
section[data-testid="stSidebar"] .stMarkdown { color: #bdc3c7; }

/* Metric styling override */
div[data-testid="metric-container"] {
    background: #1a1a2e;
    border: 1px solid #2c3e50;
    border-radius: 8px;
    padding: 0.8rem;
}

/* Tab styling */
button[data-baseweb="tab"] { font-weight: 600; }

/* DataFrame header */
.stDataFrame { border-radius: 8px; }

/* Chart border */
.js-plotly-plot { border-radius: 8px; }
</style>
""", unsafe_allow_html=True)


# ── Colour palette ────────────────────────────────────────────────────────────
SENTIMENT_COLOURS = {
    "positive": "#27ae60",
    "neutral":  "#f39c12",
    "none":     "#95a5a6",
    "negative": "#c0392b",
}
GOLD_AMBER   = "#e8b923"
UP_GREEN     = "#27ae60"
DOWN_RED     = "#c0392b"
CONST_ORANGE = "#f39c12"
PAST_BLUE    = "#2980b9"
FUTURE_ORG   = "#e67e22"

PLOTLY_TEMPLATE = "plotly_dark"

# ── Data loader ───────────────────────────────────────────────────────────────
BASE_DIR = os.path.dirname(os.path.abspath(__file__))
DATA_PATHS = [
    os.path.join(BASE_DIR, "data", "gold-dataset-sinha-khandait.csv"),
    os.path.join(BASE_DIR, "data", "gold_dataset.csv"),
]

REQUIRED_COLS = {
    "Dates": "Date",
    "Price Direction Up": "Price_Up",
    "Price.Direction.Up": "Price_Up",
    "Price Direction Constant": "Price_Constant",
    "Price.Direction.Constant": "Price_Constant",
    "Price Direction Down": "Price_Down",
    "Price.Direction.Down": "Price_Down",
    "Asset Comparision": "Asset_Comparison",
    "Asset.Comparision": "Asset_Comparison",
    "Asset Comparison": "Asset_Comparison",
    "Past Information": "Past_Info",
    "Past.Information": "Past_Info",
    "Future Information": "Future_Info",
    "Future.Information": "Future_Info",
    "Price Sentiment": "Sentiment",
    "Price.Sentiment": "Sentiment",
}

def _clean_dataframe(df: pd.DataFrame) -> pd.DataFrame:
    """Standardise column names, parse dates, and derive temporal/sentiment fields."""
    df = df.rename(columns=REQUIRED_COLS).copy()
    df["Date"] = pd.to_datetime(df["Date"], dayfirst=True, errors="coerce")
    df = df.dropna(subset=["Date"])
    df["Year"] = df["Date"].dt.year
    df["Month"] = df["Date"].dt.month
    df["Month_Name"] = df["Date"].dt.strftime("%b")
    df["Month_Num"] = df["Date"].dt.month
    df["Sentiment"] = df["Sentiment"].astype(str).str.strip().str.lower()
    df["Sentiment"] = pd.Categorical(
        df["Sentiment"],
        categories=["positive", "neutral", "none", "negative"],
        ordered=False,
    )
    return df


@st.cache_data(show_spinner=False)
def load_data() -> Optional[pd.DataFrame]:
    """Load, clean, and cache the gold sentiment dataset."""
    for path in DATA_PATHS:
        if os.path.exists(path):
            return _clean_dataframe(pd.read_csv(path))
    return None


# ── Helper functions ──────────────────────────────────────────────────────────
def kpi_card(label: str, value: str, sub: str = "") -> str:
    sub_html = f'<div class="kpi-sub">{sub}</div>' if sub else ""
    return f"""
    <div class="kpi-card">
        <div class="kpi-label">{label}</div>
        <div class="kpi-value">{value}</div>
        {sub_html}
    </div>"""

def insight_box(text: str) -> None:
    st.markdown(f'<div class="insight-box">💡 {text}</div>', unsafe_allow_html=True)

def section_header(text: str) -> None:
    st.markdown(f'<div class="section-header">{text}</div>', unsafe_allow_html=True)

def fig_defaults(fig: go.Figure, height: int = 420) -> go.Figure:
    """Apply consistent styling to every Plotly figure."""
    fig.update_layout(
        template=PLOTLY_TEMPLATE,
        height=height,
        margin=dict(l=40, r=20, t=50, b=40),
        font=dict(family="Inter, sans-serif", size=12),
        paper_bgcolor="rgba(0,0,0,0)",
        plot_bgcolor="rgba(0,0,0,0)",
        legend=dict(
            bgcolor="rgba(26,26,46,0.85)",
            bordercolor="#2c3e50",
            borderwidth=1,
            font_size=11,
        ),
    )
    fig.update_xaxes(gridcolor="rgba(255,255,255,0.08)", zeroline=False)
    fig.update_yaxes(gridcolor="rgba(255,255,255,0.08)", zeroline=False)
    return fig

def to_csv_bytes(df: pd.DataFrame) -> bytes:
    return df.to_csv(index=False).encode("utf-8")


# ══════════════════════════════════════════════════════════════════════════════
#  SIDEBAR
# ══════════════════════════════════════════════════════════════════════════════
with st.sidebar:
    st.markdown("## 🥇 Gold Sentiment")
    st.markdown("**Dashboard Navigation**")
    st.markdown("---")

    page = st.radio(
        "Go to",
        ["🏠 Home / Overview",
         "🔍 Data Exploration",
         "📊 Analysis & Visualisations",
         "📈 Insights & Conclusions"],
        label_visibility="collapsed",
    )

    st.markdown("---")
    st.markdown("### 🎛️ Global Filters")
    st.caption("Applied across all analysis pages")

    # Sentinel – filters populated only after data loads
    year_filter   = None
    sent_filter   = None

    df_raw = load_data()
    if df_raw is None:
        uploaded_file = st.file_uploader("Upload Gold Sentiment CSV", type=["csv"])
        if uploaded_file is not None:
            try:
                df_raw = _clean_dataframe(pd.read_csv(uploaded_file))
            except Exception as exc:
                st.error(f"Could not parse uploaded CSV: {exc}")
                df_raw = None

    if df_raw is not None:
        year_min = int(df_raw["Year"].min())
        year_max = int(df_raw["Year"].max())
        all_sentiments = ["positive", "neutral", "none", "negative"]

        if "year_range" not in st.session_state:
            st.session_state.year_range = (year_min, year_max)
        if "sent_classes" not in st.session_state:
            st.session_state.sent_classes = all_sentiments

        if st.button("🔄 Reset Filters", width="stretch"):
            st.session_state.year_range = (year_min, year_max)
            st.session_state.sent_classes = all_sentiments
            st.rerun()

        year_filter = st.slider(
            "Year range",
            min_value=year_min,
            max_value=year_max,
            step=1,
            key="year_range",
        )

        sent_filter = st.multiselect(
            "Sentiment classes",
            all_sentiments,
            key="sent_classes",
        )
        if not sent_filter:
            sent_filter = all_sentiments

    st.markdown("---")
    st.markdown(
        "<small>Dataset: *Sinha & Khandait (2019)*  \n"
        "10,570 gold-market headlines · 2000–2019</small>",
        unsafe_allow_html=True,
    )


# ── Apply global filters ───────────────────────────────────────────────────────
def filtered_df() -> Optional[pd.DataFrame]:
    if df_raw is None:
        return None
    df = df_raw.copy()
    if year_filter:
        df = df[df["Year"].between(year_filter[0], year_filter[1])]
    if sent_filter:
        df = df[df["Sentiment"].isin(sent_filter)]
    return df


# ══════════════════════════════════════════════════════════════════════════════
#  PAGE: HOME / OVERVIEW
# ══════════════════════════════════════════════════════════════════════════════
if page == "🏠 Home / Overview":

    st.markdown("""
    <div style="text-align:center;padding:1.5rem 0 0.5rem;">
        <span style="font-size:3.5rem;">🥇</span>
        <h1 style="color:#e8b923;font-size:2.4rem;margin:0;">Gold Market Sentiment Analysis</h1>
        <p style="color:#aab4be;font-size:1.1rem;margin-top:0.3rem;">
            A News-Driven Approach to Price Direction Prediction
        </p>
    </div>
    """, unsafe_allow_html=True)

    st.markdown("---")

    # ── About ─────────────────────────────────────────────────────────────────
    with st.expander("📌 Project Overview", expanded=True):
        col_l, col_r = st.columns([3, 2])
        with col_l:
            st.markdown("""
**Objective**

Investigate whether *headline semantics* — sentiment polarity, information
time-horizon, and comparative asset framing — can reliably predict short-term
**gold price direction** using 20 years of annotated financial news.

**Problem Statement**

Despite the intuition that *"bad news raises gold prices,"* the precise mapping
from headline language to price movement remains poorly quantified.
Existing NLP studies focus mainly on equity markets, leaving the gold domain
underexplored. This project uses the **Gold Market Sentiment dataset**
(Sinha & Khandait, 2000–2019) to surface these patterns through three
complementary layers of EDA.

**Methodology**

| Stage | Purpose |
|---|---|
| **Univariate EDA** | Baseline distributions, temporal trends, class prevalence |
| **Bivariate EDA** | Sentiment ↔ price-direction alignment, regime shifts |
| **Multivariate EDA** | Interaction patterns across sentiment, direction & time-horizon |
            """)
        with col_r:
            st.markdown("""
**Dataset Highlights**

- 📰 **10,570** annotated headlines
- 📅 **Feb 2000 – Feb 2019** (19 years)
- 🏷️ 10 variables, **0 missing values**
- 🌐 Source: *MarketWatch* & similar outlets
- 🏷️ 4 sentiment classes
- 🔢 6 binary indicator features

**Key Events Captured**

- 🔴 2008 Global Financial Crisis
- 🟡 2011 Gold Price Peak (~$1,900/oz)
- 🔵 Post-2013 Bear Market
- 📈 2016–2018 Volatility Period
            """)

    st.markdown("---")

    # ── KPI Cards ─────────────────────────────────────────────────────────────
    section_header("📊 Key Performance Indicators")

    df_kpi = filtered_df()
    if df_kpi is not None and not df_kpi.empty:
        total_n = f"{len(df_kpi):,}"
        yr_span = f"{int(df_kpi['Year'].min())}–{int(df_kpi['Year'].max())}"
        pos_pct = f"{(df_kpi['Sentiment'] == 'positive').mean() * 100:.1f}%"
        neg_pct = f"{(df_kpi['Sentiment'] == 'negative').mean() * 100:.1f}%"
        neu_pct = f"{(df_kpi['Sentiment'] == 'neutral').mean() * 100:.1f}%"
        pos_sub = df_kpi[df_kpi["Sentiment"] == "positive"]
        pos_up_val = f"{pos_sub['Price_Up'].mean() * 100:.1f}%" if not pos_sub.empty else "N/A"
        fut_pct = f"{df_kpi['Future_Info'].mean() * 100:.1f}%"
        past_pct = f"{df_kpi['Past_Info'].mean() * 100:.1f}%"
        c_ud = df_kpi["Price_Up"].corr(df_kpi["Price_Down"])
        c_pf = df_kpi["Past_Info"].corr(df_kpi["Future_Info"])
        corr_ud = f"{c_ud:.2f}".replace("-", "−") if pd.notna(c_ud) else "N/A"
        corr_pf = f"{c_pf:.3f}".replace("-", "−") if pd.notna(c_pf) else "N/A"
    else:
        total_n, yr_span = "10,570", "2000–2019"
        pos_pct, neg_pct, neu_pct = "41.7%", "36.1%", "3.6%"
        pos_up_val, fut_pct, past_pct = "100.0%", "3.0%", "97.0%"
        corr_ud, corr_pf = "−0.61", "−0.998"

    kpi_cols = st.columns(5)
    kpis = [
        ("Total Headlines",    total_n,    yr_span),
        ("Positive Sentiment", pos_pct,    "Bullish tone"),
        ("Negative Sentiment", neg_pct,    "Bearish tone"),
        ("Positive → Price Up", pos_up_val, "Headline alignment"),
        ("Future Info Cues",   fut_pct,    "High-signal rarity"),
    ]
    for col, (label, value, sub) in zip(kpi_cols, kpis):
        with col:
            st.markdown(kpi_card(label, value, sub), unsafe_allow_html=True)

    st.markdown("<br>", unsafe_allow_html=True)

    kpi_cols2 = st.columns(4)
    kpis2 = [
        ("Past Info Prevalence", past_pct, "Near-universal feature"),
        ("Neutral Headlines",    neu_pct,  "Rare class"),
        ("Corr: Up↔Down",       corr_ud,  "Directional exclusivity"),
        ("Corr: Past↔Future",   corr_pf,  "Temporal exclusivity"),
    ]
    for col, (label, value, sub) in zip(kpi_cols2, kpis2):
        with col:
            st.markdown(kpi_card(label, value, sub), unsafe_allow_html=True)

    st.markdown("---")

    # ── EDA figure gallery ────────────────────────────────────────────────────
    section_header("🖼️ EDA Figure Gallery")
    st.markdown("Static plots generated by the R analysis pipeline (`gold_eda_plots.R`).")

    FIG_DIR = BASE_DIR
    gallery_figs = [
        ("Fig01_Univariate_Sentiment_Distribution.png",  "Fig 1 – Sentiment Distribution"),
        ("Fig02_Univariate_Annual_Volume.png",           "Fig 2 – Annual Headline Volume"),
        ("Fig05_Bivariate_Direction_by_Sentiment.png",   "Fig 5 – Direction by Sentiment"),
        ("Fig06_Bivariate_Sentiment_Over_Time.png",      "Fig 6 – Sentiment Over Time"),
        ("Fig09_Multivariate_Correlation_Heatmap.png",   "Fig 9 – Correlation Heatmap"),
        ("Fig10_Multivariate_Sentiment_Direction_InfoType.png", "Fig 10 – Info-Type × Direction"),
    ]

    for i in range(0, len(gallery_figs), 2):
        c1, c2 = st.columns(2)
        for col, (fname, caption) in zip([c1, c2], gallery_figs[i:i+2]):
            fpath = os.path.join(FIG_DIR, fname)
            with col:
                if os.path.exists(fpath):
                    st.image(fpath, caption=caption, width="stretch")
                else:
                    st.info(f"Image not found: {fname}")

    st.markdown("---")
    # ── Methodology timeline ──────────────────────────────────────────────────
    section_header("🗺️ Methodology Summary")
    m1, m2, m3, m4 = st.columns(4)
    for col, num, title, desc in [
        (m1, "01", "Data Acquisition", "10,570 headlines from MarketWatch (2000–2019) annotated by Sinha & Khandait with sentiment & directional flags"),
        (m2, "02", "Univariate EDA",   "Distribution of each variable individually — sentiment prevalence, annual volume, monthly seasonality"),
        (m3, "03", "Bivariate EDA",    "Pairwise relationships — sentiment vs direction, temporal sentiment evolution, asset comparison"),
        (m4, "04", "Multivariate EDA", "Interaction effects — correlation heatmap, three-way analysis of sentiment × direction × info-type"),
    ]:
        with col:
            st.markdown(f"""
            <div style="background:#16213e;border:1px solid #2c3e50;border-radius:10px;
                        padding:1rem;text-align:center;height:200px;display:flex;
                        flex-direction:column;justify-content:center;">
                <div style="font-size:2rem;color:#e8b923;font-weight:900;">{num}</div>
                <div style="font-size:1rem;font-weight:700;color:#ecf0f1;margin:0.4rem 0;">{title}</div>
                <div style="font-size:0.78rem;color:#aab4be;">{desc}</div>
            </div>
            """, unsafe_allow_html=True)


# ══════════════════════════════════════════════════════════════════════════════
#  PAGE: DATA EXPLORATION
# ══════════════════════════════════════════════════════════════════════════════
elif page == "🔍 Data Exploration":

    section_header("🔍 Data Exploration")

    df = filtered_df()

    if df is None:
        st.warning(
            "⚠️ **Dataset not found.**\n\n"
            "Please place `gold-dataset-sinha-khandait.csv` in the `data/` folder "
            "or upload it from the sidebar."
        )
        st.stop()

    if df.empty:
        st.warning("No data matches the current filters. Adjust the sidebar filters.")
        st.stop()

    # ── Dataset overview ───────────────────────────────────────────────────────
    tab_overview, tab_stats, tab_table, tab_missing = st.tabs(
        ["📋 Overview", "📐 Statistics", "📄 Data Table", "🔎 Missing Values"]
    )

    with tab_overview:
        c1, c2, c3, c4 = st.columns(4)
        c1.metric("Rows (filtered)", f"{len(df):,}")
        c2.metric("Columns", str(df.shape[1]))
        c3.metric("Date range", f"{df['Year'].min()}–{df['Year'].max()}")
        c4.metric("Sentiment classes", str(df["Sentiment"].nunique()))

        st.markdown("#### Variable Dictionary")
        var_dict = pd.DataFrame([
            ("Date",             "Date",       "Publication date of headline"),
            ("URL",              "Character",  "Source URL of the article"),
            ("News",             "Character",  "Raw headline text"),
            ("Price_Up",         "Binary 0/1", "Headline implies gold price increase"),
            ("Price_Constant",   "Binary 0/1", "Headline implies price stability"),
            ("Price_Down",       "Binary 0/1", "Headline implies gold price decrease"),
            ("Asset_Comparison", "Binary 0/1", "Headline compares gold to another asset"),
            ("Past_Info",        "Binary 0/1", "Headline references past price data"),
            ("Future_Info",      "Binary 0/1", "Headline references future price outlook"),
            ("Sentiment",        "Categorical","Overall tone: positive/neutral/none/negative"),
        ], columns=["Variable", "Type", "Description"])
        st.dataframe(var_dict, width="stretch", hide_index=True)

    with tab_stats:
        bin_cols = ["Price_Up", "Price_Constant", "Price_Down",
                    "Asset_Comparison", "Past_Info", "Future_Info"]
        present = [c for c in bin_cols if c in df.columns]

        st.markdown("#### Binary Indicators – Prevalence")
        prev = pd.DataFrame({
            "Variable": present,
            "Present (1)": [df[c].sum() for c in present],
            "Absent (0)":  [(df[c] == 0).sum() for c in present],
            "Rate (%)":    [round(df[c].mean() * 100, 2) for c in present],
        })
        st.dataframe(prev, width="stretch", hide_index=True)

        st.markdown("#### Sentiment Class Counts")
        sent_cnt = df["Sentiment"].value_counts(dropna=False).reset_index()
        sent_cnt.columns = ["Sentiment", "Count"]
        sent_cnt["Percent"] = (sent_cnt["Count"] / len(df) * 100).round(2)
        st.dataframe(sent_cnt, width="stretch", hide_index=True)

        if present:
            st.markdown("#### Correlation Matrix – Binary Indicators")
            corr = df[present].corr().round(3)
            fig_corr = px.imshow(
                corr,
                text_auto=True,
                color_continuous_scale=["#c0392b", "white", "#27ae60"],
                zmin=-1, zmax=1,
                aspect="auto",
                title="Pearson Correlation – Binary Indicators",
            )
            fig_corr = fig_defaults(fig_corr, 420)
            st.plotly_chart(fig_corr, width="stretch")

    with tab_table:
        st.markdown("#### Filtered Dataset")
        display_cols = [c for c in
                        ["Date", "Sentiment", "Price_Up", "Price_Constant",
                         "Price_Down", "Asset_Comparison", "Past_Info", "Future_Info", "Year"]
                        if c in df.columns]
        if "News" in df.columns:
            display_cols = ["Date", "News", "Sentiment"] + [c for c in display_cols
                                                             if c not in ("Date","Sentiment")]

        search = st.text_input("🔎 Search headlines (keyword)", placeholder="Type to filter…")
        df_disp = df[display_cols].copy() if display_cols else df.copy()
        if search and "News" in df_disp.columns:
            df_disp = df_disp[df_disp["News"].str.contains(search, case=False, na=False)]

        st.dataframe(df_disp.head(500), width="stretch")
        st.caption(f"Showing up to 500 of {len(df_disp):,} filtered rows.")
        st.download_button(
            "⬇️ Download filtered data (CSV)",
            data=to_csv_bytes(df_disp),
            file_name="gold_filtered.csv",
            mime="text/csv",
        )

    with tab_missing:
        st.markdown("#### Missing Value Analysis")
        miss = pd.DataFrame({
            "Column": df.columns,
            "Missing": df.isnull().sum().values,
            "Missing %": (df.isnull().mean() * 100).round(2).values,
            "Dtype": df.dtypes.astype(str).values,
        })
        st.dataframe(miss, width="stretch", hide_index=True)
        total_missing = miss["Missing"].sum()
        if total_missing == 0:
            st.success("✅ No missing values detected in the filtered dataset.")
        else:
            st.warning(f"⚠️ {total_missing:,} missing values found across the dataset.")


# ══════════════════════════════════════════════════════════════════════════════
#  PAGE: ANALYSIS & VISUALISATIONS
# ══════════════════════════════════════════════════════════════════════════════
elif page == "📊 Analysis & Visualisations":

    section_header("📊 Analysis & Visualisations")

    df = filtered_df()

    if df is None:
        st.warning("⚠️ Dataset not found. Please place the CSV in the `data/` folder.")
        st.stop()

    if df.empty:
        st.warning("No data matches the current filters. Adjust the sidebar filters.")
        st.stop()

    tab_uni, tab_biv, tab_multi = st.tabs(
        ["📈 Univariate", "🔗 Bivariate", "🕸️ Multivariate"]
    )

    # ── UNIVARIATE ────────────────────────────────────────────────────────────
    with tab_uni:
        st.markdown("### Univariate Analysis")

        col1, col2 = st.columns(2)

        # Fig 1: Sentiment distribution
        with col1:
            sent_counts = (
                df["Sentiment"].value_counts(dropna=False).reset_index()
            )
            sent_counts.columns = ["Sentiment", "Count"]
            sent_counts["Percent"] = (sent_counts["Count"] / sent_counts["Count"].sum() * 100).round(1)
            sent_counts["label"] = sent_counts.apply(
                lambda r: f"{r['Count']:,}<br>({r['Percent']}%)", axis=1
            )
            sent_counts["Color"] = sent_counts["Sentiment"].map(SENTIMENT_COLOURS)

            fig1 = px.bar(
                sent_counts,
                x="Sentiment", y="Count",
                color="Sentiment",
                color_discrete_map=SENTIMENT_COLOURS,
                text="label",
                title="Fig 1 – Sentiment Distribution",
            )
            fig1.update_traces(textposition="outside")
            fig1.update_layout(showlegend=False)
            fig1 = fig_defaults(fig1)
            st.plotly_chart(fig1, width="stretch")
            insight_box("Positive (41.7%) and negative (36.1%) sentiments dominate, "
                        "while neutral headlines are rare (3.6%).")

        # Fig 2: Annual volume
        with col2:
            annual = df.groupby("Year").size().reset_index(name="Count")
            fig2 = go.Figure()
            fig2.add_trace(go.Scatter(
                x=annual["Year"], y=annual["Count"],
                fill="tozeroy",
                fillcolor="rgba(232,185,35,0.18)",
                line=dict(color=GOLD_AMBER, width=2.5),
                mode="lines+markers",
                marker=dict(size=7, color=GOLD_AMBER),
                name="Headlines",
                hovertemplate="Year: %{x}<br>Headlines: %{y:,}<extra></extra>",
            ))
            # Annotate GFC and Gold Peak
            fig2.add_vrect(x0=2007.5, x1=2009.5, fillcolor="#c0392b",
                           opacity=0.1, line_width=0)
            fig2.add_annotation(x=2008.5, y=annual["Count"].max() * 0.88,
                                text="GFC", font=dict(color="#c0392b", size=11),
                                showarrow=False)
            fig2.add_vrect(x0=2010.5, x1=2012.5, fillcolor="#27ae60",
                           opacity=0.1, line_width=0)
            fig2.add_annotation(x=2011.5, y=annual["Count"].max() * 0.88,
                                text="Gold Peak", font=dict(color="#27ae60", size=11),
                                showarrow=False)
            fig2.update_layout(
                title="Fig 2 – Annual Headline Volume (2000–2019)",
                xaxis_title="Year",
                yaxis_title="Headlines",
                xaxis=dict(tickmode="linear", dtick=2),
            )
            fig2 = fig_defaults(fig2)
            st.plotly_chart(fig2, width="stretch")
            insight_box("Coverage spikes after 2015 and peaks in 2017 (>2,000 headlines). "
                        "GFC (2008) and gold peak (2011) are annotated.")

        col3, col4 = st.columns(2)

        # Fig 3: Binary indicator prevalence
        with col3:
            bin_cols = ["Price_Up", "Price_Constant", "Price_Down",
                        "Asset_Comparison", "Past_Info", "Future_Info"]
            bin_labels = {
                "Price_Up": "Price Direction Up",
                "Price_Constant": "Price Direction Constant",
                "Price_Down": "Price Direction Down",
                "Asset_Comparison": "Asset Comparison",
                "Past_Info": "Past Information",
                "Future_Info": "Future Information",
            }
            present = [c for c in bin_cols if c in df.columns]
            prev_df = pd.DataFrame({
                "Variable": [bin_labels.get(c, c) for c in present],
                "Present":  [df[c].mean() * 100 for c in present],
                "Absent":   [(1 - df[c].mean()) * 100 for c in present],
            })
            fig3 = go.Figure()
            fig3.add_bar(y=prev_df["Variable"], x=prev_df["Present"],
                         name="Present (1)", orientation="h",
                         marker_color=PAST_BLUE,
                         hovertemplate="%{y}: %{x:.1f}%<extra>Present</extra>")
            fig3.add_bar(y=prev_df["Variable"], x=prev_df["Absent"],
                         name="Absent (0)", orientation="h",
                         marker_color="#bdc3c7",
                         hovertemplate="%{y}: %{x:.1f}%<extra>Absent</extra>")
            fig3.update_layout(
                barmode="stack",
                title="Fig 3 – Binary Indicator Prevalence",
                xaxis_title="Proportion (%)",
                yaxis_title=None,
            )
            fig3 = fig_defaults(fig3)
            st.plotly_chart(fig3, width="stretch")
            insight_box("Past Information is present in ~97% of all headlines — "
                        "near-universal. Future Information appears in only ~3%.")

        # Fig 4: Monthly seasonality
        with col4:
            month_order = ["Jan","Feb","Mar","Apr","May","Jun",
                           "Jul","Aug","Sep","Oct","Nov","Dec"]
            monthly = df.groupby("Month_Name").size().reset_index(name="Count")
            monthly["Month_Name"] = pd.Categorical(
                monthly["Month_Name"], categories=month_order, ordered=True
            )
            monthly = monthly.sort_values("Month_Name")
            fig4 = go.Figure()
            fig4.add_trace(go.Scatter(
                x=monthly["Month_Name"], y=monthly["Count"],
                fill="tozeroy",
                fillcolor="rgba(232,185,35,0.18)",
                line=dict(color=GOLD_AMBER, width=2.5),
                mode="lines+markers",
                marker=dict(size=10, color=GOLD_AMBER,
                            line=dict(color="#c8960c", width=1.5)),
                hovertemplate="Month: %{x}<br>Headlines: %{y:,}<extra></extra>",
            ))
            fig4.update_layout(
                title="Fig 4 – Monthly Seasonality (All Years)",
                xaxis_title="Month",
                yaxis_title="Headlines",
            )
            fig4 = fig_defaults(fig4)
            st.plotly_chart(fig4, width="stretch")
            insight_box("No strong single-month peak — gold news is distributed fairly "
                        "evenly across the calendar year.")

    # ── BIVARIATE ─────────────────────────────────────────────────────────────
    with tab_biv:
        st.markdown("### Bivariate Analysis")

        col1, col2 = st.columns(2)

        # Fig 5: Direction by sentiment
        with col1:
            dir_cols = {c: l for c, l in [("Price_Up","Up"),
                                            ("Price_Constant","Constant"),
                                            ("Price_Down","Down")]
                        if c in df.columns}

            if dir_cols:
                dir_key_list = list(dir_cols.keys())
                dir_long = []
                for s in df["Sentiment"].dropna().unique():
                    sub = df[df["Sentiment"] == s]
                    total = sub[dir_key_list].sum().sum()
                    if total == 0:
                        continue
                    for col_name, label in dir_cols.items():
                        flag = sub[col_name].sum()
                        dir_long.append({
                            "Sentiment": str(s),
                            "Direction": label,
                            "Count": flag,
                            "Prop": flag / total,
                        })
                dir_df = pd.DataFrame(dir_long)

                if not dir_df.empty:
                    fig5 = px.bar(
                        dir_df,
                        x="Sentiment", y="Prop", color="Direction",
                        barmode="stack",
                        color_discrete_map={"Up": UP_GREEN, "Constant": CONST_ORANGE, "Down": DOWN_RED},
                        title="Fig 5 – Price Direction by Sentiment",
                        labels={"Prop": "Proportion"},
                        text=dir_df["Prop"].apply(lambda v: f"{v*100:.0f}%"),
                    )
                    fig5.update_traces(textposition="inside")
                    fig5 = fig_defaults(fig5)
                    st.plotly_chart(fig5, width="stretch")
                    insight_box("Positive and negative headlines align strongly with their respective directional cues.")
                else:
                    st.info("No directional indicator flags found in the selected sentiment filter.")

        # Fig 6: Sentiment over time
        with col2:
            sent_year = (
                df.groupby(["Year", "Sentiment"], observed=True).size().reset_index(name="n")
            )
            totals = sent_year.groupby("Year")["n"].transform("sum")
            sent_year["Prop"] = sent_year["n"] / totals

            fig6 = go.Figure()
            for sent in ["positive","neutral","none","negative"]:
                sub = sent_year[sent_year["Sentiment"] == sent]
                if sub.empty:
                    continue
                fig6.add_trace(go.Scatter(
                    x=sub["Year"], y=sub["Prop"],
                    mode="lines+markers",
                    name=sent.capitalize(),
                    line=dict(color=SENTIMENT_COLOURS.get(sent, "#aaa"), width=2.2),
                    marker=dict(size=6),
                    hovertemplate=f"<b>{sent}</b><br>Year: %{{x}}<br>Share: %{{y:.1%}}<extra></extra>",
                ))
            fig6.update_layout(
                title="Fig 6 – Annual Sentiment Composition",
                xaxis_title="Year",
                yaxis_title="Proportion",
                yaxis_tickformat=".0%",
                xaxis=dict(tickmode="linear", dtick=2),
                legend=dict(orientation="h", y=-0.2),
            )
            fig6 = fig_defaults(fig6)
            st.plotly_chart(fig6, width="stretch")
            insight_box("A clear structural break after 2013: negative sentiment "
                        "became persistently dominant as the gold bear market set in.")

        col3, col4 = st.columns(2)

        # Fig 7: Asset Comparison by sentiment
        with col3:
            if "Asset_Comparison" in df.columns:
                asset_df = (
                    df.groupby("Sentiment", observed=True)["Asset_Comparison"]
                    .mean()
                    .reset_index()
                )
                asset_df.columns = ["Sentiment", "AssetRate"]
                asset_df["Color"] = asset_df["Sentiment"].map(SENTIMENT_COLOURS)
                fig7 = px.bar(
                    asset_df,
                    x="Sentiment", y="AssetRate",
                    color="Sentiment",
                    color_discrete_map=SENTIMENT_COLOURS,
                    title="Fig 7 – Asset Comparison Rate by Sentiment",
                    labels={"AssetRate": "Proportion with Asset Comparison"},
                    text=asset_df["AssetRate"].apply(lambda v: f"{v*100:.1f}%"),
                )
                fig7.update_traces(textposition="outside")
                fig7.update_layout(showlegend=False, yaxis_tickformat=".0%")
                fig7 = fig_defaults(fig7)
                st.plotly_chart(fig7, width="stretch")
                insight_box("Asset Comparison is slightly more prevalent in neutral/none headlines "
                            "— comparative framing dilutes directional clarity.")

        # Fig 8: Direction rate by year
        with col4:
            if all(c in df.columns for c in ["Price_Up", "Price_Constant", "Price_Down"]):
                dir_yr_long = []
                for yr, grp in df.groupby("Year"):
                    for col_name, label in [("Price_Up","Up"),
                                            ("Price_Constant","Constant"),
                                            ("Price_Down","Down")]:
                        dir_yr_long.append({
                            "Year": yr,
                            "Direction": label,
                            "Rate": grp[col_name].mean(),
                        })
                dir_yr_df = pd.DataFrame(dir_yr_long)

                fig8 = px.line(
                    dir_yr_df,
                    x="Year", y="Rate", color="Direction",
                    color_discrete_map={"Up": UP_GREEN,
                                        "Constant": CONST_ORANGE,
                                        "Down": DOWN_RED},
                    markers=True,
                    title="Fig 8 – Annual Price Direction Rate",
                    labels={"Rate": "Rate (proportion)"},
                )
                fig8.update_layout(
                    yaxis_tickformat=".0%",
                    xaxis=dict(tickmode="linear", dtick=2),
                    legend=dict(orientation="h", y=-0.2),
                )
                fig8 = fig_defaults(fig8)
                st.plotly_chart(fig8, width="stretch")
                insight_box("Price-Down cues rose sharply after 2013, echoing the gold bear market. "
                            "Price-Up cues declined correspondingly.")

    # ── MULTIVARIATE ──────────────────────────────────────────────────────────
    with tab_multi:
        st.markdown("### Multivariate Analysis")

        col1, col2 = st.columns(2)

        # Fig 9: Correlation heatmap
        with col1:
            bin_cols = [c for c in
                        ["Price_Up","Price_Constant","Price_Down",
                         "Asset_Comparison","Past_Info","Future_Info"]
                        if c in df.columns]
            if bin_cols:
                nice_names = {
                    "Price_Up": "Price Up",
                    "Price_Constant": "Price Const.",
                    "Price_Down": "Price Down",
                    "Asset_Comparison": "Asset Comp.",
                    "Past_Info": "Past Info",
                    "Future_Info": "Future Info",
                }
                corr_data = df[bin_cols].rename(columns=nice_names).corr().round(3)
                fig9 = px.imshow(
                    corr_data,
                    text_auto=True,
                    color_continuous_scale=["#c0392b", "white", "#27ae60"],
                    zmin=-1, zmax=1,
                    aspect="auto",
                    title="Fig 9 – Correlation Heatmap (Binary Indicators)",
                )
                fig9 = fig_defaults(fig9, 430)
                st.plotly_chart(fig9, width="stretch")
                insight_box("Past↔Future Info correlation: −0.998 (mutually exclusive). "
                            "Price Up↔Down: −0.61 (largely non-overlapping).")

        # Fig 10: 3-way facet (Sentiment × Direction × Info-type)
        with col2:
            needed = ["Price_Up","Price_Constant","Price_Down","Past_Info","Future_Info"]
            if all(c in df.columns for c in needed):
                rows = []
                for sent, grp in df.groupby("Sentiment", observed=True):
                    for d_col, d_lbl in [("Price_Up","Up"),("Price_Constant","Const."),
                                          ("Price_Down","Down")]:
                        sub = grp[grp[d_col] == 1]
                        if sub.empty:
                            continue
                        for i_col, i_lbl in [("Past_Info","Past Information"),
                                              ("Future_Info","Future Information")]:
                            rows.append({
                                "Sentiment": str(sent),
                                "Direction": d_lbl,
                                "InfoType": i_lbl,
                                "Rate": sub[i_col].mean(),
                            })
                tri_df = pd.DataFrame(rows)

                if not tri_df.empty:
                    fig10 = px.bar(
                        tri_df,
                        x="Direction", y="Rate", color="InfoType", barmode="group",
                        facet_col="Sentiment",
                        color_discrete_map={
                            "Past Information": PAST_BLUE,
                            "Future Information": FUTURE_ORG,
                        },
                        title="Fig 10 – Info Time-Horizon × Direction × Sentiment",
                        labels={"Rate": "Proportion with Info Cue"},
                    )
                    fig10.update_layout(
                        yaxis_tickformat=".0%",
                        legend=dict(orientation="h", y=-0.25),
                    )
                    fig10 = fig_defaults(fig10, 430)
                    st.plotly_chart(fig10, width="stretch")
                    insight_box("Future Information cues concentrate in positive, upward-direction "
                                "headlines — a rare but high-discriminatory predictor.")
                else:
                    st.info("No directional cues present in the current filter selection.")

        # Fig 11: Annual stacked sentiment
        st.markdown("---")
        col3, col4 = st.columns(2)

        with col3:
            stack_df = df.groupby(["Year", "Sentiment"], observed=True).size().reset_index(name="Count")
            fig11 = px.bar(
                stack_df,
                x="Count", y="Year", color="Sentiment", barmode="stack",
                orientation="h",
                color_discrete_map=SENTIMENT_COLOURS,
                title="Fig 11 – Annual Headline Volume by Sentiment",
                labels={"Count": "Number of Headlines", "Year": "Year"},
            )
            fig11.update_layout(
                legend=dict(orientation="h", y=-0.15),
                yaxis=dict(type="category"),
            )
            fig11 = fig_defaults(fig11, 500)
            st.plotly_chart(fig11, width="stretch")

        # Fig 12: Month × Sentiment heatmap
        with col4:
            month_order = ["Jan","Feb","Mar","Apr","May","Jun",
                           "Jul","Aug","Sep","Oct","Nov","Dec"]
            heat_df = (
                df.groupby(["Sentiment", "Month_Name"], observed=True)
                .size()
                .reset_index(name="n")
            )
            totals_sent = heat_df.groupby("Sentiment", observed=True)["n"].transform("sum")
            heat_df["Prop"] = heat_df["n"] / totals_sent
            heat_pivot = heat_df.pivot(
                index="Sentiment", columns="Month_Name", values="Prop"
            ).reindex(columns=month_order)
            heat_pivot = heat_pivot.loc[
                [s for s in ["positive","neutral","none","negative"]
                 if s in heat_pivot.index]
            ]

            fig12 = px.imshow(
                heat_pivot,
                text_auto=".1%",
                color_continuous_scale=["#f7fbff","#6baed6","#08519c"],
                aspect="auto",
                title="Fig 12 – Month × Sentiment Heatmap (Row-Normalised)",
            )
            fig12 = fig_defaults(fig12, 350)
            st.plotly_chart(fig12, width="stretch")
            insight_box("No single month is dramatically more sentiment-shifted; "
                        "seasonal patterns are subtle across the 20-year span.")


# ══════════════════════════════════════════════════════════════════════════════
#  PAGE: INSIGHTS & CONCLUSIONS
# ══════════════════════════════════════════════════════════════════════════════
elif page == "📈 Insights & Conclusions":

    section_header("📈 Key Insights & Conclusions")

    st.markdown("""
    <div style="background:#16213e;border-radius:12px;padding:1.2rem 1.5rem;
                border:1px solid #2c3e50;margin-bottom:1rem;">
    <p style="color:#aab4be;font-size:0.95rem;">
    The EDA confirms that gold-market news sentiment is a <strong style="color:#e8b923;">
    reliable proxy for price direction</strong>, validating the feasibility of an
    NLP-driven prediction model. All findings below are derived directly from the
    annotated dataset (Sinha & Khandait, 2000–2019).
    </p>
    </div>
    """, unsafe_allow_html=True)

    # ── Three finding blocks ──────────────────────────────────────────────────
    tab_uni_r, tab_biv_r, tab_multi_r, tab_implications = st.tabs(
        ["📊 Univariate", "🔗 Bivariate", "🕸️ Multivariate", "🔮 Implications"]
    )

    with tab_uni_r:
        st.markdown("### Univariate Findings")
        findings = [
            ("Sentiment Class Imbalance",
             "Positive sentiment (41.7%) and negative (36.1%) dominate; "
             "neutral headlines are rare (3.6%) and 'none' accounts for 18.6%. "
             "This imbalance must be addressed in any classifier via SMOTE or class-weighted loss."),
            ("Past Information is Near-Universal",
             "Past Information is present in ~97% of all headlines. Its near-ubiquity "
             "means it contributes minimal *marginal* discriminatory power on its own, "
             "though interactions with sentiment may still be informative."),
            ("Future Information is a High-Signal Rarity",
             "Future Information appears in only ~3% of articles. Despite its rarity, "
             "it is disproportionately associated with bullish framing — making it a "
             "high-weight feature for any classifier."),
            ("Temporal Skew in Volume",
             "News coverage is heavily right-skewed: the majority of headlines are "
             "concentrated in 2016–2018. Temporal stratification is essential when "
             "constructing train/test splits to avoid leakage."),
        ]
        for title, desc in findings:
            with st.expander(f"🔹 {title}"):
                st.markdown(desc)

        df = filtered_df()
        if df is not None and not df.empty:
            sent_counts = (
                df["Sentiment"].value_counts(dropna=False).reset_index()
            )
            sent_counts.columns = ["Sentiment","Count"]
            sent_counts["Percent"] = (sent_counts["Count"] / len(df) * 100).round(1)
            fig_s = px.pie(
                sent_counts, values="Count", names="Sentiment",
                color="Sentiment", color_discrete_map=SENTIMENT_COLOURS,
                title="Sentiment Share (Filtered Data)",
                hole=0.42,
            )
            fig_s = fig_defaults(fig_s, 350)
            st.plotly_chart(fig_s, width="stretch")

    with tab_biv_r:
        st.markdown("### Bivariate Findings")
        findings = [
            ("Strong Sentiment–Direction Alignment",
             "Positive sentiment co-occurs with *Price Up* in ~85% of cases; negative "
             "sentiment co-occurs with *Price Down* in ~83% of cases. This high alignment "
             "validates the internal annotation consistency and supports feasible real-time alerting."),
            ("Structural Regime Shift After 2013",
             "The 2013 gold price correction triggered a persistent shift: before 2013, "
             "positive sentiment dominated; after 2013, negative sentiment became the majority. "
             "Any static model trained on pre-2013 data will be miscalibrated for the later period."),
            ("Asset Comparison Signals Ambiguity",
             "Headlines invoking Asset Comparison tend toward neutral/none sentiment, "
             "suggesting comparative framing dilutes directional clarity. These headlines "
             "may need separate handling in a multi-class architecture."),
        ]
        for title, desc in findings:
            with st.expander(f"🔹 {title}"):
                st.markdown(desc)

        df = filtered_df()
        if df is not None and not df.empty:
            corr_summary = pd.DataFrame({
                "Relationship": [
                    "Positive Sentiment → Price Up",
                    "Negative Sentiment → Price Down",
                    "Neutral/None → Asset Comparison",
                ],
                "Alignment Rate": ["~85%", "~83%", "Higher than average"],
                "Implication": [
                    "Strong positive predictive signal",
                    "Strong negative predictive signal",
                    "Comparative framing → ambiguity",
                ]
            })
            st.dataframe(corr_summary, width="stretch", hide_index=True)

    with tab_multi_r:
        st.markdown("### Multivariate Findings")
        findings = [
            ("Mutual Exclusivity of Information Time-Horizon",
             "Past Information and Future Information have a Pearson correlation of −0.998, "
             "confirming they are effectively binary complements. Articles adopt exactly one "
             "temporal perspective — a constraint that simplifies the feature space."),
            ("Directional Exclusivity",
             "Price Up and Price Down are strongly negatively correlated (r = −0.61), "
             "confirming that directional signals are largely non-overlapping. The dataset "
             "annotation is internally consistent."),
            ("Future Information × Direction × Sentiment Interaction",
             "Even within the small cluster of Future Information-bearing headlines, sentiment "
             "polarity strongly governs directional activation. Future Information cues "
             "concentrate in positive, upward-direction framing — a high-order interaction "
             "that a linear model is likely to miss."),
        ]
        for title, desc in findings:
            with st.expander(f"🔹 {title}"):
                st.markdown(desc)

        st.markdown("#### Correlation Summary Table")
        corr_tbl = pd.DataFrame({
            "Variable Pair": ["Price Up ↔ Price Down", "Past Info ↔ Future Info",
                              "Price Up ↔ Price Constant", "Price Down ↔ Price Constant"],
            "Pearson r": ["−0.61", "−0.998", "−0.44", "−0.44"],
            "Interpretation": [
                "Strong directional exclusivity",
                "Near-perfect temporal exclusivity",
                "Moderate — Constant dilutes Up signal",
                "Moderate — Constant dilutes Down signal",
            ]
        })
        st.dataframe(corr_tbl, width="stretch", hide_index=True)

    with tab_implications:
        st.markdown("### Practical Implications & Future Work")

        c1, c2 = st.columns(2)

        with c1:
            st.markdown("#### 🔮 Practical Implications")
            implications = [
                ("~85% alignment", "enables feasible real-time alerting systems based on headline sentiment alone."),
                ("Future Info cues", "are disproportionately bullish — assign high feature weight in any NLP classifier."),
                ("Post-2013 regime shift", "demands rolling-window retraining or temporal cross-validation for production."),
                ("Class imbalance", "(neutral ~3.6%, constant ~4%) must be handled via SMOTE or class-weighted loss functions."),
                ("Asset comparison framing", "signals ambiguity and may need a separate sub-model treatment."),
            ]
            for feat, impl in implications:
                st.markdown(f"""
                <div class="insight-box">
                <strong style="color:#e8b923;">{feat}</strong> — {impl}
                </div>
                """, unsafe_allow_html=True)

        with c2:
            st.markdown("#### 🚀 Future Work")
            models = [
                ("Logistic Regression",   "Interpretable baseline using binary flags and sentiment polarity."),
                ("Random Forest / XGBoost", "Non-linear interaction capture; produces feature importance scores."),
                ("LSTM",                  "Exploits temporal autocorrelation in daily sentiment sequences."),
                ("FinBERT",               "Raw headline text; NLP upper-bound benchmark for the task."),
            ]
            for model, desc in models:
                st.markdown(f"""
                <div style="background:#1a1a2e;border:1px solid #2c3e50;border-radius:8px;
                            padding:0.9rem 1rem;margin:0.5rem 0;">
                <strong style="color:{GOLD_AMBER};">{model}</strong>
                <div style="color:#aab4be;font-size:0.85rem;margin-top:0.3rem;">{desc}</div>
                </div>
                """, unsafe_allow_html=True)

        st.markdown("---")
        st.markdown("#### 📥 Download Analysis Summary")
        summary_df = pd.DataFrame({
            "Finding Type": ["Univariate","Univariate","Univariate","Univariate",
                             "Bivariate","Bivariate","Bivariate",
                             "Multivariate","Multivariate","Multivariate"],
            "Key Finding": [
                "Positive sentiment dominates (41.7%)",
                "Past Information in ~97% of headlines",
                "Future Information in only ~3% of headlines",
                "News volume concentrated in 2016–2018",
                "Positive → Price Up alignment ~85%",
                "Negative → Price Down alignment ~83%",
                "Structural regime shift after 2013",
                "Past↔Future Info: r = −0.998 (mutually exclusive)",
                "Price Up↔Down: r = −0.61 (directional exclusivity)",
                "Future Info concentrates in positive-up framing",
            ],
            "Implication": [
                "Class imbalance — handle in modelling",
                "Minimal marginal discriminatory power alone",
                "High-weight rare feature",
                "Temporal stratification essential",
                "Strong positive predictive signal",
                "Strong negative predictive signal",
                "Rolling-window retraining required",
                "Binary complement — simplifies feature space",
                "Directional flags largely non-overlapping",
                "High-order interaction — nonlinear model preferred",
            ]
        })
        st.download_button(
            "⬇️ Download Findings Summary (CSV)",
            data=to_csv_bytes(summary_df),
            file_name="gold_analysis_findings.csv",
            mime="text/csv",
        )


# ── Footer ────────────────────────────────────────────────────────────────────
st.markdown("---")
st.markdown(
    "<div style='text-align:center;color:#7f8c8d;font-size:0.78rem;'>"
    "Gold Market Sentiment Analysis Dashboard &nbsp;|&nbsp; "
    "Dataset: Sinha &amp; Khandait (2019) &nbsp;|&nbsp; "
    "Built with Streamlit &amp; Plotly"
    "</div>",
    unsafe_allow_html=True,
)
