# Foresight Dashboard — Interactive Time Series Forecasting App

**Foresight Dashboard** is an interactive R Shiny web application designed to make **Time Series Forecasting** intuitive, visual, and accessible without requiring users to write code.

Built as a **Technical Expertise Study Case** for **GDGoC (Google Developer Group on Campus) — Staff (Learning Curator & WebOps)**.

---

## Key Features

1. **Data & Pola (`Tab 1`)**
   - **Universal CSV / Excel Parser:** Automatically detects vertical and horizontal (e.g. BPS-style) time series layouts, cleans numeric formatting, and handles missing values via `forecast::na.interp()`.
   - **1-Click Sample Data & Live DT Editor:** Edit cells, add/remove rows, or download cleaned CSVs directly in the browser.
   - **Shock Simulator:** Simulate sudden drops or spikes over the last $N$ periods to test scenario impact.
   - **STL Decomposition:** Splits historical data into *Aktual*, *Musiman* (Seasonal), *Tren* (Trend), and *Sisaan* (Remainder) panels.

2. **Perbandingan Model (`Tab 2`)**
   - **Dynamic Train/Test Split:** Evaluate models honestly on unseen test data (adjustable 50%–95% split).
   - **Auto-Benchmarking (4 Models):** Compares **SES**, **DES (Holt's Linear)**, **TES (Holt-Winters)**, and **ARIMA / SARIMA** using **RMSE** and **MAPE**.
   - **Automatic Best-Model Recommendation** + interactive validation chart (`ggplot2` + `plotly`) and optional academic criteria (**AIC / BIC / LogLik**).

3. **Proyeksi & Target (`Tab 3`)**
   - Retrains models on 100% of historical data to project $h$ future periods ahead.
   - Displays **80% & 95% confidence bands** on the best-performing model.
   - **Goal Seeking Simulator:** Evaluates whether a user's target growth is statistically realistic compared to historical volatility.

4. **Uji Kelayakan Lanjutan (`Tab 4`)**
   - **Stationarity Check:** Augmented Dickey-Fuller (**ADF Test**) with differencing preview (`d = 0, 1, 2`).
   - **Residual Diagnostics:** **ACF**, **PACF**, and **Ljung-Box Test** to verify white-noise assumptions.

---

## Tech Stack

- **Web Framework:** `shiny`, `shinydashboard`
- **Forecasting & Statistics:** `forecast`, `tseries`
- **Visualization:** `ggplot2`, `plotly`
- **Data Handling & UI:** `DT`, `readxl`, `shinycssloaders`, `shinyBS`, custom Neo-Cartoon CSS

---

## Included Demo Datasets (`data/`)

| File | Frequency | Description | Highlight |
| :--- | :--- | :--- | :--- |
| `data/sample_data.csv` | Monthly (`12`) | Built-in seasonal product sales & revenue sample | Used by the 1-click **Pakai Data Contoh** button |
| `data/dataset_des_fred_2010_2019.csv` | Monthly (`12`) | Real FRED data (`CPIAUCSL` & `POPTHM`, 2010–2019) | Great for **DES** (`Populasi_AS_Ribu` MAPE `0.02%`, `CPI_AS` MAPE `0.29%`) |
| `data/dataset_des_worldbank_indonesia.csv` | Annual (`1`) | World Bank Indonesia indicators (1995–2025) | Urban population %, total population, GDP per capita (USD) |

---

## How to Run Locally

1. **Install R** (version 4.x recommended).
2. **Install required R packages** by running this in your R console:

```r
install.packages(c(
  "shiny",
  "shinydashboard",
  "forecast",
  "ggplot2",
  "tseries",
  "DT",
  "readxl",
  "shinycssloaders",
  "shinyBS",
  "plotly"
))
```

3. **Run the application** from the repository root directory:

```r
shiny::runApp("app.R")
```

Or specify a host/port explicitly:

```r
shiny::runApp("app.R", host = "127.0.0.1", port = 4848)
```

---

## Project Structure

```text
.
├── app.R                                      # Main Shiny UI + Server application
├── data/
│   ├── sample_data.csv                        # Built-in monthly sample dataset
│   ├── dataset_des_fred_2010_2019.csv         # Real FRED monthly dataset (DES demo)
│   └── dataset_des_worldbank_indonesia.csv    # Real World Bank annual dataset (IDN)
├── .gitignore
└── README.md
```

---

## Author & Role

- **Satya Yudha Saputra** — Personal Project (End-to-End Owner: UI/UX & Learning Design, Data Parser & Forecasting Pipeline, Benchmarking & Visual Verification)
- **GDGoC Study Case Track:** Staff — Learning Curator & WebOps
