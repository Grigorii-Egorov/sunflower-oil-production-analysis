# sunflower-oil-production-analysis



# Sunflower Oil Economics: Costs, Profitability & Market Integration (R)

This project studies the economics of sunflower oil production and pricing using R.  
It combines commodity prices, input costs, macro variables and firm-level financials to analyse:

- ✅ How seed, solvent and labour costs affect sunflower oil prices  
- ✅ How profitable hexane vs. AIP extraction is under different scenarios  
- ✅ How sunflower, rapeseed and olive oil markets are integrated  
- ✅ How input prices and oil prices relate to the financials of a real producer (Expur)  
- ✅ How forecasts and machine-learning models can be used for scenario analysis  

---

## 1. Data & Preprocessing

The script imports and prepares several datasets:

- **Commodity prices:** sunflower, rapeseed and olive oil (monthly → yearly aggregation; then merged into a common panel).
- **Input costs:** sunflower seed prices, solvent (naphta / hexane) prices.
- **Macro indicators:** Producer Price Index (PPI) and Consumer Price Index (CPI).
- **Labour costs:** average wages in Romania.
- **Firm-level data:** Expur’s income statement lines (income, expenses, sales, profit, margins).

Key preprocessing steps:

- Conversion of yearly data to **monthly series** with spline interpolation.
- Construction of **real variables** (deflated by PPI/CPI):
  - RealSeedPrice, RealSolventPrice, RealAPIprice  
  - RealLaborCost  
  - RealSunflower/Rapeseed/Olive oil prices
- Merging all series into a single time-aligned panel.

---

## 2. Cost-Impact & Elasticity Analysis

**Goal:** quantify how production costs affect the **real sunflower oil price**.

Methods:

- Multiple linear regression:
  - `RealSunflowerOilPrice ~ RealSeedPrice + RealSolventPrice + RealLaborCost`
- Log–log model to estimate **cost elasticities**:
  - `log(RealSunflowerOilPrice) ~ log(RealSeedPrice) + log(RealSolventPrice) + log(RealLaborCost)`
- Diagnostic checks:
  - VIF (multicollinearity)
  - residual plots
  - robust standard errors (HC3)
  - influential observations (Cook’s distance)
- Correlation matrix and visualisation of main cost components over time.

---

## 3. Profitability Analysis: Hexane vs AIP

**Goal:** compare extraction technologies.

For each period the script computes:

- Oil yields:
  - Hexane yield = **85%**
  - AIP yield = **71%**
- Revenue per ton:
  - `Revenue_Hexane = 0.85 × RealSunflowerOilPrice × 1000`
  - `Revenue_AIP    = 0.71 × RealSunflowerOilPrice × 1000`
- Profit per ton:
  - `Profit_Hexane = Revenue_Hexane − (RealSeedPrice + RealSolventPrice + RealLaborCost)`
  - `Profit_AIP    = Revenue_AIP − (RealSeedPrice + RealSolventPrice + RealLaborCost)`

The script:

- Plots **profitability paths** for Hexane vs. AIP.
- Computes `Profit_Change = Profit_AIP − Profit_Hexane` to show the impact of switching fully to AIP.

---

## 4. Market Integration: VAR, Granger Causality & Forecasts

**Goal:** study how different edible oils move together.

Steps:

- Build a multivariate time series:
  - RealSunflowerOilPrice  
  - RealRapeseedOilPrice  
  - RealOliveOilPrice  
  (plus cost variables in some specifications)
- Fit a **VAR model** (p = 2) and analyse:
  - impulse-response functions (IRFs)
  - serial correlation and normality tests
  - stability diagnostics.
- Run **Granger causality tests**:
  - Rapeseed → Sunflower  
  - Olive → Sunflower
- Use **ARIMA** to forecast sunflower oil prices under different solvent-cost settings (hexane vs. AIP).

---

## 5. Firm-Level Link: Expur Financial Analysis

**Goal:** connect market & cost variables to a real company.

Data:

- Expur’s **Total Income**, **Total Expenses**, Employees and margins (GPM, NPM).

Main models:

- Income model:
  - `Total Income ~ RealSolventPrice + RealSeedPrice + RealRapeseedOilPrice`
- Cost model (log-log):
  - `log(Total Expenses) ~ log(RealSolventPrice) + log(RealSeedPrice) + log(RealRapeseedOilPrice)`
- Time-series interpolation of yearly financials to monthly values.
- **ETS and ARIMA forecasts** for:
  - Total Income  
  - Total Expenses

The script also builds an **AIP scenario** by adjusting revenues and costs and then forecasting under this alternative technology.

---

## 6. Machine Learning Extensions

Two Random Forest applications:

1. **Predicting Total Income**  
   - Features: RealSolventPrice, RealSeedPrice, RealRapeseedOilPrice.  
   - Train/test split with `caret`.  
   - Scenario: recompute income forecast under AIP (changed solvent price and yield).

2. **Predicting RealSunflowerOilPrice**  
   - Same cost drivers as features.  
   - Comparison of predicted price paths under Hexane vs. AIP.

Both cases visualise Hexane vs. AIP trajectories for easier interpretation.

---

## 7. Growth Metrics (CAGR)

Finally, the script computes:

- **Nominal CAGR** of sunflower oil prices.
- **Real CAGR** (deflated by PPI).

This provides a long-run growth estimate of sunflower oil prices before and after inflation adjustment.

---

## Why is it useful? 

Data Import
	•	Reading CSV files with date and numeric column type specification (read_csv(), col_types).
	•	Importing multiple datasets and merging them into one panel.

Date Handling & Reformatting
	•	Converting strings to dates (as.Date(), col_date(), ymd()).
	•	Extracting year from dates (year()).
	•	Converting monthly data → yearly averages (group_by(year); summarise()).
	•	Converting yearly data → monthly time series using expand() and na.spline() interpolation.
	•	Converting “YYYY-MM” strings into proper dates.
	•	Ensuring chronological ordering (arrange()).

Missing Data Handling
	•	Filling gaps using:
	•	Spline interpolation (na.spline()).
	•	Linear interpolation (na.approx()).
	•	Replacing NA values with zeros or other defaults (replace_na()).

Data Merging
	•	Sequentially merging many data sources with consistent keys (left_join(), inner_join()).
	•	Renaming inconsistent column names across files.

Creating Real (Inflation-Adjusted) Variables
	•	Deflating nominal series using PPI or CPI.
	•	Creating real price series with simple formula transformations.

Feature Engineering
	•	Creating lagged variables (lag()).
	•	Creating new computed columns for revenue, profits, yields, etc.
	•	Selecting and dropping columns programmatically (select(), mutate(), across()).

Reshaping & Structuring Data
	•	Pivoting wide → long (pivot_longer()).
	•	Pivoting long → wide (pivot_wider()).

Correlation & Diagnostics
	•	Generating correlation matrices (cor()) and visualisations (corrplot()).
	•	Basic regression diagnostics: VIF, residual plots, ANOVA.

Time Series Construction
	•	Creating regular time series (ts()).
	•	Preparing monthly data for VAR/ARIMA analysis.
	•	Forecasting with auto.arima() and ETS models.

Plotting
	•	Multi-line time series plots (geom_line()).
	•	Color-coded trend comparison.
	•	Smoothing lines (geom_smooth()).

Financial Statement Handling
	•	Converting wide year-labelled tables into tidy long format via transpose (t()).
	•	Setting rownames as a column (rownames_to_column()).

Machine Learning Preparation
	•	Train/test split using createDataPartition().
	•	Running random forests (randomForest()).
	•	Comparing prediction scenarios (Hexane vs. AIP).

Miscellaneous Useful Tricks
	•	Removing variables (rm()).
	•	Checking column classes (class(), str()).
	•	Using across() to convert many columns to numeric at once.
	•	Using formatted interpolation for sequences (sprintf()).
	•	Visualising influential points (cooks.distance()).
