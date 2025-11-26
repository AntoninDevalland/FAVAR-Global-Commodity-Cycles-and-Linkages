# Replication and Extension of Lombardi, Osbat and Schnatz: *Global Commodity Cycles and Linkages - A FAVAR Approach* (2010)

**Original paper:** [Global Commodity Cycles and Linkages - A FAVAR Approach](https://www.ecb.europa.eu/pub/pdf/scpwps/ecbwp1170.pdf)  
This repository contains a **replication + extensions** of the authors' analysis.  
All original contributions belong to the authors; this repo is for research/education only.

## Table of Contents

1. [Paper Summary](#paper-summary)
2. [Proposed Extensions](#proposed-extensions)
3. [Methodology](#methodology)
   - [Data Preparation](#data-preparation)
   - [Seasonality Analysis](#seasonality-analysis)
   - [Stationarity Tests](#stationarity-tests)
   - [Factor Analysis](#factor-analysis)
   - [FAVAR Models](#favar-models)
   - [FECM Models](#fecm-models)
4. [Dependencies](#dependencies)
5. [Running the Code](#running-the-code)
6. [File Description](#file-description)
7. [Results and Interpretation](#results-and-interpretation)

## Paper Summary

This project aims to replicate the work of Lombardi, Osbat, and Schnatz, who study the factors influencing the prices of various commodities. Based on the observation of a significant and synchronized rise in commodity prices during the period preceding the Great Financial Crisis, they conduct a twofold analysis:
- They examine whether macroeconomic variables recognized in the literature as influencing commodity prices (industrial production, interest rates, exchange rates, oil prices) actually exert pressure on those prices.
- They study the effect of other commodities on the price of a specific commodity. These "externalities" are extracted through Principal Component Analysis (PCA).

To conduct their analysis, the authors collect data on 15 commodities and four macroeconomic variables. After standard testing, they conclude that there is no cointegration among the variables and use a *Factor-Augmented* VAR model defined as:

```math
\begin{bmatrix} \Delta Y_t \\ F_t \end{bmatrix} = \Phi(L) \begin{bmatrix} \Delta Y_{t-1} \\ F_{t-1} \end{bmatrix} + u_t
```

where $Y_t$ represents macroeconomic data and $F_t$ represents the factors extracted via PCA from the other commodities. The specific commodity being studied is added independently after the factors for the non-global models.

The authors conclude that there are two distinct factors in commodity markets, a **Food** factor and a **Metals** factor. Using impulse response analysis, they explore the interrelations between commodities and between commodities and macroeconomic variables.

## Proposed Extensions

In our replication, we reach similar conclusions for the period 1976–2008. However, we observe an increase in the number of factors after 2008, from two to four (considering those associated with eigenvalues ≥ 1). Additionally, we identify cointegration relationships for certain commodities. We further investigate these relationships using FECM models, proposed by Banerjee and Marcellino (2008), defined as:

$$\Delta X_t = \alpha \beta' X_{t-1} + v_t$$

## Methodology

The project is structured around six main steps, each corresponding to a different stage of the econometric analysis:

1. **Data import and preprocessing**
2. **Seasonality analysis**
3. **Stationarity testing**
4. **Factor analysis**
5. **FAVAR model estimation**
6. **FECM model estimation**

### Data Preparation

Monthly data are aggregated to quarterly frequency. Commodity prices are deflated using the U.S. PPI and then log-transformed (except for real interest rates). The sample covers 1976–2024, with the replication using 1976–2008.

#### Included Data:
- 15 commodities: aluminum, cocoa, coffee, copper, cotton, iron ore, lead, corn, nickel, rice, soybeans, sugar, tin, wheat, zinc
- Macroeconomic variables: world industrial production, real interest rate, real exchange rate, WTI oil price

### Seasonality Analysis

To check for possible seasonal patterns, three methods are used:
1. Autocorrelograms
2. Buys-Ballot tables (comparison of means and standard deviations by quarter)
3. ANOVA analysis

Associated function: `analyse_saisonnalite.R`

### Stationarity Tests

A sequential strategy based on the Augmented Dickey-Fuller (ADF) test is used to determine whether the series are:
- Trend-stationary
- Mean-stationary
- Non-stationary

The series are then transformed accordingly:
- Regression on time and extraction of residuals for trend-stationary series
- Regression on a constant and extraction of residuals for mean-stationary series
- First differencing for non-stationary series

Associated function: `strategie_sequentielle.R`

### Factor Analysis

The factor approach reduces dimensionality and identifies common underlying factors in commodity price movements. The steps are:

1. Testing suitability of factor analysis (KMO, Bartlett’s test)
2. Determining the optimal number of factors (Kaiser criterion and scree test)
3. Extracting factors using GLS
4. Factor rotation (quartimax rotation)
5. Interpreting factor loadings economically

Factors are extracted using PCA. Related scripts: `acp_func.R` and `factor_analysis.R`

### FAVAR Models

FAVAR models combine the extracted factors with macroeconomic variables to analyze dynamic interactions:

1. Estimation of VAR models with macro variables and factors
2. Structural identification using Cholesky decomposition
3. Computation of impulse response functions (IRFs)
4. Kilian’s double bootstrap to construct confidence intervals
5. Analysis of cumulative IRFs for long-term effects

This is done for a global FAVAR model (macroeconomic variables + factors from all commodities) and 15 non-global FAVARs (macroeconomic variables + factors from other 14 commodities + the specific commodity analyzed).

### FECM Models

FECM models (Factor-Augmented Error Correction Models) extend FAVAR to capture cointegration relationships:

1. Johansen trace test to detect cointegration
2. Estimation of VECM models
3. Comparison of impulse responses across FAVAR and FECM models

The procedure is repeated 16 times in total.

## Dependencies

```r
library(rstudioapi)
library(readxl)
library(writexl)
library(openxlsx)
library(TSstudio)
library(dplyr)
library(tidyr)
library(ggplot2)
library(urca)
library(fUnitRoots)
library(e1071)
library(psych)
library(GPArotation)
library(vars)
library(svars)
library(matrixcalc)
library(lmtest)
library(tsDyn)
library(cluster)
```

## Running the Code

The main script to run is `Main.R`, which performs the entire analysis.

```r
setwd("path/to/project")
source("Main.R")
```

The script generates:
- Processed data Excel files
- Time series plots
- Statistical test reports
- Factor loading visualizations
- Impulse response functions
- Variance decompositions

## File Description

### Main Scripts

- **`Main.R`**: Main orchestration script
- **`analyse_saisonnalite.R`**: Seasonality detection
- **`strategie_sequentielle.R`**: Stationarity testing strategy
- **`factor_analysis.R`**: Factor analysis functions
- **`acp_func.R`**: PCA-based factor extraction function
- **`IRF_cumulee.R`**: Cumulative IRF computation
- **`calc_stats_shock.R`**: Shock statistics computation
- **`test_granger.R`**: Granger causality testing
- **`stats_descriptives.R`**: Descriptive statistics calculations

### Data

The project uses `Database.xlsx` (not included), containing commodity price and macroeconomic time series.

## Results and Interpretation

### Baseline FAVAR (1976–2008)
- **Model fit & identification.** The six-variable FAVAR (4 macros + 2 factors) is identified via Cholesky with the ordering above and passes standard residual diagnostics (no residual autocorrelation; no ARCH; non-normality typical in VARs).  
- **Cumulative IRFs (high-level).**  
  - An **activity (GIP)** shock raises **WTI** on impact and lifts **Metals**, consistent with demand-channel effects; the U.S. real rate ticks up in the short run.  
  - A **rate** shock appreciates the **REER** and depresses **WTI**; Metals show small aggregate responses.  
  - A **REER** appreciation weighs on **Food**, **Metals**, and **WTI** over the medium run; the real rate dips on impact.  
  - A **WTI** shock dampens activity and tends to appreciate the dollar; commodity responses skew negative overall, with exceptions (e.g., copper, iron ore, sugar, cotton).  
  - **Factor shocks** display meaningful cross-commodity transmission: a Metals shock generally lifts metals and can spill over to food; a Food shock raises food prices; both underline non-trivial linkages even abstracting from macro shocks.  
- **FEVD.** At short horizons, own shocks dominate; **REER** variance is partly explained by the real rate; **real rate** variance partly reflects activity; **WTI** variance partly reflects activity and the dollar.  
- **Commodity-specific responses.** Metals typically respond more to activity shocks than food. REER shocks are mostly negative across commodities, with exceptions (cocoa, sugar at lenient confidence bands). Rate shocks tend to be **positive for metals** and **negative for food**; oil shocks are predominantly negative except for sugar/cotton (transport-cost channel) and pockets of copper/iron ore.

### Post-2008 Extension (2008–2024)
- **Weaker factor structure.** KMO falls relative to the baseline; **four** factors are required to reach ~75% explained variance; communalities are weaker and loadings are less interpretable (aluminum is a notable exception).  
- **Macro–factor decoupling.** A VAR with four factors shows fewer economically stable relations; idiosyncratic variation rises, reducing the usefulness of a parsimonious factor representation.

### Cointegration & FECM (Selected Specifications)
- **Johansen tests** indicate cointegration for **rice** and **lead** models (levels), motivating FECM estimation. Long-run rice results are intuitive: negative link to the **REER** (stronger dollar lowers demand), positive link to **WTI** (transport/energy costs), and positive links to latent factors. Error-correction terms have expected signs; in rice, only the rice equation corrects (others weakly exogenous), whereas for lead multiple equations correct. IRFs from the VEC representation align with these long- and short-run mechanisms.

---

*This project was completed as part of the Quantitative Asset Management course in the first semester of the second year of the Master's in Economic and Financial Engineering (272) - Quantitative Finance track at Université Paris-Dauphine.*
