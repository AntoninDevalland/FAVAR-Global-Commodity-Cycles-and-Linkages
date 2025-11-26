ADF_sequential <- function(data, start_date, frequency) {
  library(urca)
  library(tseries)
  
  # Initialisation des résultats pour la stratégie séquentielle
  ADF_sequential_stats <- data.frame(
    Variable = character(),
    ADF_Trend_Stat = numeric(),
    ADF_Trend_Critical_5pct = numeric(),
    Trend_TStat = numeric(),
    ADF_Drift_Stat = numeric(),
    ADF_Drift_Critical_5pct = numeric(),
    Drift_TStat = numeric(),
    ADF_None_Stat = numeric(),
    ADF_None_Critical_5pct = numeric(),
    stringsAsFactors = FALSE
  )
  
  # Initialisation des résultats pour les p-values
  pvalues <- data.frame(
    Variable = character(),
    ADF_Stat = numeric(),
    Pvalue = numeric(),
    stringsAsFactors = FALSE
  )
  
  # Transformation en séries temporelles des données
  ts_data <- data %>%
    dplyr::select(-Dates) %>%
    lapply(function(col) ts(col, start = start_date, frequency = frequency))
  
  # Boucle sur chaque variable
  for (i in 1:(length(ts_data))) {
    ts_series <- ts_data[[i]]
    
    # Test avec tendance (trend)
    ur_df_trend <- ur.df(ts_series, type = "trend", selectlags = "AIC")
    trend_stat <- ur_df_trend@teststat[1]
    trend_crit5 <- ur_df_trend@cval[1,2]
    trend_tstat <- ur_df_trend@testreg$coefficients[3,3]
    
    # Test avec drift (constante uniquement)
    ur_df_drift <- ur.df(ts_series, type = "drift", selectlags = "AIC")
    drift_stat <- ur_df_drift@teststat[1]
    drift_crit5 <- ur_df_drift@cval[1,2]
    drift_tstat <- ur_df_drift@testreg$coefficients[1,3]
    
    # Test sans constante ni drift
    ur_df_none <- ur.df(ts_series, type = "none", selectlags = "AIC")
    none_stat <- ur_df_none@teststat[1]
    none_crit5 <- ur_df_none@cval[1,2]
    
    # Récupération des résultats pour la stratégie séquentielle
    ADF_sequential_stats <- rbind(ADF_sequential_stats, data.frame(
      Variable = names(ts_data)[i],
      ADF_Trend_Stat = trend_stat,
      ADF_Trend_Critical_5pct = trend_crit5,
      Trend_TStat = trend_tstat,
      ADF_Drift_Stat = drift_stat,
      ADF_Drift_Critical_5pct = drift_crit5,
      Drift_TStat = drift_tstat,
      ADF_None_Stat = none_stat,
      ADF_None_Critical_5pct = none_crit5
    ))
    
    # Calcul des pvalues (spécification avec constante et 4 lags, comme les auteurs)
    adf_test <- adfTest(ts_series, type = "c", lags = 4) 
    adf_stat <- adf_test@test$statistic
    adf_pval <- adf_test@test$p.value
    
    pvalues <- rbind(pvalues, data.frame(
      Variable = names(ts_data)[i],
      ADF_Stat = adf_stat,
      Pvalue = adf_pval
    ))
  }
  
  # Retourner les résultats
  list(
    ADF_sequential_stats = ADF_sequential_stats,
    Pvalues = pvalues
  )
}
