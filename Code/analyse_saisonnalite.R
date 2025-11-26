analyse_saisonnalite <- function(data, start_date, frequency) {
  library(dplyr)
  library(writexl)

  # Conversion en séries temporelles
  ts_data <- data %>%
    dplyr::select(-Dates) %>%
    lapply(function(col) ts(col, start = start_date, frequency = frequency))
  
  # # Première vérification : étude des autocorrélogrammes
  x11()
  layout(matrix(1:20, 5, 4))
  for (i in 1:20) {
    acf(
      ts_data[[i]], 
      main = paste("ACF de", names(ts_data)[i]) 
    )
  }
  
  # # Deuxième vérification : table de Buys Ballot
  # Si les moyennes et écart-types varient significativement d'un trimestre à l'autre, on suspectera de la saisonnalité trimestrielle. 
  data$Quarter <- quarters(data$Dates)
  buys_ballot <- data.frame(Quarter = c("Q1", "Q2", "Q3", "Q4"))
  
  # Boucle pour calculer les moyennes et écart-types
  for (var in colnames(data)[2:21]) {
    means <- c()
    sds <- c()
    
    for (quarter in c("Q1", "Q2", "Q3", "Q4")) {
      subset_data <- data[data$Quarter == quarter, var]
      means <- c(means, mean(subset_data, na.rm = TRUE))
      sds <- c(sds, sd(subset_data, na.rm = TRUE))
    }
    
    buys_ballot[[paste0("Moyenne : ", var)]] <- means
    buys_ballot[[paste0("Ecart type : ", var)]] <- sds
  }
  
  # # Troisième vérification : test d'analyse de la variance
  # La variance totale des variables est décomposée en une variance saisonnière et une variance résiduelle
  # Variance saisonnière : variance intergroupe, i.e la variance entre les moyennes des groupes
  # Variance résiduelle : variance intragroupe, i.e la variance au sein du groupe individuel
  # H0 : égalité des moyennes des groupes
  
  anova_results <- data.frame(
    Variable = character(),
    Fisher_Stat = numeric(),
    Critical_Value = numeric(),
    P_Value = numeric(),
    stringsAsFactors = FALSE
  )
  
  for (var in colnames(data)[2:21]) {
    anova_model <- aov(data[[var]] ~ data$Quarter)
    anova_summary <- summary(anova_model)
    
    fisher_stat <- anova_summary[[1]]$`F value`[1]
    p_value <- anova_summary[[1]]$`Pr(>F)`[1]
    
    df_between <- anova_summary[[1]]$Df[1]
    df_within <- anova_summary[[1]]$Df[2]
    critical_value <- qf(0.95, df_between, df_within)
    
    anova_results <- rbind(
      anova_results,
      data.frame(
        Variable = var,
        Fisher_Stat = fisher_stat,
        Critical_Value = critical_value,
        P_Value = p_value,
        stringsAsFactors = FALSE
      )
    )
  }
  
  # Renvoi final
  list(
    autocorrelations = "Autocorrélogrammes tracés sur une fenêtre graphique.",
    buys_ballot_table = buys_ballot,
    anova_results = anova_results
  )
}