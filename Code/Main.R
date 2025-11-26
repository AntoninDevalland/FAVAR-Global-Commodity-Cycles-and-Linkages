#----Téléchargements des packages manquants et import des librairies----
if(!require(rstudioapi)) install.packages('rstudioapi'); library(rstudioapi)
if(!require(readxl)) install.packages('readxl'); library(readxl)
if(!require(writexl)) install.packages('writexl'); library(writexl)
if(!require(openxlsx)) install.packages('openxlsx'); library(openxlsx)
if(!require(TSstudio)) install.packages('TSstudio'); library(TSstudio)
if(!require(dplyr)) install.packages('dplyr'); library(dplyr)
if (!require(tidyr)) install.packages("tidyr"); library(tidyr)
if(!require(openxlsx)) install.packages('openxlsx'); library(ggplot2)
if(!require(urca)) install.packages('urca'); library(urca)
if(!require(fUnitRoots)) install.packages('fUnitRoots'); library(fUnitRoots)
if(!require(e1071)) install.packages('e1071'); library(e1071)
if(!require(psych)) install.packages('psych'); library(psych)
if(!require(GPArotation)) install.packages('GPArotation'); library(GPArotation)
if(!require(vars)) install.packages('vars'); library(vars)
if(!require(svars)) install.packages('svars'); library(svars)
if(!require(matrixcalc)) install.packages('matrixcalc'); library(matrixcalc)
if(!require(lmtest)) install.packages('lmtest'); library(lmtest)
if(!require(tsDyn)) install.packages('tsDyn')
if(!require(cluster)) install.packages('cluster'); library(cluster)


# Nettoyage du fichier et définition du répertoire de travail
rm(list=ls())
graphics.off()
setwd(dir=dirname(rstudioapi::getSourceEditorContext()$path))

# Appel des fonctions utilisées
source("strategie_sequentielle.R")
source("analyse_saisonnalite.R")
source("factor_analysis.R")
source("test_granger.R")
source("acp_func.R")
source('IRF_cumulee.R')
source("calc_stats_shock.R")



###############################################################################
#---- Première étape : import des données et retraitements----
###############################################################################
{
  # Récupération des données
  data <- read_excel("Database.xlsx")
  dates = as.Date(data$Dates)
  data$Dates <- as.Date(data$Dates)
  
  # Passage en trimestriel par moyennisation 
  data_quarterly <- as.data.frame(matrix(0, nrow=nrow(data)/3, ncol = ncol(data)))
  cols <- 2:ncol(data_quarterly)
  for(col in cols)
  {
    commo.ts <- ts(data[,col], frequency = 12, start=c(1976,1))
    commo.quarter.ts <- aggregate(commo.ts, nfrequency=4, FUN='mean')
    for(i in 1:length(commo.quarter.ts))
    {
      data_quarterly[i,col] <- commo.quarter.ts[i]
    }
  }
  # Récupération des dates et affectation
  qtrseq <- seq(data$Dates[3], by='quarter', length.out = nrow(data_quarterly))
  data_quarterly[,1] <- qtrseq
  
  # Modification du nom des colonnes du dataframe et récupération sur Excel
  colnames(data_quarterly)<-colnames(data[1:ncol(data)])
  write_xlsx(data_quarterly, "Données trimestrielles non retraitées, 1976-2024.xlsx")
  
  # Conversion des colonnes du dataframe (hors dates) en séries temporelles (pour les graphiques)
  ts_data_quarterly <- data_quarterly %>%
    dplyr::select(-Dates) %>%
    lapply(function(col) ts(col, start = c(1976, 1), frequency = 4))
  
  # Graphiques initiaux 
  x11();
  layout(matrix(1:20,5,4))
  for (i in 1:20){
    ts.plot(ts_data_quarterly[[i]], main = names(ts_data_quarterly)[i],
            xlab = "Temps", ylab = "Valeur ($)", col = "blue") 
  }
  mtext("Evolution des variables, 1976-2024", side = 3, outer = TRUE, line = -2, cex = 1.5)
  
  # Quelques statistiques descriptives
  source("stats_descriptives.R")
  stats <- descriptive_stats(data[,2:21])
  print("Statistiques descriptives usuelles pour les variables utilisées")
  print(stats)
  
  # Graphiques des densités empiriques
  x11();
  layout(matrix(1:20,5,4))
  for (i in 1:20){
    plot(density(as.matrix(ts_data_quarterly[[i]])), 
         main = paste("Densité empirique : ", names(ts_data_quarterly)[i]),
         xlab = "Valeur", ylab = "Densité", col = "red") 
  }
  mtext("Densités empiriques", side = 3, outer = TRUE, line = -2, cex = 1.5)
  
  # Retraitements des auteurs
  # On déflate le prix des matières premières par le PPI
  deflated_quarterly <- data_quarterly
  deflated_quarterly[, 2:17] <- as.data.frame(lapply(deflated_quarterly[, 2:17], 
                                                     function(col) col / (deflated_quarterly$`US PPI (Index)` / 100)))
  
  write_xlsx(deflated_quarterly, "Données trimestrielles déflatées, 1976-2024.xlsx")
  
  # Conversion du dataframe après déflation en séries temporelles et visualisations
  ts_data_deflated <- deflated_quarterly %>%
    dplyr::select(-Dates) %>%
    lapply(function(col) ts(col, start = c(1976, 1), frequency = 4))
  x11();
  layout(matrix(1:15,5,3))
  for (i in 1:15){
    ts.plot(window(ts_data_deflated[[i]], start = c(2007,1), end = c(2011,1)), main = names(ts_data_deflated)[i],
            xlab = "Temps", ylab = "Valeur ($)", col = "darkgreen") 
  }
  mtext("Evolution des matières premières déflatées, 1976-2024", side = 3, outer = TRUE, line = -2, cex = 1.5)
  
  # Application du logarithme à toutes les séries, sauf le taux d'intérêt
  data_final <- deflated_quarterly
  for (name in colnames(data_final)) {
    if (name %in% c("Dates", "Real interest Rate")) {
      next  
    } else {
      data_final[[name]] <- log(data_final[[name]])
    }
  }
  
  write_xlsx(data_final, "Données trimestrielles retraitées (déflatées, log), 1976-2024.xlsx")
  
  # Conversion du dataframe final en séries temporelles et visualisations
  ts_data_final <- data_final %>%
    dplyr::select(-Dates) %>%
    lapply(function(col) ts(col, start = c(1976, 1), frequency = 4))
  x11();
  layout(matrix(1:20,5,4))
  for (i in 1:20){
    ts.plot(ts_data_final[[i]], main = names(ts_data_final)[i],
            xlab = "Temps", ylab = "Valeur ($)", col = "red") 
  }
  mtext("Evolution des variables après retraitements, 1976-2024", side = 3, outer = TRUE, line = -2, cex = 1.5)
  
  # Graphiques des auteurs, signes d'une cohérence dans les données
  variations <- data_quarterly[,1:17] %>%
    filter(Dates %in% as.Date(c("2003-03-01", "2008-09-01"))) %>% 
    arrange(Dates) %>% 
    summarise(across(-Dates, ~ 100 * (.x[2] - .x[1]) / .x[1], .names = "PercentChange_{col}")) 
  
  # Préparation des données pour ggplot
  barplot_data <- variations %>%
    pivot_longer(cols = everything(), names_to = "Commodity", values_to = "PercentChange") %>%
    mutate(Commodity = gsub("PercentChange_", "", Commodity)) 
  
  # Séparation entre métaux, alimentaire et autres (coton et pétrole)
  barplot_data <- barplot_data %>%
    mutate(Catégories = case_when(
      Commodity %in% c("Cocoa", "Coffee", "Maize", "Rice", "Soybeans", "Sugar", "Wheat") ~ "Alimentaire",
      Commodity %in% c("Aluminium", "Copper", "Iron Ore", "Lead", "Nickel", "Tin", "Zinc") ~ "Métaux",
      TRUE ~ "Autres"
    ))
  barplot_data$Catégories <- factor(barplot_data$Catégories, levels = c("Alimentaire", "Métaux", "Autres"))
  barplot_data$Commodity <- factor(barplot_data$Commodity, levels = unique(barplot_data$Commodity))
  
  ggplot(barplot_data, aes(x = Commodity, y = PercentChange, fill = Catégories)) +
    geom_bar(stat = "identity", width = 0.8) +
    scale_fill_manual(values = c("Alimentaire" = "darkgreen", "Métaux" = "darkred", "Autres" = "black")) +
    labs(
      title = "Variations des prix sur le marché des matières premières, T1 2003 - T3 2008",
      subtitle = "Variations absolues en %",
      x = NULL,
      y = "Variation (%)"
    ) +
    theme_minimal() +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1),
      panel.grid.major.x = element_blank(),
      panel.grid.minor.x = element_blank()
    ) +
    facet_grid(~Catégories, scales = "free", space = "free_x") 
  
  ts_WTI <- window(ts(data$`WTI Crude Oil`, start = c(1976,1), frequency = 12), start = c(2003,1), end = c(2008,10))
  x11();
  ts.plot(ts_WTI, main = "Evolution du prix du WTI, Janvier 2003 - Octobre 2008", 
          xlab = "Valeur du WTI Crude Oil Spot", ylab = "Temps")
}

###############################################################################
#---- Deuxième étape : étude de la saisonnalité----
###############################################################################
{
  # On étudie la période T1 1976 - T3 2008, comme les auteurs, mais aussi
  # sur toute la période, et après le T3 2008 exclusivement. 

  data_before_2008 <- subset(data_final, Dates <= as.Date("2008-09-01"))
  data_after_2008 <- subset(data_final, Dates > as.Date("2008-09-01"))
  # Les données ayant été log-linéarisées, la saisonnalité est forcément d'ordre additif. 
  seasonnality <- analyse_saisonnalite(data = data_before_2008, 
                                       start_date = c(1976,1), frequency = 4)
  print("Table de Buys-Ballot")
  print(seasonnality$buys_ballot_table)
  print("Résultats du test d'analyse de la variance")
  print(seasonnality$anova_results)
  
  # On n'observe pas de pics réguliers d'autcorrélation, ni de différence significatives dans les moyennes des groupes.
  # On peut conclure à l'absence de saisonnalité dans les données.
  
  # On peut faire cela sur l'ensemble des données, puis sur les données du T4 2008 au T3 2024 
  seasonnality_all <- analyse_saisonnalite(data = data_final, 
                                           start_date = c(1976,1), frequency = 4)
  print("Table de Buys-Ballot (toutes les données)")
  print(seasonnality_all$buys_ballot_table)
  print("Résultats du test d'analyse de la variance (toutes les données)")
  print(seasonnality_all$anova_results)
  
  seasonnality_after_2008 <- analyse_saisonnalite(
    data = data_after_2008,
    start_date = c(2008,4), frequency = 4)
  print("Table de Buys-Ballot (données à partir du T4 2008)")
  print(seasonnality_after_2008$buys_ballot_table)
  print("Résultats du test d'analyse de la variance (à partir du T4 2008)")
  print(seasonnality_after_2008$anova_results)
  
  # Les conclusions sont identiques dans tous les cas. 
}

###############################################################################
#---- Troisième étape : tests de non stationnarité----
###############################################################################
{
  adf_test <- ADF_sequential(data = data_before_2008, start_date = c(1976,1), frequency = 4)
  print("Résultats à utiliser pour mener la stratégie séquentielle")
  print(adf_test$ADF_sequential_stats)
  print("Pvalues (modèle avec constante et 4 lags)")
  print(adf_test$Pvalues)
  
  # La stratégie séquentielle nous pousse à considérer le coton comme stationnaire autour d'une tendance, 
  # l'aluminium, le zinc, le maïs, et le sucre comme stationnaire autour d'une constante, et le reste comme
  # non stationnaire. On stationnarise les premières variables en prenant les résidus de leur régression sur le 
  # temps, et les autres par différences premières
  to_regress <- c("Cotton", "Aluminium", "Zinc", "Maize", "Sugar")
  time <- 1:length(data_before_2008$Dates)
  stationnary_data_before_2008 <- data_before_2008
  for (col in colnames(stationnary_data_before_2008)) {
    if (col %in% to_regress){
      stationnary_data_before_2008[[col]] <- residuals(lm(stationnary_data_before_2008[[col]] ~ time))
    }
    else if (col !="Dates"){
      stationnary_data_before_2008[[col]] <- c(NA, diff(stationnary_data_before_2008[[col]]))
    }
  }
  stationnary_data_before_2008 <- stationnary_data_before_2008[2:nrow(stationnary_data_before_2008),]
  # On trouve que les rendements du minerai de fer ont une tendance, on la supprime
  stationnary_data_before_2008["Iron Ore"] <- residuals(lm(stationnary_data_before_2008[["Iron Ore"]] ~ time[2:length(time)]))
  write_xlsx(stationnary_data_before_2008, "Données stationnarisées, 1976-2008.xlsx")
  
  # On mène les mêmes études sur toutes les données, et sur les données après 2008
  adf_test_all <- ADF_sequential(data = data_final, start_date = c(1976,1), frequency = 4)
  print("Résultats à utiliser pour mener la stratégie séquentielle (toutes les données)")
  print(adf_test_all$ADF_sequential_stats)
  print("Pvalues (modèle avec constante et 4 lags) (toutes les données)")
  print(adf_test_all$Pvalues)
  
  adf_test_after_2008 <- ADF_sequential(
    data = data_after_2008, 
    start_date = c(2008,4), frequency = 4)
  print("Résultats à utiliser pour mener la stratégie séquentielle (à partir du T4 2008)")
  print(adf_test_after_2008$ADF_sequential_stats)
  print("Pvalues (modèle avec constante et 4 lags) (à partir du T4 2008)")
  print(adf_test_after_2008$Pvalues)
  
  # La stratégie séquentielle menée sur les données après 2008 indique qu'un nombre non négligeable de variable
  # est stationnaire autour d'une constante ou d'une tendance. On effectue les mêmes traitements que pour la stationnarisation
  # des données avant 2008.
  # On trouve par ailleurs que le taux d'intérêt réel est stationnaire sans tendance ni constante : aucun traitement nécessaire.
  to_regress_after_2008 <- c("Cotton", "Aluminium", "Zinc", "Maize", "Sugar", "Copper", "Lead", "Tin",
                             "Global Industrial Production", "Real Exchange Rates")
  time <- 1:length(data_after_2008$Dates)
  stationnary_data_after_2008 <- data_after_2008
  for (col in colnames(stationnary_data_after_2008)) {
    if (col %in% to_regress_after_2008){
      stationnary_data_after_2008[[col]] <- residuals(lm(stationnary_data_after_2008[[col]] ~ time))
    }
    else if (col !="Dates" & col !="Real interest Rate"){
      stationnary_data_after_2008[[col]] <- c(NA, diff(stationnary_data_after_2008[[col]]))
    }
  }
  stationnary_data_after_2008 <- stationnary_data_after_2008[2:nrow(stationnary_data_after_2008),]
  
  write_xlsx(stationnary_data_after_2008, "Données stationnarisées, 2008-2024.xlsx")
  
  
  # On procède aux tests de non stationnarité sur les séries stationnarisées
  adf_test_stationnary_before_2008 <- ADF_sequential(data = stationnary_data_before_2008, start_date = c(1976,2), frequency = 4)
  print("Résultats à utiliser pour mener la stratégie séquentielle")
  print(adf_test_stationnary_before_2008$ADF_sequential_stats)
  print("Pvalues (modèle avec constante et 4 lags)")
  print(adf_test_stationnary_before_2008$Pvalues)
  
  adf_test_stationnary_after_2008 <- ADF_sequential(data = stationnary_data_after_2008, start_date = c(1976,2), frequency = 4)
  print("Résultats à utiliser pour mener la stratégie séquentielle (toutes les données)")
  print(adf_test_stationnary_after_2008$ADF_sequential_stats)
  print("Pvalues (modèle avec constante et 4 lags) (toutes les données)")
  print(adf_test_stationnary_after_2008$Pvalues)
  
}

###############################################################################
#---- Quatrième étape : analyse factorielle----
###############################################################################
{
  # 1. Sur données avant T3 2008
  # Etape 1 : Etude de la pertinence de l'analyse factorielle et calcul du nombre de facteurs
  commodities_before_2008 <- data_before_2008[, 2:16]
  factorial_pertinence <- factor_analysis_pertinence(commodities_before_2008, 1976, 2008)
  print("Valeurs propres de la matrice de corrélations : ")
  print(factorial_pertinence$eigenvalues)
  
  # On conclut à la pertinence de l'analyse factorielle dans notre cas, et on retient 2 facteurs.
  # On effectue une analyse factorielle. Méthode d'estimation : gls. 
  factor_analysis_before_2008 <- factor_analysis(data = commodities_before_2008,
                                                 nfactors = 2, 
                                                 method = "gls", 
                                                 rotation = "quartimax")
  
  # 2. Sur toutes les données
  commodities_all <- data_final[, 2:16]
  factorial_pertinence_all <- factor_analysis_pertinence(commodities_all, 1976, 2024)
  print("Valeurs propres de la matrice de corrélations (toutes les données) : ")
  print(factorial_pertinence_all$eigenvalues)
  # On conclut toujours à la pertinence de l'analyse factorielle, mais on doit cette fois retenir 3 facteurs.
  factor_analysis_all <- factor_analysis(data = commodities_all,
                                         nfactors = 3, 
                                         method = "gls", 
                                         rotation = "quartimax")
  
  # Sur les données post-2008 uniquement 
  commodities_after_2008 <- data_after_2008[, 2:16]
  factorial_pertinence_after_2008 <- factor_analysis_pertinence(commodities_after_2008, 2008, 2024)
  print("Valeurs propres de la matrice de corrélations (toutes les données) : ")
  print(factorial_pertinence_after_2008$eigenvalues)
  
  # On observe une dégradation de la pertinence de l'analyse factorielle, et désormais il faudrait 4 facteurs.
  factor_analysis_after_2008 <- factor_analysis(data = commodities_after_2008,
                                                nfactors = 4, 
                                                method = "gls", 
                                                rotation = "quartimax")
  
  # Etude de l'évolution des corrélations pour interpréter les facteurs
  cor_matrix_before_2008 <- cor(data_before_2008[,2:16])
  cor_matrix_after_2008 <- cor(data_after_2008[,2:16])
  cor_matrix_all <- cor(data_final[,2:16])
  
  # Analyse hiérarchique pour la période avant 2008
  hc_before <- hclust(dist(cor_matrix_before_2008), method = "ward.D2")
  x11();plot(hc_before, labels = rownames(cor_matrix_before_2008), main = "Dendrogramme avant 2008")
  hc_after <- hclust(dist(cor_matrix_after_2008), method = "ward.D2")
  x11();plot(hc_after, labels = rownames(cor_matrix_after_2008), main = "Dendrogramme après 2008")
}


###############################################################################
#----Cinquième étape : estimation d'un FAVAR----
###############################################################################
{
  # Récupération des composantes principales

  data_eco <- stationnary_data_before_2008[,17:20]
  data_commo <- stationnary_data_before_2008[,2:16]
  principal_components_global <- factors_ACP(as.matrix(data_commo), 
                                             as.matrix(data_eco), 2)
  # FAVAR principal : on met les variables dans l'ordre
  df_FAVAR_principal <- scale(as.data.frame(cbind(stationnary_data_before_2008$`Global Industrial Production`,
                                                  stationnary_data_before_2008$`Real interest Rate`,
                                                  stationnary_data_before_2008$`Real Exchange Rates`,
                                                  stationnary_data_before_2008$`WTI Crude Oil`,
                                                  principal_components_global)))
  colnames(df_FAVAR_principal) = c("Industrial Production", "Real Interest Rates", 
                                   "Real Exchange Rates", "Oil Prices", "Food", "Metals")
  FAVAR_principal <- VAR(y = df_FAVAR_principal, type = "none", p = 4)
  summary(FAVAR_principal)
  
  irf_result <- irf(FAVAR_principal, impulse = "Real.Interest.Rates", ortho = T, n.ahead = 12, ci = 0.95, cumulative = TRUE)
  
  # Étape 3 : Visualisation des IRF cumulées
  x11();
  plot(irf_result, main = "IRF Cumulées, choc sur la production industrielle")
  
  
  # Fonctions de réponses impultionnelles
  # Etape 1 : orthogonalisation des chocs par décomposition de Cholesky.
  SFAVAR_principal <- id.chol(FAVAR_principal)
  
  # Etape 2 : bootstrap pour construire les IRF
  boot.irf_principal <- mb.boot(SFAVAR_principal, b.length=13, nboot=500, n.ahead=12, nc=1)
  
  # Etape 3 : bootstrap after bootstrap
  nb_boot = 500
  bab.irf_principal <- ba.boot(boot.irf_principal, nc=1)
  x11();
  plot(bab.irf_principal, lowerq = c(0.1, 0.32), upperq=c(0.9, 0.68))
  source('IRF_cumulee.R')
  IRF_cum_func <- IRF_cum(bab.irf_principal, nb_boot, 6)
  irf_SVAR_cum_func <- IRF_cum_func[[1]] # IRF cumulée
  irf_SVAR_bootstrap_func <- IRF_cum_func[[2]] # IRF boostrapée cumulée
  quantile_inf <- IRF_cum_func[[3]]
  quantile_sup <- IRF_cum_func[[4]]
  
  
  # Test de stationnarité du FAVAR
  print(roots(FAVAR_principal))
  # Toutes les racines du polynôme caractéristiques sont en dehors du cercle unité (car
  # toutes les valeurs propres de phi(L) sont dans le cercle unité) -> le VAR est stationnaire
  # Tests sur les résidus
  # Tests d'absence d'autocorrélation de Portmanteau
  
  print("Test d'absence d'autocorrélation de Portmanteau - FAVAR principal")
  print(serial.test(FAVAR_principal))
  # La pvalue est supérieure à 5%, on ne rejette pas l'hypothèse nulle d'absence d'autocorrélation
  # Test de normalité
  print("Test de normalité de Jarque - Bera - FAVAR principal")
  print(normality.test(FAVAR_principal, multivariate.only = T))
  # Les pvalues sont inférieures à 1% : on rejette l'hypothèse nulle de normalité
  # Test d'absence d'effet ARCH
  print("Test d'absence d'effet ARCH - FAVAR principal")
  print(arch.test(FAVAR_principal, lags.multi = 10, multivariate.only = T))
  # La pvalue est de 1, les résidus ne présentent pas d'effet ARCH
  
  # Autres FAVAR
  # Création d'une liste pour  récupérer chaque VAR
  list_vars <- list()
  source("calc_stats_shock.R")
  # Création des dataframes dont on a besoin pour le graphique 6
  
  df_shock_ind_prod <- as.data.frame(matrix(0, nrow = 5, ncol=ncol(data_commo)))
  colnames(df_shock_ind_prod)<-colnames(data_commo)
  rownames(df_shock_ind_prod)<-c('1-2std', '1-std','med','std','2std')
  
  df_shock_ex_rate <- as.data.frame(matrix(0, nrow = 5, ncol=ncol(data_commo)))
  colnames(df_shock_ex_rate)<-colnames(data_commo)
  rownames(df_shock_ex_rate)<-c('1-2std', '1-std','med','std','2std')
  
  df_shock_int_rate <- as.data.frame(matrix(0, nrow = 5, ncol=ncol(data_commo)))
  colnames(df_shock_int_rate)<-colnames(data_commo)
  rownames(df_shock_int_rate)<-c('1-2std', '1-std','med','std','2std')
  
  df_shock_oil_price <- as.data.frame(matrix(0, nrow = 5, ncol=ncol(data_commo)))
  colnames(df_shock_oil_price)<-colnames(data_commo)
  rownames(df_shock_oil_price)<-c('1-2std', '1-std','med','std','2std')
  
  df_shock_f1 <- as.data.frame(matrix(0, nrow = 5, ncol=ncol(data_commo)))
  colnames(df_shock_f1)<-colnames(data_commo)
  rownames(df_shock_f1)<-c('1-2std', '1-std','med','std','2std')
  
  df_shock_f2 <- as.data.frame(matrix(0, nrow = 5, ncol=ncol(data_commo)))
  colnames(df_shock_f2)<-colnames(data_commo)
  rownames(df_shock_f2)<-c('1-2std', '1-std','med','std','2std')
  
  
  
  for (i in 1:15){
    principal_components <- factors_ACP(as.matrix(data_commo[,-i]), 
                                        as.matrix(data_eco), 2)
    df_FAVAR_commo <- scale(as.data.frame(cbind(stationnary_data_before_2008$`Global Industrial Production`,
                                                stationnary_data_before_2008$`Real interest Rate`,
                                                stationnary_data_before_2008$`Real Exchange Rates`,
                                                stationnary_data_before_2008$`WTI Crude Oil`,
                                                principal_components, data_commo[i])))
    colnames(df_FAVAR_commo) = c("Industrial Production", "Real Interest Rates", 
                                 "Real Exchange Rates", "Oil Prices", "Food", "Metals", colnames(data_commo)[i])
    FAVAR_commo <- VAR(y = df_FAVAR_commo, type = "none", p = 4)
    cat("Résultats pour le FAVAR avec la matière première : ", colnames(data_commo)[i])
    
    if (colnames(data_commo)[i] == "Rice"){
      irf_rice_FAVAR = irf(FAVAR_commo, n.ahead = 12, response = "Rice", ortho = T, runs = 500)
    }
    
    if (colnames(data_commo)[i] == "Lead"){
      irf_lead_FAVAR <- irf(FAVAR_commo, n.ahead = 12, response = "Lead", ortho = T, runs=500)
    }
    
    # Passage d'un VAR réduit à un VAR structurel en orthogonalisant les chocs
    SVAR_commo <- id.chol(FAVAR_commo)
    
    # Deuxième étape : bootstrap pour construire les IRF
    boot.irf <- mb.boot(SVAR_commo, b.length=13, nboot=100, n.ahead=12, nc=1)
    
    # Troisième étape : bootstrap after bootstrap
    bab.irf <- ba.boot(boot.irf, nc=1)
    #x11();
    #plot(bab.irf, lowerq = c(0.1, 0.32), upperq=c(0.9, 0.68))
    # Récupération des valeurs
    df_shocks <- as.data.frame(cumsum(bab.irf$true$irf[,44:49]))
    
    # Calcul des statistiques
    df_stat_shocks <- stats_shocks(df_shocks)
    
    # Reporting des statistiques
    df_shock_ind_prod[,i]<-df_stat_shocks[,1]
    df_shock_int_rate[,i]<-df_stat_shocks[,2]
    df_shock_ex_rate[,i]<-df_stat_shocks[,3]
    df_shock_oil_price[,i]<-df_stat_shocks[,4]
    df_shock_f1[,i]<-df_stat_shocks[,5]
    df_shock_f2[,i]<-df_stat_shocks[,6]
  }
  
 
  
  
  # Décomposition de la variance
  x11()
  fevd_FAVAR_principal <- fevd(FAVAR_principal, n.ahead=12)
  plot(fevd_FAVAR_principal, addbars = 2, c=c("darkblue",'orange','darkred','yellow','darkgreen',
                                              'grey'))
  
  # Récupération des stats IRF
  {
    chocs_list <- list('prod indus' = df_shock_ind_prod, "Taux d'int" = df_shock_int_rate, 
                       'Taux de change' = df_shock_ex_rate, "Oil" = df_shock_oil_price, 
                       'Facteur Food' = df_shock_f1,'Facteur Metals' = df_shock_f2)
    write.xlsx(chocs_list, file = 'Résultats chocs cumsum.xlsx')
  }


# Test de Granger : l'ordre des auteurs est-il statistiquement pertinent ?
source("test_granger.R")
results_granger <- granger_tests(df_FAVAR_principal, lags = 1)
print(results_granger)
}

# FAVAR post-2008
{
  data_eco_post_2008 <- stationnary_data_after_2008[,17:20]
  data_commo_post_2008 <- stationnary_data_after_2008[,2:16]
  principal_components_global_after_2008 <- factors_ACP(as.matrix(data_commo_post_2008), 
                                             as.matrix(data_eco_post_2008),4 )
  nbvar <- ncol(principal_components_global_after_2008) + 4
  # FAVAR principal : on met les variables dans l'ordre
  df_FAVAR_principal_after_2008 <- scale(as.data.frame(cbind(stationnary_data_after_2008$`Global Industrial Production`,
                                                  stationnary_data_after_2008$`Real interest Rate`,
                                                  stationnary_data_after_2008$`Real Exchange Rates`,
                                                  stationnary_data_after_2008$`WTI Crude Oil`,
                                                  principal_components_global_after_2008)))
  colnames(df_FAVAR_principal_after_2008) = c("Industrial Production", "Real Interest Rates", 
                                   "Real Exchange Rates", "Oil Prices", "F1", "F2","F3", "F4")
  FAVAR_principal_after_2008 <- VAR(y = df_FAVAR_principal_after_2008, type = "none", p = 4)
  summary(FAVAR_principal_after_2008)
  
  
  # Fonctions de réponses impultionnelles
  # Etape 1 : orthogonalisation des chocs par décomposition de Cholesky.
  SFAVAR_principal_after_2008 <- id.chol(FAVAR_principal_after_2008)
  
  # Etape 2 : bootstrap pour construire les IRF
  boot.irf_principal <- mb.boot(SFAVAR_principal_after_2008, b.length=13, nboot=500, n.ahead=12, nc=1)
  
  # Etape 3 : bootstrap after bootstrap
  nb_boot = 500
  bab.irf_principal <- ba.boot(boot.irf_principal, nc=1)
  x11();
  plot(bab.irf_principal, lowerq = c(0.1, 0.32), upperq=c(0.9, 0.68)) # IRF non cumulées
  IRF_cum_func <- IRF_cum(bab.irf_principal, nb_boot, nbvar) # IRF cumulées
  irf_SVAR_cum_func <- IRF_cum_func[[1]] # IRF cumulée
  irf_SVAR_bootstrap_func <- IRF_cum_func[[2]] # IRF boostrapée cumulée
  quantile_inf <- IRF_cum_func[[3]]
  quantile_sup <- IRF_cum_func[[4]]
}

###############################################################################
# ------------------------ Sixième étape : FECM -------------------------------
###############################################################################
{
  # Rappel : data_before_2008 = données non stationnarisées
  # Récupération des composantes principales
  data_eco_level <- data_before_2008[,17:20]
  data_commo_level <- data_before_2008[,2:16]
  principal_components_global_level <- factors_ACP(as.matrix(data_commo_level), 
                                                   as.matrix(data_eco_level), 2)
  
  # On vérifie que les facteurs sont I(1)
  dataframe_factors <- as.data.frame(cbind(data_before_2008[, 1], principal_components_global_level))
  colnames(dataframe_factors) <- c("Dates", "Food", "Metals")
  adf_test_factors_level <- ADF_sequential(data = dataframe_factors, start_date = c(1976,1), frequency = 4)
  print("Stratégie séquentielle - facteurs extraits des variables en niveau")
  print(adf_test_factors_level$ADF_sequential_stats)
  
  # Les facteurs sont bien I(1), sans constante ni tendance
  
  # FECM global 
  df_FECM_principal <- scale(as.data.frame(cbind(data_before_2008$`Global Industrial Production`,
                                                 data_before_2008$`Real interest Rate`,
                                                 data_before_2008$`Real Exchange Rates`,
                                                 data_before_2008$`WTI Crude Oil`,
                                                 principal_components_global_level)))
  colnames(df_FECM_principal) = c("Industrial Production", "Real Interest Rates", 
                                  "Real Exchange Rates", "Oil Prices", "Food", "Metals")
  
  # On observe la relation de long terme pour savoir s'il y a une constante
  Y <- df_FECM_principal[, 1]
  X <- df_FECM_principal[, -1]
  modele <- lm(Y ~ ., data = data.frame(Y = Y, X))
  # summary(modele)
  
  # Choix du nombre optimal de retards
  print("Nombre optimal de retards dans le VECM")
  print(VARselect(y = df_FECM_principal, lag.max = 6, type = c("none"))) # trend car variables non statio anyway
  
  # Test de la trace de Johansen 
  trace_test_global <- ca.jo(df_FECM_principal, type = 'trace', ecdet = 'none', K = 2,
                             spec = 'transitory')
  print(summary(trace_test_global))
  # On conclut à l'absence de relation de cointégration entre les 6 variables. 
  
  # On fait un test avec K = 5 car dans le papier ils ont des VAR à 4 lags, et
  # la fonction ca.jo prend K = le nombre de lag du VAR en niveau donc 5. 
  # Test de la trace de Johansen 
  test_5_lags <- ca.jo(df_FECM_principal, type = 'trace', ecdet = 'none', K = 5,
                             spec = 'transitory')
  print(summary(test_5_lags))
  
  # FECM avec une matière première
  # Tout d'abord, on supprime les variables stationnaires (autour d'une tendance ou constante).
  # N'étant pas I(1), elles ne peuvent pas faire parti d'une relation de cointégration.
  # Cela concerne l'aluminium, le zinc, le maïs, le sucre et le coton
  data_commo_NS <- data_commo_level[-c(1, 7, 10, 13, 15)] 
  
  for (i in 1:ncol(data_commo_NS)){
    id <- which(colnames(data_commo_level) == colnames(data_commo_NS)[i])
    principal_components_level <- factors_ACP(as.matrix(data_commo_level[,-id]), 
                                              as.matrix(data_eco_level), 2)
    df_FECM_commo <- scale(as.data.frame(cbind(data_before_2008$`Global Industrial Production`,
                                               data_before_2008$`Real interest Rate`,
                                               data_before_2008$`Real Exchange Rates`,
                                               data_before_2008$`WTI Crude Oil`,
                                               principal_components_level, data_commo_NS[i])))
    colnames(df_FECM_commo) = c("Industrial Production", "Real Interest Rates", 
                                "Real Exchange Rates", "Oil Prices", "Food", "Metals", colnames(data_commo_NS)[i])
    
    # en testant les régressions linéraires nous concluons qu'il n'y a pas de
    # constantes dans la relation de long terme
    trace_test <- ca.jo(df_FECM_commo, type = 'trace', ecdet = 'none', K = 2,
                        spec = 'transitory')
    cat("Test de la trace. Matière première :", colnames(data_commo_NS)[i], "###\n")
    print(summary(trace_test))
    print(cbind(round(trace_test@teststat,2), trace_test@cval))}
 
  # On retient deux FECM : un avec le plomb, un avec le riz
  
  
  # -------------------------- FECM - Lead --------------------------------------
  
  # Calcul des facteurs sans le plomb
  principal_components_lead_lvl <- factors_ACP(as.matrix(data_commo_level[,-4]), 
                                               as.matrix(data_eco_level), 2)
  df_FECM_lead <- scale(as.data.frame(cbind(data_before_2008$Lead,
                                            data_before_2008$`Global Industrial Production`,
                                            data_before_2008$`Real interest Rate`,
                                            data_before_2008$`Real Exchange Rates`,
                                            data_before_2008$`WTI Crude Oil`,
                                            principal_components_lead_lvl)))
  colnames(df_FECM_lead) = c("Lead", "Industrial Production", "Real Interest Rates", 
                             "Real Exchange Rates", "Oil Prices", "Food", "Metals")
  
  # On observe la relation de long terme pour observer les significativités des 
  # coefficients ainsi que la présence ou non de constante
  Y <- df_FECM_lead[, 1]
  X <- df_FECM_lead[, -1]
  modele <- lm(Y ~ ., data = data.frame(Y = Y, X))
  summary(modele)
  
  # On prend un retard de moins que le VAR optimal
  FECM_lead <- VECM(data=df_FECM_lead, lag=1, r=1, estim = 'ML', LRinclude = 'none',
                    include = 'none')
  print(summary(FECM_lead))
  
  # -------------------------- FECM - Rice --------------------------------------
  
  # Calcul des facteurs sans le plomb
  principal_components_rice_lvl <- factors_ACP(as.matrix(data_commo_level[,-11]), 
                                               as.matrix(data_eco_level), 2)
  df_FECM_rice <- scale(as.data.frame(cbind(data_before_2008$Rice, 
                                            data_before_2008$`Global Industrial Production`,
                                            data_before_2008$`Real interest Rate`,
                                            data_before_2008$`Real Exchange Rates`,
                                            data_before_2008$`WTI Crude Oil`,
                                            principal_components_rice_lvl)))
  colnames(df_FECM_rice) = c("Rice", "Industrial Production", "Real Interest Rates", 
                             "Real Exchange Rates", "Oil Prices", "Food", "Metals")
  
  # On observe la relation de long terme pour observer les significativités des 
  # coefficients ainsi que la présence ou non de constante
  Y <- df_FECM_rice[, 1]
  X <- df_FECM_rice[, -1]
  modele <- lm(Y ~ ., data = data.frame(Y = Y, X))
  summary(modele)
  
  # On prend un retard de moins que le VAR optimal
  FECM_rice <- VECM(data=df_FECM_rice, lag=1, r=1, estim = 'ML', LRinclude = 'none',
                    include = 'none')
  print(summary(FECM_rice))
  
  
  # -------------------------- IRF --------------------------------------
  
  # On commence par remettre les variables dans le bon ordre
  principal_components_lead_lvl <- factors_ACP(as.matrix(data_commo_level[,-4]), 
                                               as.matrix(data_eco_level), 2)
  df_FECM_lead <- scale(as.data.frame(cbind(data_before_2008$`Global Industrial Production`,
                                            data_before_2008$`Real interest Rate`,
                                            data_before_2008$`Real Exchange Rates`,
                                            data_before_2008$`WTI Crude Oil`,
                                            principal_components_lead_lvl, data_before_2008$Lead)))
  colnames(df_FECM_lead) = c("Industrial Production", "Real Interest Rates", 
                             "Real Exchange Rates", "Oil Prices", "Food", "Metals", "Lead")
  
  # permet de transformer en un objet VAR pour les fonctions d'IRF
  trace_test_lead <- ca.jo(df_FECM_lead, type = 'trace', ecdet = 'none', K = 2,
                           spec = 'transitory')
  
  # permet de transformer en un objet VAR pour les fonctions d'IRF
    vecm_var_lead <- vec2var(trace_test_lead, 1)
  
  ir_lead <- irf(vecm_var_lead, n.ahead = 12, response = "Lead", ortho = TRUE, runs = 500)

  # On commence par remettre les variables dans le bon ordre
  principal_components_rice_lvl <- factors_ACP(as.matrix(data_commo_level[,-11]), 
                                               as.matrix(data_eco_level), 2)
  df_FECM_rice <- scale(as.data.frame(cbind(data_before_2008$`Global Industrial Production`,
                                            data_before_2008$`Real interest Rate`,
                                            data_before_2008$`Real Exchange Rates`,
                                            data_before_2008$`WTI Crude Oil`,
                                            principal_components_rice_lvl, 
                                            data_before_2008$Rice)))
  colnames(df_FECM_rice) = c("Industrial Production", "Real Interest Rates", 
                             "Real Exchange Rates", "Oil Prices", "Food", "Metals", 
                             "Rice")
  
  
  trace_test_rice <- ca.jo(df_FECM_rice, type = 'trace', ecdet = 'none', K = 2,
                      spec = 'transitory')
  
  # permet de transformer en un objet VAR pour les fonctions d'IRF
  vecm_var_rice <- vec2var(trace_test_rice, 1)
  
  ir_rice <- irf(vecm_var_rice, n.ahead = 12, response = "Rice", ortho = TRUE, runs = 500)
  
  # Plot d'IRF
  # Il se peut qu'il faille confirmer explicitement l'affichage. Dans ce cas, il suffit de
  # cliquer sur l'image qui sort au fur et à mesure. 
  plot(ir_rice)
  plot(ir_lead)
  plot(irf_rice_FAVAR)
  plot(irf_lead_FAVAR)

}





