factor_analysis_pertinence <- function(data, first_year, last_year) {

  data_scaled <- scale(data)
  corr_matrix <- cor(data_scaled)
  
  # Test de KMO et de Bartlett
  # Le test KMO analyse les corrélations totales et partielles.
  # Si le KMO global est supérieur à 0.8, l'analyse factorielle est jugée "bonne".
  cat("Résultats du test KMO :\n")
  print(KMO(corr_matrix))
  
  # Le test de sphercité de Bartlett teste si la matrice de corrélation est non significativitement
  # différente de la matrice identité (si oui, alors l'analyse factorielle est non pertinente)
  
  cat("Résultats du test de sphéricité de Bartlett :\n")
  print(cortest.bartlett(corr_matrix, n = nrow(data_scaled)))
  
  # Détermination du nombre de facteurs
  # Le critère de Kaiser recommande de ne prendre que les facteurs associés à 
  # une valeur propre de 1. Sinon, le "test du coude" est une bonne alternative.
  eigenvalues <- eigen(corr_matrix)$values
  x11()
  plot(
    eigenvalues,
    type = "b",
    main = paste("Scree Plot pour le choix du nombre de facteurs,", first_year, "-", last_year),
    xlab = "Nombre de facteurs",
    ylab = "Valeurs propres",
    pch = 19,
    col = "blue"
  )
  abline(h = 1, col = "red", lty = 2)
  
  # Retour des résultats
  list(corr_matrix = corr_matrix, eigenvalues = eigenvalues)
}

factor_analysis <- function(data, nfactors, method = "gls", rotation = "quartimax") {
  data_scaled <- scale(data)
  # Fonction d'analyse factorielle
  factor_analysis_results <- fa(data_scaled, nfactors = nfactors, fm = method, 
                                covar = FALSE, rotate = rotation, scores = "Bartlett")
  
  # Calcul des charges factorielles
  factor_loadings <- factor_analysis_results$loadings
  cat("Charges factorielles après rotation ", rotation, ":\n")
  print(factor_loadings)
  
  # Biplot des charges factorielles
  if (nfactors == 2){
  x11()
  plot(
    factor_loadings, type = "n", 
    main = paste("Biplot après rotation", rotation), 
    xlab = "Facteur 1", ylab = "Facteur 2", 
    xlim = c(-1, 1), ylim = c(-1, 1),  
    asp = 1
  )
  symbols(0, 0, circles = 1, inches = FALSE, add = TRUE, lwd = 2, col = "black")
  arrows(0, 0, factor_loadings[, 1], factor_loadings[, 2], length = 0.1, col = "blue", lwd = 1)
  text(
    factor_loadings[, 1] * 1.1,  
    factor_loadings[, 2] * 1.1, 
    labels = rownames(factor_loadings), 
    col = "red", cex = 0.8, pos = 4  
  )
  abline(h = 0, v = 0, col = "gray", lty = 2)
  }
  
  # Variance commune et variance spécifique
  communalities <- factor_analysis_results$communality
  cat("Communautés :\n")
  print(communalities)
  
  uniqueness <- factor_analysis_results$uniquenesses
  cat("Unicités :\n")
  print(uniqueness)
  
  # Coefficients des scores factoriels
  score_coefficients <- factor_analysis_results$weights
  cat("Coefficients de score :\n")
  print(score_coefficients)
  
  # Renvoi des résultats
  list(
    factor_analysis_results = factor_analysis_results,
    communalities = communalities,
    uniqueness = uniqueness,
    score_coefficients = score_coefficients,
    factor_scores = factor_analysis_results$scores
  )
}