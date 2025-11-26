granger_tests <- function(data, lags) {
  colnames(data) <- make.names(colnames(data), unique = TRUE)
  
  # Stockage des pvalues
  results <- matrix(0, nrow = ncol(data), ncol = ncol(data), 
                    dimnames = list(colnames(data), colnames(data)))
  
  # Boucle sur toutes les combinaisons de variables
  for (var_y in 1:ncol(data)) {
    for (var_x in 1:ncol(data)) {
      if (var_x != var_y) {
          # VAR à 2 variables pour tester la causalité 
          VAR_dual <- VAR(data[, c(var_y, var_x)], p = lags, type = "none")
          # La variable x cause la variable y
          granger <- causality(VAR_dual, cause = colnames(data)[var_x])
          
          # En ligne, la variable causale, en colonne la variable causée
          results[var_x, var_y] <- granger$Granger$p.value
        }        
      }
  }
  return(results)
}
  
