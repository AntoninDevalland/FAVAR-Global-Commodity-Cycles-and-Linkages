descriptive_stats <- function(data) {
  # Calcul des statistiques descriptives
  stats <- data.frame(
    Moyenne = sapply(data, mean, na.rm = TRUE),
    Ecart_type = sapply(data, sd, na.rm = TRUE),
    Etendue = sapply(data, function(x) diff(range(x, na.rm = TRUE))),
    Skewness = sapply(data, skewness, na.rm = TRUE),
    Kurtosis = sapply(data, kurtosis, na.rm = TRUE),
    Minimum = sapply(data, min, na.rm = TRUE),
    Maximum = sapply(data, max, na.rm = TRUE),
    Médiane = sapply(data, median, na.rm = TRUE)
  )
  
  return(stats)
}