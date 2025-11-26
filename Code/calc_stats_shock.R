#############################################################
### Fonction permettant de réaliser les calculs de stats  ###
###             pour le sixième graphique                 ###
#############################################################

# Input : Un dataframe en entrée contenant, pour une matière première,
# les chocs sur 12 mois de chaque variable.

# Output : un dataframe (5,6) contenant, pour chaque shock, la mediane, le 
# quantile 32%, le quantile 68%, le quantile 10% et le quantile 90%.


library(rstudioapi)
setwd(dir=dirname(rstudioapi::getSourceEditorContext()$path))

stats_shocks<-function(df_shocks)
{
  # Calcul des quantiles à 10, 32, 50, 68 et 90% pour les shocks appliquées à la commo
  # sur 12 mois à venir
  df_stat_shocks <- cbind(stack(lapply(df_shocks, quantile, prob = 0.1, names = FALSE))[1],
                     stack(lapply(df_shocks, quantile, prob = 0.32, names = FALSE))[1],
                     stack(lapply(df_shocks, quantile, prob = 0.5, names = FALSE))[1],
                     stack(lapply(df_shocks, quantile, prob = 0.68, names = FALSE))[1])
  df_stat_shocks <- cbind(df_stat_shocks, stack(lapply(df_shocks, quantile, prob = 0.9, names = FALSE))[1])
  # Changement de nom de colonne
  colnames(df_stat_shocks)<-c('10%','32%','50%','68%','90%')
  # transpose pour récupérer un dataframe au format(stats, choc)
  df_stat_shocks <- t(df_stat_shocks)
}