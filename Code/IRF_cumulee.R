################################################################
### Fonction permettant de calculer les IRF cumulées du SVAR ###
################################################################

# Objectif de la fonction : calculer les IRF cumulées à partir 
# des IRFs obtenus avec la méthode de double bootstrap de Killian


library(rstudioapi)
setwd(dir=dirname(rstudioapi::getSourceEditorContext()$path))

IRF_cum <- function(irf_bab, nb_boot, nvar)
{
  irf_SVAR_cum <- cumsum(irf_bab$true$irf) # Récupération des IRF cumulées
  irf_bootstrap_cum <- irf_bab$bootstrap
  for(t in 1:nb_boot)
  {
    irf_bootstrap_cum[[t]]$irf <- cumsum(irf_bootstrap_cum[[t]]$irf) # Récupération des IRF cumulées bootstrapées pour les bandes
  }
  
  # Calcul des quantiles sur les bootstrap
  mat.boostrap_cum <- array(0, c(12, ncol(irf_bab$true$irf), nb_boot))
  for(i in 1:nb_boot){
    mat.boostrap_cum[,,i] <- as.matrix(irf_bootstrap_cum[[i]]$irf)
  }
  
  # Quantile pour la borne inf et supérieure
  # Veut récupérer 2 quantiles (1 ecart-type et 2 ecart-types)
  quantile_inf <- array(0, dim = c(12, ncol(irf_bab$true$irf), 2))
  quantile_sup <- array(0, dim = c(12, ncol(irf_bab$true$irf), 2))
  # Boucle sur l'horizon
  for(i in 1:12){
    # boucle sur les fonctions de réponses impulsionnelles
    for(j in 1:ncol(irf_bab$true$irf)){
      # Récupération des quantiles pour les probas souhaitées 
      quantile_inf[i,j, ] <- quantile(mat.boostrap_cum[i,j, ], probs = c(0.1, 0.32))
      quantile_sup[i,j, ] <- quantile(mat.boostrap_cum[i,j, ], probs = c(0.68, 0.9))
    }
  }
  
  # Nom des variables utilisées
  if(nvar == 6){
    name <- c("ind prod",'interest rate','exchange rate','oil_price','Factor 1','Factor 2')
  }else if(nvar == 8){
    name <- c("ind prod",'interest rate','exchange rate','oil_price','Factor 1','Factor 2','Factor 3','Factor 4')
  }
  
  nrow <- nvar%/%2 + nvar%%2
  
  # Boucle sur le nombre de variable
  for(i in 1:nvar)
  {
    # Affichage graphique des résultats
    x11();layout(matrix(1:nvar, nrow,2))
    
    j = i
    cpt_titre <- 1 # Pour itérer sur les titres pendant la boucle
    # Boucle pour récupérer les IRF associées à une même variable
    while(j < ncol(irf_bab$true$irf))
    {
      # Récupération des chocs et des quantiles associés
      mat_shocks <- cbind(irf_SVAR_cum[,j+1], 
                          quantile_inf[,j+1,1], quantile_inf[,j+1,2], 
                          quantile_sup[,j+1,1],
                          quantile_sup[,j+1,2],
                          rep(0,12))
      matplot(x=1:12, mat_shocks, type = c("l","l","l","l","l"), lty = c(1,3,2,3,2), 
              col = c("blue", "black", "green",'black','green','red'), main = name[cpt_titre],
              lwd = 2)
      legend("topright", legend = c("10%", "32%", "Médiane", "68%", "90%"), 
             col = c("black", "green","blue",'black',"green"),
             lty =c(3,2,1,2,3))
      
      # Incrémentation des compteur (nvar plus loin)
      j <- j + nvar
      cpt_titre <- cpt_titre + 1
    }
  }
  return(list(irf_SVAR_cum = irf_SVAR_cum, irf_boostrap_cum = irf_bootstrap_cum,
              quantile_inf = quantile_inf, quantile_supp=quantile_sup))
}