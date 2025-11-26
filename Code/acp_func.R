factors_ACP <- function(data_commo, data_eco, nfactors){
  C <- principal(cbind(data_eco, data_commo), nfactors = nfactors, rotate = "quartimax", scores = T)$scores
  F_commo <- principal(data_commo, nfactors = nfactors, rotate = "quartimax", scores = T)$scores
  reg <- lm(C ~ F_commo + data_eco)
  summary(reg)
  F_hat <- C - data.matrix(data_eco)%*%reg$coefficients[4:7,]
  return (F_hat)
}