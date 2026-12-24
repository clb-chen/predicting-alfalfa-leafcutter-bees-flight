# Model Selection Dataframe function
criteriaf <- function(prevm=NULL, origm, newms=NULL){
  
  v_Model <- c("Original Model")
  v_AdjR2 <- c(summary(origm)$adj.r.squared)
  
  if(length(prevm)!= 0){ # If there was a model before the origimal model
    v_pval <- c(anova(prevm, origm)$"Pr(>F)"[2])
    v_Mallows_cp <- c(ols_mallows_cp(prevm,origm))
  } else{ # If this is the first model created
    v_pval <- c(anova(origm)$"Pr(>F)"[1])
    v_Mallows_cp <- c(ols_mallows_cp(origm,origm))
  }
  
  v_p <- c(origm$rank)
  v_AIC <- c(AIC(origm))
  v_BIC <- c(BIC(origm))
  
  if (length(newms)!=0) { # If comparing models
    x <- 1
    v_Model <- c("Previous Model")
    for (candm in newms){
      v_Model <- append(v_Model, x)
      x <- x+1
      v_AdjR2 <- append(v_AdjR2, summary(candm)$adj.r.squared)
      v_pval <- append(v_pval, anova(origm,candm)$"Pr(>F)"[2])
      v_Mallows_cp <- append(v_Mallows_cp, ols_mallows_cp(origm,candm))
      v_p <- append(v_p, candm$rank)
      v_AIC <- append(v_AIC, AIC(candm))
      v_BIC <- append(v_BIC, BIC(candm))
    }
  }
  
  criteria <- data.frame(
    Model = v_Model,
    AdjR2 = v_AdjR2,
    pval = v_pval,
    Mallows_cp = v_Mallows_cp,
    p = v_p,
    AIC = v_AIC,
    BIC = v_BIC
  )
  
  return(criteria)
}
