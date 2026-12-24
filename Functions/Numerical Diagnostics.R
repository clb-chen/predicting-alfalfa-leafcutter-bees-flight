# Numerical Diagnostics Function:
diagsf <- function(origm, newms=NULL){
  v_Model <- c("Original Model")
  v_RESET <- c(resettest(origm)$p.value)
  v_BP <- c(bptest(origm)$p.value)
  v_shapiro <- c(shapiro.test(resid(origm))$p.value)
  v_DW <- c(dwtest(origm)$p.value)
  
  if (length(newms)!=0){
    x <- 1
    v_Model <- c("Previous Model")
    for (candm in newms){
      v_Model <- append(v_Model, x)
      x <- x+1
      v_RESET <- append(v_RESET, resettest(candm)$p.value)
      v_BP <- append(v_BP, bptest(candm)$p.value)
      v_shapiro <- append(v_shapiro, shapiro.test(resid(candm))$p.value)
      v_DW <- append(v_DW, dwtest(candm)$p.value)
    }
  }
  
  diags <- data.frame(
    Model = v_Model,
    RESET = v_RESET,
    BP = v_BP,
    shapiro = v_shapiro,
    DW = v_DW,
    row.names=NULL
  )
  
  return(diags)
}
