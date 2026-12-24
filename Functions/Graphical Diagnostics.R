# Graphical Diagnostics
plotsf <- function(origm, newms=NULL){
  diag_origm <- broom::augment(origm) %>%
    mutate(row_id = row_number(), abs_std_resid = abs(.std.resid))
  
  # orig three plots:
  origm_res_fit <- ggplot(diag_origm, aes(x = .fitted, y = .resid)) +
    geom_hline(yintercept = 0, linewidth = 0.6, color = "gray40") +
    geom_point(alpha = 0.75, size = 2) +
    geom_smooth(method = "loess", se = TRUE, color = "#2C7FB8", linewidth = 1) +
    labs(x = "Fitted values", y = "Residuals")
  origm_scale <- ggplot(diag_origm, aes(x = .fitted, y = sqrt(abs(.std.resid)))) + 
    geom_point(alpha = 0.75, size = 2) + 
    geom_smooth(method = "loess", se = TRUE, color ="#1B9E77", linewidth = 1) +
    labs(x = "Fitted values", 
         y = expression(sqrt("|Standardized residual|")))
  qq_origm <- diag_origm %>%
    arrange(.std.resid) %>%
    mutate(theo_q = qnorm(ppoints(n())))
  origm_qq <- ggplot(qq_origm, aes(x = theo_q, y = .std.resid)) + geom_point(alpha = 0.8, size = 2) + 
    geom_abline(slope = 1, intercept = 0, color = "gray40", linewidth = 0.8) + 
    labs(x = "Theoretical quantiles", y = "Standardized residuals")
  
  # candidate plots
  if (length(newms)==0){
    plot(origm_res_fit)
    plot(origm_scale)
    plot(origm_qq)
    
    e_origm <- resid(origm)
    plot(e_origm, type="p", xlab="Observation Order", ylab="Residuals")
    abline(h=0, col="red")
    
  } else {
    for (candm in newms){ # Residuals vs. Fitted
      diag_candm <- broom::augment(candm) %>%
        mutate(row_id = row_number(), abs_std_resid = abs(.std.resid))
      candm_res_fit <- ggplot(diag_candm, aes(x = .fitted, y = .resid)) +
        geom_hline(yintercept = 0, linewidth = 0.6, color = "gray40") +
        geom_point(alpha = 0.75, size = 2) +
        geom_smooth(method = "loess", se = TRUE, color = "#2C7FB8", linewidth = 1) +
        labs(x = "Fitted values", y = "Residuals")
      plot(origm_res_fit|candm_res_fit)
    }
    for (candm in newms){ # Scale-Location
      diag_candm <- broom::augment(candm) %>%
        mutate(row_id = row_number(), abs_std_resid = abs(.std.resid))
      candm_scale <- ggplot(diag_candm, aes(x = .fitted, y = sqrt(abs(.std.resid)))) + 
        geom_point(alpha = 0.75, size = 2) + 
        geom_smooth(method = "loess", se = TRUE, color ="#1B9E77", linewidth = 1) +
        labs(x = "Fitted values", 
             y = expression(sqrt("|Standardized residual|")))
      plot(origm_scale|candm_scale)
    }
    for(candm in newms){ # Normal Q-Q
      diag_candm <- broom::augment(candm) %>%
        mutate(row_id = row_number(), abs_std_resid = abs(.std.resid))
      qq_candm <- diag_candm %>%
        arrange(.std.resid) %>%
        mutate(theo_q = qnorm(ppoints(n())))
      candm_qq <- ggplot(qq_candm, aes(x = theo_q, y = .std.resid)) + 
        geom_point(alpha = 0.8, size = 2) + 
        geom_abline(slope = 1, intercept = 0, color = "gray40", linewidth = 0.8) + 
        labs(x = "Theoretical quantiles", y = "Standardized residuals")
      plot(origm_qq|candm_qq)
    }
    
    e_origm <- resid(origm) # Residual vs. Order
    plot(e_origm, type="p", xlab="Observation Order", ylab="Residuals")
    abline(h=0, col="red")
    for(candm in newms){ 
      e_candm <- resid(candm)
      plot(e_candm, type="p", xlab="Observation Order", ylab="Residuals")
      abline(h=0, col="red")
    }
  } 
}

plotsf(m7)
