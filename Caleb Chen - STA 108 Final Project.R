# Setup
knitr::opts_chunk$set(echo = FALSE, message = FALSE, warning = FALSE)

# Packages used in this lab
pkgs <- c(
  "tidyverse", "broom", "car", "lmtest", "sandwich",
  "patchwork", "ggrepel", "performance", "knitr", "olsrr", "kableExtra"
)
to_install <- pkgs[!pkgs %in% installed.packages()[, "Package"]]
if (length(to_install) > 0) install.packages(to_install, repos = 
                                               "https://cloud.r-project.org")
invisible(lapply(pkgs, library, character.only = TRUE))

# Data and Research Question
complete_df <- read_csv("Activityflight.csv")
df <- na.omit(data.frame(complete_df[7], complete_df[10], complete_df[11], 
                         complete_df[12], complete_df[13], complete_df[14], 
                         complete_df[15], complete_df[16], complete_df[17]))


# 2. Exploratory Data Analysis
summary(df)

sumt <- data.frame(
  Time_Mins = c(mean(df$Time_Mins), sd(df$Time_Mins), max(df$Time_Mins) - min(df$Time_Mins)),
  SinceSunrise_Mins = c(mean(df$SinceSunrise_Mins), sd(df$SinceSunrise_Mins), max(df$SinceSunrise_Mins) - min(df$SinceSunrise_Mins)),
  Humidity = c(mean(df$Humidity), sd(df$Humidity), max(df$Humidity) - min(df$Humidity)),
  Pressure = c(mean(df$Pressure), sd(df$Pressure), max(df$Pressure) - min(df$Pressure)),
  Light = c(mean(df$Light), sd(df$Light), max(df$Light) - min(df$Light)),
  Wind = c(mean(df$Wind), sd(df$Wind), max(df$Wind) - min(df$Wind)),
  Outside = c(mean(df$Outside), sd(df$Outside), max(df$Outside) - min(df$Outside)),
  Inside = c(mean(df$Inside), sd(df$Inside), max(df$Inside) - min(df$Inside)),
  Face = c(mean(df$Face), sd(df$Face), max(df$Face) - min(df$Face)),
  row.names = c("Mean", "Standard Deviation", "Range")
)
knitr::kable(sumt, digits=4, align="c", caption="Data Summary")

# Boxplot Function
boxf <- function(xvar, t, y){
  boxplot(Time_Mins ~ xvar, data=df,
          main=t,
          xlab="Duration of First Flight (minutes)",
          ylab=y, horizontal=TRUE)
}

# Scatterplot Function
scatterf <- function(xvar, t, xlab){
  ggplot(df, aes(x=xvar, y=Time_Mins)) + geom_point(alpha=0.5) +
    geom_smooth(method="loess", se=FALSE, color="black") + theme_minimal() + 
    labs(title = t, 
         x=xlab,
         y="Duration of First Flight (minutes)")
}

scatterf(df$SinceSunrise_Mins, " ", "Time since sunrise (minutes)")
scatterf(df$Outside, " ", "Outside ambient temperature (Celsius)")
scatterf(df$Humidity, " ", "Humidity (percentage)")
scatterf(df$Pressure, " ", "Air pressure (pascals)")
scatterf(df$Inside, " ", "Internal temperature (Celsius)")
scatterf(df$Face, " ", "Front of nest box temperature (Celsius)")
scatterf(df$Light, " ", "Light (lux)")
scatterf(df$Wind, " ", "Wind speed (meters/second)")
 
# 3. Model Specification and Selection
m0 <- lm(Time_Mins ~ 1, data=df)    # m0: Initial Intercept-only Model
 
# Criteria dataframe function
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
 
# Forward Selection
criteria_m0 <- criteriaf(origm=m0)
criteria_m0
 
# Model with one best predictor
m1.1 <- lm(Time_Mins ~ SinceSunrise_Mins, data=df)
m1.2 <- lm(Time_Mins ~ Outside, data=df)
m1.3 <- lm(Time_Mins ~ Humidity, data=df)
m1.4 <- lm(Time_Mins ~ Pressure, data=df)
m1.5 <- lm(Time_Mins ~ Inside, data=df)
m1.6 <- lm(Time_Mins ~ Face, data=df)
m1.7 <- lm(Time_Mins ~ Light, data=df)
m1.8 <- lm(Time_Mins ~ Wind, data=df)
criteria_m1 <- criteriaf(NULL, m0, list(m1.1, m1.2, m1.3, m1.4, m1.5, m1.6, m1.7, m1.8))
criteria_m1
m1 <- m1.1
 
# Model with two best predictors
m2.1 <- lm(Time_Mins ~ SinceSunrise_Mins + Outside, data=df)
m2.2 <- lm(Time_Mins ~ SinceSunrise_Mins + Humidity, data=df)
m2.3 <- lm(Time_Mins ~ SinceSunrise_Mins + Pressure, data=df)
m2.4 <- lm(Time_Mins ~ SinceSunrise_Mins + Inside, data=df)
m2.5 <- lm(Time_Mins ~ SinceSunrise_Mins + Face, data=df)
m2.6 <- lm(Time_Mins ~ SinceSunrise_Mins + Light, data=df)
m2.7 <- lm(Time_Mins ~ SinceSunrise_Mins + Wind, data=df)
criteria_m2 <- criteriaf(m0, m1, list(m2.1, m2.2, m2.3, m2.4, m2.5, m2.6, m2.7))
criteria_m2
m2 <- m2.5
 
# Model with three best predictors
m3.1 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Outside, data=df)
m3.2 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity, data=df)
m3.3 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Pressure, data=df)
m3.4 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Inside, data=df)
m3.5 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Light, data=df)
m3.6 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Wind, data=df)
criteria_m3 <- criteriaf(m1, m2, list(m3.1, m3.2, m3.3, m3.4, m3.5, m3.6))
criteria_m3
m3 <- m3.2
 
# Model with four best predictors
m4.1 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + Outside, data=df)
m4.2 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + Pressure, data=df)
m4.3 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + Inside, data=df)
m4.4 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + Light, data=df)
m4.5 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + Wind, data=df)

criteria_m4 <- criteriaf(m2, m3, list(m4.1, m4.2, m4.3, m4.4, m4.5))
criteria_m4

m4 <- m4.4
 
# Model with five best predictors
m5.1 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + Light + Outside, data=df)
m5.2 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + Light + Pressure, data=df)
m5.3 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + Light + Inside, data=df)
m5.4 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + Light + Wind, data=df)

criteria_m5 <- criteriaf(m3, m4, list(m5.1, m5.2, m5.3, m5.4))
criteria_m5

m5 <- m5.4
 
# Model with six best predictors
m6.1 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + Light + Wind + Outside, data=df)
m6.2 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + Light + Wind + Pressure, data=df)
m6.3 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + Light + Wind + Inside, data=df)

criteria_m6 <- criteriaf(m4, m5, list(m6.1, m6.2, m6.3))
criteria_m6

m6 <- m6.3
 
# Model with seven best predictors
m7.1 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + Light + Wind + Inside + Outside, data=df)
m7.2 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + Light + Wind + Inside + Pressure, data=df)

criteria_m7 <- criteriaf(m5, m6, list(m7.1, m7.2))
criteria_m7

m7 <- m7.1
  
# Model with eight best predictors
m8 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + Light + Wind + Inside + Outside + Pressure, data=df)

criteria_m8 <- criteriaf(m6, m7, list(m8))
criteria_m8    
 # Adding an eighth predictor does not improve the model fit by much
 # m7: Initial Model Specified

# Initial Graphical Diagnostics
# Graphical diagnostics function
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
 

# Initial Numerical Diagnostics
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
 
pvals_m7 <- diagsf(m7)
pvals_m7 

# Model Remedies
## m9: Response Transformations
m9.1 <- lm(log(Time_Mins) ~ SinceSunrise_Mins + Face + Humidity + Light + Wind + Inside + Outside, data=df)
m9.2 <- lm(sqrt(Time_Mins) ~ SinceSunrise_Mins + Face + Humidity + Light + Wind + Inside + Outside, data=df)
m9.3 <- lm(1/(Time_Mins) ~ SinceSunrise_Mins + Face + Humidity + Light + Wind + Inside + Outside, data=df)

plotsf(m7, list(m9.1, m9.2, m9.3))

pvals_m9 <- diagsf(m7, list(m9.1, m9.2, m9.3))
pvals_m9

criteria_m9 <- criteriaf(m6, m7, list(m9.1, m9.2, m9.3))
criteria_m9
  # Transforming Response Y did not improve the curvature pattern and funnel shape
 
# m10: Polynomial Terms
# m10: Adding one polynomial term
m10.1 <- lm(Time_Mins ~ SinceSunrise_Mins + I(SinceSunrise_Mins^2) + Face + Humidity + Light + Wind + Inside + Outside, data=df)
m10.2 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + I(Face^2) + Humidity + Light + Wind + Inside + Outside, data=df)
m10.3 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + I(Humidity^2) + Light + Wind + Inside + Outside, data=df)
m10.4 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + Light + I(Light^2) + Wind + Inside + Outside, data=df)
m10.5 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + Light + Wind + I(Wind^2) + Inside + Outside, data=df)
m10.6 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + Light + Wind + Inside + I(Inside^2) + Outside, data=df)
m10.7 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + Light + Wind + Inside + Outside + I(Outside^2), data=df)

plotsf(m7, list(m10.1, m10.2, m10.3, m10.4, m10.5, m10.6, m10.7))

pvals_m10 <- diagsf(m7, list(m10.1, m10.2, m10.3, m10.4, m10.5, m10.6, m10.7))
pvals_m10

criteria_m10 <- criteriaf(m6, m7, list(m10.1, m10.2, m10.3, m10.4, m10.5, m10.6, m10.7))
criteria_m10
  # m10.6 greatlly improves the linearity and homoscedasticity assumptions and the adjusted R^2, mallows cp criteria.
m10 <- m10.6

# m11: Adding two polynomial terms
m11.1 <- lm(Time_Mins ~ SinceSunrise_Mins + I(SinceSunrise_Mins^2) + Face + Humidity + Light + Wind + Inside + I(Inside^2) + Outside, data=df)
m11.2 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + I(Face^2) + Humidity + Light + Wind + Inside + I(Inside^2) + Outside, data=df)
m11.3 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + I(Humidity^2) + Light + Wind + Inside + I(Inside^2) + Outside, data=df)
m11.4 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + Light + I(Light^2) + Wind + Inside + I(Inside^2) + Outside, data=df)
m11.5 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + Light + Wind + I(Wind^2) + Inside + I(Inside^2) + Outside, data=df)
m11.6 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + Light + Wind + Inside + I(Inside^2) + I(Inside^3) + Outside, data=df)
m11.7 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + Light + Wind + Inside + I(Inside^2) + Outside + I(Outside^2), data=df)

plotsf(m10, list(m11.1, m11.2, m11.3, m11.4, m11.5, m11.6, m11.7))

pvals_m11 <- diagsf(m10, list(m11.1, m11.2, m11.3, m11.4, m11.5, m11.6, m11.7))
pvals_m11

criteria_m11 <- criteriaf(m7, m10, list(m11.1, m11.2, m11.3, m11.4, m11.5, m11.6, m11.7))
criteria_m11

# m11.6 greatly improves the plots for linearity and homoscedasticity assumptions while meeting the model selection criteria mallows cp and AIC
m11 <- m11.6
 

$$M_0, M_7, M_{12}$$
  
  ## m12: Interaction Terms
  
    
# m12: Interaction Terms
m12.1 <- lm(Time_Mins ~ SinceSunrise_Mins * Face + Humidity + Light + Wind + Inside + I(Inside^2) + I(Inside^3) + Outside, data=df)
m12.2 <- lm(Time_Mins ~ SinceSunrise_Mins + Face * Humidity + Light + Wind + Inside + I(Inside^2) + I(Inside^3) + Outside, data=df)
m12.3 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity * Light + Wind + Inside + I(Inside^2) + I(Inside^3) + Outside, data=df)
m12.4 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + Light * Wind + Inside + I(Inside^2) + I(Inside^3) + Outside, data=df)
m12.5 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + Light + Wind * Inside + I(Inside^2) + I(Inside^3) + Outside, data=df)
m12.6 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + Light + Wind + Inside + I(Inside^2) + I(Inside^3) * Outside, data=df)

plotsf(m11, list(m12.1, m12.2, m12.3, m12.4, m12.5, m12.6))

pvals_m12 <- diagsf(m11, list(m12.1, m12.2, m12.3, m12.4, m12.5, m12.6))
pvals_m12

criteria_m12 <- criteriaf(m10, m11, list(m12.1, m12.2, m12.3, m12.4, m12.5, m12.6))
criteria_m12

# m12.4 appears to improve the plots for linearity and homoscedasticity assumptions while meeting the model selection criteria adjusted R^2, p-value, mallows cp, AIC
m12 <- m12.4
  
# m13: Interaction Terms
m13.1 <- lm(Time_Mins ~ SinceSunrise_Mins * Face + Humidity + Light * Wind + Inside + I(Inside^2) + I(Inside^3) + Outside, data=df)
m13.2 <- lm(Time_Mins ~ SinceSunrise_Mins + Face * Humidity + Light * Wind + Inside + I(Inside^2) + I(Inside^3) + Outside, data=df)
m13.3 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity * Light * Wind + Inside + I(Inside^2) + I(Inside^3) + Outside, data=df)
m13.4 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + Light * Wind * Inside + I(Inside^2) + I(Inside^3) + Outside, data=df)
m13.5 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + Light * Wind + Inside + I(Inside^2) + I(Inside^3) * Outside, data=df)

plotsf(m12, list(m13.1, m13.2, m13.3, m13.4, m13.5))

pvals_m13 <- diagsf(m12, list(m13.1, m13.2, m13.3, m13.4, m13.5))
pvals_m13

criteria_m13 <- criteriaf(m11, m12, list(m13.1, m13.2, m13.3, m13.4, m13.5))
criteria_m13
# All candidate models fail the model selection criteria
 
# Final Model
mfinal <- m12

plotsf(m7, list(m11))

pvals_fin <- diagsf(m7, list(m11))
pvals_fin

criteria_fin <- criteriaf(m6, m7, list(m11))
criteria_fin

# Multicollinearity, Leverage, Influence
# Multicollinearity
v <- car::vif(m12)
vif_tbl <- tibble::tibble(
  term = names(v),
  vif  = as.numeric(v)
)
knitr::kable(vif_tbl, digits = 3, caption = "Variance Inflation Factors (VIF)")
 

## Leverage, Influence
n <- nrow(model.frame(mfinal))
p <- length(coef(mfinal)) - 1  # predictors (excluding intercept)

lev_cut <- 2 * (p + 1) / n
cook_cut <- 4 / n
out_cut  <- 2

diag_mfinal <- broom::augment(mfinal) %>%
  mutate(
    row_id = row_number(),
    abs_std_resid = abs(.std.resid)
  )

p_infl <- ggplot(diag_mfinal, aes(x = .hat, y = .std.resid)) +
  geom_hline(yintercept = c(-out_cut, 0, out_cut),
             linetype = c(2, 1, 2),
             color = c("firebrick", "gray40", "firebrick")) +
  geom_vline(xintercept = lev_cut, linetype = 2, color = "purple") +
  geom_point(aes(size = .cooksd), alpha = 0.7) +
  ggrepel::geom_text_repel(
    data = diag_mfinal %>%
      filter(.cooksd > cook_cut | .hat > lev_cut | abs(.std.resid) > out_cut),
    aes(label = row_id),
    size = 3,
    max.overlaps = 30
  ) +
  scale_size_continuous(range = c(2, 9)) +
  labs(
    title = "Influence / Leverage Plot",
    subtitle = "Labeled points exceed Cook’s D, leverage, or |std resid| thresholds",
    x = "Leverage (hat values)",
    y = "Standardized residuals",
    size = "Cook's D"
  )

p_infl
 
## mr0: Removing points of concern
dfr <- df[-c(30, 37, 38, 39, 54, 55, 74, 82, 84, 100, 101, 127, 141, 143, 146, 147),]

mr0 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + Light + Wind + Inside + Outside, data=dfr)

plotsf(mfinal, list(mr0))

pvals_mr <- diagsf(mfinal, list(mr0))
pvals_mr

criteria_mr <- criteriaf(origm=mr0)
criteria_mr
# Worth exploring due to the improvement in normality plot
 

## mr1: Response Transformations
mr1.1 <- lm(log(Time_Mins) ~ SinceSunrise_Mins + Face + Humidity + Light + Wind + Inside + Outside, data=dfr)
mr1.2 <- lm(sqrt(Time_Mins) ~ SinceSunrise_Mins + Face + Humidity + Light + Wind + Inside + Outside, data=dfr)
mr1.3 <- lm(1/(Time_Mins) ~ SinceSunrise_Mins + Face + Humidity + Light + Wind + Inside + Outside, data=dfr)

plotsf(mr0, list(mr1.1, mr1.2, mr1.3))

pvals_mr1 <- diagsf(mr0, list(mr1.1, mr1.2, mr1.3))
pvals_mr1

criteria_mr1 <- criteriaf(NULL, mr0, list(mr1.1, mr1.2, mr1.3))
criteria_mr1
# Transforming Response Y did not improve the linearity assumption.
 

## mr2: Polynomial Terms
# mr2: Adding one polynomial term
mr2.1 <- lm(Time_Mins ~ SinceSunrise_Mins + I(SinceSunrise_Mins^2) + Face + Humidity + Light + Wind + Inside + Outside, data=dfr)
mr2.2 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + I(Face^2) + Humidity + Light + Wind + Inside + Outside, data=dfr)
mr2.3 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + I(Humidity^2) + Light + Wind + Inside + Outside, data=dfr)
mr2.4 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + Light + I(Light^2) + Wind + Inside + Outside, data=dfr)
mr2.5 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + Light + Wind + I(Wind^2) + Inside + Outside, data=dfr)
mr2.6 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + Light + Wind + Inside + I(Inside^2) + Outside, data=dfr)
mr2.7 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + Light + Wind + Inside + Outside + I(Outside^2), data=dfr)

plotsf(mr0, list(mr2.1, mr2.2, mr2.3, mr2.4, mr2.5, mr2.6, mr2.7))

pvals_mr2 <- diagsf(mr0, list(mr2.1, mr2.2, mr2.3, mr2.4, mr2.5, mr2.6, mr2.7))
pvals_mr2

criteria_mr2 <- criteriaf(NULL, mr0, list(mr2.1, mr2.2, mr2.3, mr2.4, mr2.5, mr2.6, mr2.7))
criteria_mr2

# mr2.4 didn't seem to improve linearity by much, but it greatly improved homoscedasticity, normality, and independence while meeting the model selection criterias for adjusted R^2, pvalue, AIC, and BIC.
mr2 <- mr2.4
 
# mr3: Adding two polynomial terms
mr3.1 <- lm(Time_Mins ~ SinceSunrise_Mins + I(SinceSunrise_Mins^2) + Face + Humidity + Light + I(Light^2) + Wind + Inside + Outside, data=dfr)
mr3.2 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + I(Face^2) + Humidity + Light + I(Light^2) + Wind + Inside + Outside, data=dfr)
mr3.3 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + I(Humidity^2) + Light + I(Light^2) + Wind + Inside + Outside, data=dfr)
mr3.4 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + Light + I(Light^2) + I(Light^3) + Wind + Inside + Outside, data=dfr)
mr3.5 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + Light + I(Light^2) + Wind + I(Wind^2) + Inside + Outside, data=dfr)
mr3.6 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + Light + I(Light^2) + Wind + Inside + I(Inside^2) + Outside, data=dfr)
mr3.7 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + Light + I(Light^2) + Wind + Inside + Outside + I(Outside^2), data=dfr)

plotsf(mr2, list(mr3.1, mr3.2, mr3.3, mr3.4, mr3.5, mr3.6, mr3.7))

pvals_mr3 <- diagsf(mr2, list(mr3.1, mr3.2, mr3.3, mr3.4, mr3.5, mr3.6, mr3.7))
pvals_mr3

criteria_mr3 <- criteriaf(mr0, mr2, list(mr3.1, mr3.2, mr3.3, mr3.4, mr3.5, mr3.6, mr3.7))
criteria_mr3

# Adding another polynomial term does not seem to improve the plots and selection criteria.
 
# mr4: Adding one interaction term
mr4.1 <- lm(Time_Mins ~ SinceSunrise_Mins * Face + Humidity + Light + I(Light^2) + Wind + Inside + Outside, data=dfr)
mr4.2 <- lm(Time_Mins ~ SinceSunrise_Mins + Face * Humidity + Light + I(Light^2) + Wind + Inside + Outside, data=dfr)
mr4.3 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity * Light + I(Light^2) + Wind + Inside + Outside, data=dfr)
mr4.4 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + Light + I(Light^2) * Wind + Inside + Outside, data=dfr)
mr4.5 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + Light + I(Light^2) + Wind * Inside + Outside, data=dfr)
mr4.6 <- lm(Time_Mins ~ SinceSunrise_Mins + Face + Humidity + Light + I(Light^2) + Wind + Inside * Outside, data=dfr)

plotsf(mr2, list(mr4.1, mr4.2, mr4.3, mr4.4, mr4.5, mr4.6))

pvals_mr4 <- diagsf(mr2, list(mr4.1, mr4.2, mr4.3, mr4.4, mr4.5, mr4.6))
pvals_mr4

criteria_mr4 <- criteriaf(mr0, mr2, list(mr4.1, mr4.2, mr4.3, mr4.4, mr4.5, mr4.6))
criteria_mr4

# mr4.2 seems to greatly improve linearity, homoscedasticity, and maintain normality while meeting the model selection criteria
mr4 <- mr4.2
 
# mr5: Adding two interaction terms
mr5.1 <- lm(Time_Mins ~ SinceSunrise_Mins * Face * Humidity + Light + I(Light^2) + Wind + Inside + Outside, data=dfr)
mr5.2 <- lm(Time_Mins ~ SinceSunrise_Mins + Face * Humidity * Light + I(Light^2) + Wind + Inside + Outside, data=dfr)
mr5.3 <- lm(Time_Mins ~ SinceSunrise_Mins + Face * Humidity + Light + I(Light^2) * Wind + Inside + Outside, data=dfr)
mr5.4 <- lm(Time_Mins ~ SinceSunrise_Mins + Face * Humidity + Light + I(Light^2) + Wind * Inside + Outside, data=dfr)
mr5.5 <- lm(Time_Mins ~ SinceSunrise_Mins + Face * Humidity + Light + I(Light^2) + Wind + Inside * Outside, data=dfr)

plotsf(mr4, list(mr5.1, mr5.2, mr5.3, mr5.4, mr5.5))

pvals_mr5 <- diagsf(mr4, list(mr5.1, mr5.2, mr5.3, mr5.4, mr5.5))
pvals_mr5

criteria_mr5 <- criteriaf(mr2, mr4, list(mr5.1, mr5.2, mr5.3, mr5.4, mr5.5))
criteria_mr5

# mr5.3 seems to greatly improve linearity, homoscedasticity, and maintain normality while meeting the model selection criteria
mr5 <- mr5.3
 

  
# mr5: Adding three interaction terms
mr6.1 <- lm(Time_Mins ~ SinceSunrise_Mins * Face * Humidity + Light + I(Light^2) * Wind + Inside + Outside, data=dfr)
mr6.2 <- lm(Time_Mins ~ SinceSunrise_Mins + Face * Humidity * Light + I(Light^2) * Wind + Inside + Outside, data=dfr)
mr6.3 <- lm(Time_Mins ~ SinceSunrise_Mins + Face * Humidity + Light + I(Light^2) * Wind * Inside + Outside, data=dfr)
mr6.4 <- lm(Time_Mins ~ SinceSunrise_Mins + Face * Humidity + Light + I(Light^2) * Wind + Inside * Outside, data=dfr)

plotsf(mr5, list(mr6.1, mr6.2, mr6.3, mr6.4))

pvals_mr6 <- diagsf(mr5, list(mr6.1, mr6.2, mr6.3, mr6.4))
pvals_mr6

criteria_mr6 <- criteriaf(mr4, mr5, list(mr6.1, mr6.2, mr6.3, mr6.4))
criteria_mr6

# Adding a third interaction term did not seem to improve the assumptions while meeting the selection criteria
 
## Compare with final model from not removing points of concern

mrfinal <- mr5

plotsf(mfinal, list(mr5))

pvals_fin <- diagsf(mfinal, list(mrfinal))
pvals_fin

# Final model appears to have better graphical diagnostic plots except for the normality plot. Normality doesn't matter as much because of the Central Limit Theorem able to suggest normality for large samples over 30.

# Chose mfinal as final model
summary(m12)

# 4. Model Comparison
  
mcomp <- data.frame(
  Names=c("Adjusted R^2", "Partial F-test p-value", "AIC"),
  M0=c(summary(m0)$adj.r.squared, anova(m0,m0)$"Pr(>F)"[2], AIC(m0)),
  M1=c(summary(m1)$adj.r.squared, anova(m0,m1)$"Pr(>F)"[2], AIC(m1)),
  M2=c(summary(m2)$adj.r.squared, anova(m1,m2)$"Pr(>F)"[2], AIC(m2)),
  M3=c(summary(m3)$adj.r.squared, anova(m2,m3)$"Pr(>F)"[2], AIC(m3)),
  M4=c(summary(m4)$adj.r.squared, anova(m3,m4)$"Pr(>F)"[2], AIC(m4)),
  M5=c(summary(m5)$adj.r.squared, anova(m4,m5)$"Pr(>F)"[2], AIC(m5)),
  M6=c(summary(m6)$adj.r.squared, anova(m5,m6)$"Pr(>F)"[2], AIC(m6)),
  M7=c(summary(m7)$adj.r.squared, anova(m6,m7)$"Pr(>F)"[2], AIC(m7)),
  M8=c(summary(m8)$adj.r.squared, anova(m7,m8)$"Pr(>F)"[2], AIC(m8)),
  M10=c(summary(m10)$adj.r.squared, anova(m7,m10)$"Pr(>F)"[2], AIC(m10)),
  M11=c(summary(m11)$adj.r.squared, anova(m10,m11)$"Pr(>F)"[2], AIC(m11)),
  M12=c(summary(m12)$adj.r.squared, anova(m11,m12)$"Pr(>F)"[2], AIC(m12)),
  M131=c(summary(m13.1)$adj.r.squared, anova(m12,m13.1)$"Pr(>F)"[2], AIC(m13.1)),
  M132=c(summary(m13.2)$adj.r.squared, anova(m12,m13.2)$"Pr(>F)"[2], AIC(m13.2)),
  M133=c(summary(m13.3)$adj.r.squared, anova(m12,m13.3)$"Pr(>F)"[2], AIC(m13.3)),
  M134=c(summary(m13.4)$adj.r.squared, anova(m12,m13.4)$"Pr(>F)"[2], AIC(m13.4)),
  M135=c(summary(m13.5)$adj.r.squared, anova(m12,m13.5)$"Pr(>F)"[2], AIC(m13.5))
)
mcompr <- data.frame(t(mcomp[-1]))
colnames(mcompr) <- c("Adjusted R^2", "Partial F-test p-value", "AIC")

knitr::kable(mcompr, digits=2, align="c", caption="Model Comparison", booktabs=T) %>%
  kableExtra::row_spec(1, hline_after=T) %>%
  kableExtra::row_spec(9, hline_after=T) %>%
  kableExtra::row_spec(11, hline_after=T) %>%
  column_spec(2:3, width = "2.1cm")
 

# Prediction Interval
# Research question
newdat = data.frame(
  SinceSunrise_Mins = 180,
  Face = 36,
  Humidity = 78,
  Light = 25000,
  Wind = 3.05556,
  Inside = 34,
  Outside = 13
)

# Prediction CI
predict(m12, newdat, interval="predict")
 

# Diagnostic Plots
 {r, fig.height = 4, fig.width = 4}
plotsf(m7)
plotsf(m12)
 
# Estimation and Interpretation
  
summ12 <- summary(m12)
summ12

sumtable <- data.frame(summary(m12)$"coefficients")
sumtablee <- data.frame(Covariates = sumtable[0], 
                        Estimate = sumtable$"Estimate", 
                        Std.Error = sumtable$"Std..Error", 
                        P.value = sumtable$"Pr...t..")
knitr::kable(sumtablee)
 