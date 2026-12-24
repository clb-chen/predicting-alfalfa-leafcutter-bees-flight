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
