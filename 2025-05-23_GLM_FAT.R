########################################################################
#                         Milk Fat (kg/day)                            #
########################################################################
require(hnp)

fat <- c(0.31,0.39,0.50,0.58,0.59,0.64,0.68,0.66,0.67,0.70,0.72,0.68,
         0.65,0.64,0.57,0.48,0.46,0.45,0.31,0.33,0.36,0.30,0.26,0.34,
         0.29,0.31,0.29,0.20,0.15,0.18,0.11,0.07,0.06,0.01,0.01)
week <- 1:35

## Linear model for fat
m0 <- lm(fat ~ week + log(week))
summary(m0)
anova(m0)

plot(week,fat,xlab = "Week",ylim=c(0,.9),type = "n",
     ylab = "Fat (kg/dia)")
x.grid <- seq(1,35,length = 100)
lines(x.grid,predict(m0,data.frame(week = x.grid)))
points(week,fat,pch = 21,bg = "lightgray",cex = .85)

hnp(m0,pch = 16,xlab = "Theoretical Quantiles",half = F,
    ylab = "Studentized Residuals",resid.type = "student")

## Linear model for log(fat)
lfat <- log(fat)
m1 <- lm(lfat ~ week + log(week))
summary(m1)
anova(m1)

plot(week,fat,xlab = "Week",ylim=c(0,.9),type = "n",
     ylab = "Fat (kg/dia)")
x.grid <- seq(1,35,length = 100)
lines(x.grid,exp(predict(m1,data.frame(week = x.grid))))
points(week,fat,pch = 21,bg = "lightgray",cex = .85)

hnp(m1,pch = 16,xlab = "Theoretical Quantiles",half = F,
    ylab = "Studentized Residuals",resid.type = "student")

## Generalized Linear Model, dist = Normal, link = log
m2 <- glm(fat ~ week + log(week),
            family = gaussian(link = "log"))
summary(m2)
anova(m2, test = "F")

plot(week,fat,xlab = "Week",ylim=c(0,.9),type = "n",
     ylab = "Fat (kg/dia)")
x.grid <- seq(1,35,length = 100)
lines(x.grid,exp(predict(m2,data.frame(week = x.grid))))
points(week,fat,pch = 21,bg = "lightgray",cex = .85)

## Residual Diagnostics
dfun <- function(obj) rstudent(obj)
sfun <- function(n,obj) {
    dp <- sqrt(summary(obj)$deviance/summary(obj)$df.residual)
    rnorm(n,obj$fit,dp)
}
ffun <- function(y.) glm(y. ~ week + log(week),
                         family = gaussian(link = "log"),
                         start = coef(m2))
hnp(m2,newclass = T,diagfun = dfun,simfun = sfun,fitfun = ffun,
    pch = 16, xlab = "Theoretical Quantiles",half = F,
    ylab = "Studentized Residuals")

hnp(m2,newclass = T,diagfun = dfun,simfun = sfun,fitfun = ffun,
    pch = 16,xlab = "Theoretical Quantiles",half = T,print = T,
    ylab = "Studentized Residuals")

x.grid <- seq(1,35,length = 100)
pr.m0 <- predict(m0,data.frame(week = x.grid))
pr.m1 <- exp(predict(m1,data.frame(week = x.grid)))
pr.m2 <- predict(m2,data.frame(week = x.grid),type = "response")

par(family = "serif")
plot(week,fat,xlab = "Week",ylim = c(0,.9),type = "n",
     ylab = "Fat (kg/dia)")
lines(x.grid,pr.m0,lwd = 2,lty = 2)
lines(x.grid,pr.m1,lwd = 2,lty = 3)
lines(x.grid,pr.m2,lwd = 2)
points(week,fat, pch = 21, bg = "lightgray",cex = .85)
legend("topright",
       c("No transformation","Log transformation","Link Function"), 
       col = 1,lty = c(2,3,1),inset = 0.01,bty = "n",lwd = 2)

par(mfrow = c(1,3),cex.lab = 1.4,cex.axis = 1.2,cex.main = 1.4)
hnp(m0,pch = 16,xlab = "Theoretical Quantiles",half = F,
    ylab = "Studentized Residuals",resid.type = "student",main = "(a)")
hnp(m1,pch = 16,xlab = "Theoretical Quantiles",half = F,
    ylab = "Studentized Residuals",resid.type = "student",main = "(b)")
hnp(m2,newclass = T,diagfun = dfun,simfun = sfun,fitfun = ffun,
    pch = 16,xlab = "Theoretical Quantiles",half = F,
    ylab = "Studentized Residuals",main = "(c)")