# Loading needed packages
library(lme4)
library(qqman)
library(lmerTest)
library(DescTools)
library(agricolae)
library(lsmeans)
# Setting Work directory
setwd("/Users/bussiman/Documents/JEFERSON/")
# Importing data
dados <- read.table("Toucinho.txt",h = T)
  # Scripting good-practices
  head(dados)
  tail(dados)
  dim(dados)
  str(dados)
  # Changing needed columns to factor
  dados$Anim <- as.factor(dados$Anim)
  dados$Trat <- as.factor(dados$Trat)
  dados$Per  <- as.factor(dados$Per )
  str(dados)
# Exploratory visualization
par(mfrow = c(1,2))
par(family = "serif")
boxplot(dados$Pes ~ dados$Trat,xlab = "Treatment",ylab = "Weight")
boxplot( dados$Pes ~ dados$Per,xlab =    "Period",ylab = "Weight")
# Fitting the model
model <- lmer(Pes ~ Trat + Per + Trat*Per + (1|Anim),
              data = dados)
# Getting residuals
dados$resid <- residuals(model)
dados$res   <- rstudent(model)
# Checking homogeneity of ordinary residuals
LeveneTest(dados$resid,group = dados$Trat)
LeveneTest(dados$resid,group = dados$Per)
# Checking homogeneity of studentized residuals
LeveneTest(dados$res,group = dados$Trat)
LeveneTest(dados$res,group = dados$Per)
# Visualizing
par(mfrow = c(2,2))
par(family = "serif")
boxplot(dados$resid ~ dados$Trat,main = "Ordinary Residuals"   ,
        xlab = "Treatment",ylab = "Residuals"                  )
boxplot(  dados$res ~ dados$Trat,main = "Studentized Residuals",
          xlab = "Treatment",ylab = "Residuals"                )
boxplot(dados$resid ~ dados$Per,
        xlab = "Period",ylab = "Residuals"                     )
boxplot(  dados$res ~ dados$Per,
          xlab = "Period",ylab = "Residuals"                   )
# Checking normality assumption
shapiro.test(dados$resid)
shapiro.test(dados$res)
# Some plots
par(mfrow = c(2,2))
par(family = "serif")
plot(density(dados$resid),main = "Ordinary Residuals"   )
plot(  density(dados$res),main = "Studentized Residuals")
qqnorm(dados$resid,pch = 20)
qqline(dados$resid,lty = 2 )
qqnorm(dados$res  ,pch = 20)
qqline(dados$res  ,lty = 2 )
# ANOVA
anova(model)
# Least Squared Means
lsmeans(model,"Trat")
lsmeans(model, "Per")
# Interaction
par(family = "serif")
boxplot(dados$Pes ~ interaction(dados$Trat,dados$Per),
        xlab = "Combined Factor Levels",
        ylab = "Weight")