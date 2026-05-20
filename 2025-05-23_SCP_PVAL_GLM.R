library(readxl)
library(lme4)
library(car)
library(MASS)
library(nlme)
library(DescTools)
library(emmeans)

setwd("/Users/bussiman/Documents/JEFERSON/")

feces <- data.frame(read_xlsx("Data_Feces2025.xlsx",sheet = 2))
   data.frame(names(feces)) # 17

rumen <- data.frame(read_xlsx("Data_Rumen2025.xlsx",sheet = 2))
   data.frame(names(rumen)) # 17

x <- NULL
for (i in 17:ncol(feces)) {
    callr <- nrow(feces[feces[,i] != 0,])/nrow(feces)
    if (callr < 0.75) {
        x <- c(x,i)
    }
}
feces <- feces[,-x]

x <- NULL
for (i in 17:ncol(rumen)) {
    callr <- nrow(rumen[rumen[,i] != 0,])/nrow(rumen)
    if (callr < 0.75) {
        x <- c(x,i)
    }
}
rumen <- rumen[,-x]

pval1 <- NULL
for (i in 16:ncol(feces)) {
    pval1 <- c(pval1,
              as.numeric(
                  kruskal.test(feces[,i] ~ feces[,8])[3]))
}
pval1 <- cbind(pval1,p.adjust(pval1,"fdr"))

pval2 <- NULL
for (i in 16:ncol(feces)) {
    pval2 <- c(pval2,
              anova(lm(feces[,i] ~ feces[,8]))[1,5])
}
pval2 <- cbind(pval2,p.adjust(pval2,"fdr"))

plot(pval1[,2],pval2[,2],pch = 20,
     xlab = "ANOVA",
     ylab = "Kruskal wallis",
     xlim = range(0,1),
     ylim = range(0,1))
abline(a = 0,b = 1)

pval1 <- NULL
for (i in 16:ncol(rumen)) {
    pval1 <- c(pval1,
               as.numeric(
                   kruskal.test(rumen[,i] ~ rumen[,7])[3]))
}
pval1 <- cbind(pval1,p.adjust(pval1,"fdr"))

pval2 <- NULL
for (i in 16:ncol(rumen)) {
    pval2 <- c(pval2,
               anova(lm(rumen[,i] ~ rumen[,7]))[1,5])
}
pval2 <- cbind(pval2,p.adjust(pval2,"fdr"))

plot(pval1[,1],pval2[,1],pch = 20,
     xlab = "ANOVA",
     ylab = "Kruskal wallis",
     xlim = range(0,1),
     ylim = range(0,1))
abline(a = 0,b = 1)

feces <- data.frame(read_xlsx("Data_Feces2025.xlsx",sheet = 1))
rumen <- data.frame(read_xlsx("Data_Rumen2025.xlsx",sheet = 1))

data <- rbind(feces,rumen)
head(data)

m <- lm(ASVs ~ SampType + RFIClass + SampType * RFIClass,
         data = data)
res <- rstudent(m)
LeveneTest(res,group = data$SampType)
LeveneTest(res,group = data$RFIClass)
shapiro.test(res)

m <- glm(ASVs ~ SampType + RFIClass + SampType * RFIClass,
        data = data,family = "poisson")
res <- rstudent(m)
anova(m,"Chisq")
contrast(emmeans(m,"SampType"),"pairwise",adjust = "tukey")
contrast(emmeans(m,"RFIClass"),"pairwise",adjust = "tukey")
# Sample Type within RFI Class
cld(emmeans(m, ~ SampType | RFIClass),Letters = letters)
# RFI Class withing Sample Type
cld(emmeans(m, ~ RFIClass | SampType),Letters = letters)