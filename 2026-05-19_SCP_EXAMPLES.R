# Removing limit to print results
options(max.print = 999999)

# Loading packages
rpkg <- c("agricolae","lsmeans","DescTools","readxl")
mpkg <- rpkg[!(rpkg %in% installed.packages()[,"Package"])]
if (length(mpkg) > 0) {
    install.packages(mpkg,dependencies = T)
}
for (pkg in rpkg) {
    library(pkg,character.only = T)
}

# Importing data
feces1 <- read_xlsx("Data_Feces2025.xlsx",sheet = 1)
   head(feces1)
   tail(feces1)
   str(feces1,list.len = Inf)
feces2 <- read_xlsx("Data_Feces2025.xlsx",sheet = 2)
   head(feces2)
   tail(feces2)
   str(feces2,list.len = Inf)
rumen1 <- read_xlsx("Data_Rumen2025.xlsx",sheet = 1)
   head(rumen1)
   tail(rumen1)
   str(rumen1,list.len = Inf)
rumen2 <- read_xlsx("Data_Rumen2025.xlsx",sheet = 2)
   head(rumen2)
   tail(rumen2)
   str(rumen2,list.len = Inf)
 
# F test
var.test(feces1$ASVs,rumen1$ASVs)
var.test(feces1$Shannon,rumen1$Shannon)
var.test(feces1$Evenness,rumen1$Evenness)
var.test(feces1$FaithPD,rumen1$FaithPD)
 
# T test
t.test(feces1$ASVs,rumen1$ASVs,alternative = "greater",
       paired = F,var.equal = F)
t.test(feces1$Shannon,rumen1$Shannon,alternative = "greater",
       paired = F,var.equal = T)
t.test(feces1$Evenness,rumen1$Evenness,alternative = "greater",
       paired = F,var.equal = F)
t.test(feces1$FaithPD,rumen1$FaithPD,alternative = "greater",
       paired = F,var.equal = T)

# Paired T test
x <- c(1.1,3.9,3.1,5.3,5.3,3.4,5.0)
y <- c(0.0,1.2,2.1,2.1,3.4,2.2,3.2)
t.test(y,x,paired = T,alternative = "less")

########################################################################
#             Completely Randomized Design - CRD - one-way             #
########################################################################
feces1$RFIClass <- as.factor(feces1$RFIClass)
m1 <- lm(Shannon ~ RFIClass,data = feces1)

# Residual diagnostics
resid <- residuals(m1)
res   <- rstudent(m1)
LeveneTest(resid,group = feces1$RFIClass)
LeveneTest(res  ,group = feces1$RFIClass)
shapiro.test(resid)
shapiro.test(res)

# ANOVA
anova(m1,test = "F") # F test

# Tukey and Duncan
par(mfrow = c(1,2))
par(family = "serif")
plot(   HSD.test(aov(m1),"RFIClass"),main = "Tukey" )
plot(duncan.test(aov(m1),"RFIClass"),main = "Duncan")
HSD.test(   aov(m1),"RFIClass",console = T)
duncan.test(aov(m1),"RFIClass",console = T)

# Contrasts
lsmean <- lsmeans(m1,"RFIClass")
contrasts <- list(LowvsAll  = c( -2, 1, 1),
                  LowvsHigh = c( -1, 0, 1))
contrast(lsmean,contrasts) # T Test
ScheffeTest(aov(m1),contrasts = contrasts) # Scheffe Test

########################################################################
#             Completely Randomized Design - CRD - two-way             #
########################################################################
dat1 <- feces1[,c("SampleID","Shannon","RFIClass")]
   dat1$Origin <- "Feces"
dat2 <- rumen1[,c("SampleID","Shannon","RFIClass")]
   dat2$Origin <- "Rumen"
dat <- rbind(dat1,dat2)   
   dat$RFIClass <- as.factor(dat$RFIClass)
   dat$Origin <- as.factor(dat$Origin)
   str(dat)
   
m2 <- lm(Shannon ~ RFIClass + Origin,data = dat)

# Residual diagnostics
resid <- residuals(m2)
res   <- rstudent(m2)
   # RFIClass
LeveneTest(resid,group = dat$RFIClass)
LeveneTest(res  ,group = dat$RFIClass)
   # Origin
LeveneTest(resid,group = dat$Origin)
LeveneTest(res  ,group = dat$Origin)

shapiro.test(resid)
shapiro.test(res)

# ANOVA
anova(m2,test = "F") # F test

# Tukey and Duncan
par(mfrow = c(1,2))
par(family = "serif")
plot(   HSD.test(aov(m2),"RFIClass"),main = "Tukey" )
plot(duncan.test(aov(m2),"RFIClass"),main = "Duncan")
HSD.test(   aov(m2),"RFIClass",console = T)
duncan.test(aov(m2),"RFIClass",console = T)

# Contrasts
lsmean <- lsmeans(m2,"RFIClass")
contrasts <- list(LowvsAll  = c( -2, 1, 1),
                  LowvsHigh = c( -1, 0, 1))
contrast(lsmean,contrasts) # T Test
ScheffeTest(aov(m1),contrasts = contrasts) # Scheffe Test

########################################################################
#                Randomized Block Design - RBD - two-way               #
########################################################################
dat2 <- data.frame(Block     = as.factor(rep(c(1:3),each = 5)),
                   Treatment = as.factor(rep(c(1:5),3)),
                   Response  = c(83,86,103,116,132,63,69,
                                 79,81,98,55,61,79,79,91))
dat2
m3 <- lm(Response ~ Block + Treatment,data = dat2)

# ANOVA
anova(m3,test = "F")

# Residual diagnostics
resid <- residuals(m3)
res   <- rstudent(m3)
LeveneTest(resid,group = dat2$Treatment)
LeveneTest(res  ,group = dat2$Treatment)
shapiro.test(resid)
shapiro.test(res)

# Tukey e Duncan
par(mfrow = c(1,2))
par(family = "serif")
plot(   HSD.test(aov(m3),"Treatment"),main = "Tukey" )
plot(duncan.test(aov(m3),"Treatment"),main = "Duncan")
HSD.test(   aov(m3),"Treatment",console = T)
duncan.test(aov(m3),"Treatment",console = T)




########################################################################
#                       Latin Square Design - LSD                      #
########################################################################
dat3 <- data.frame(Period = as.factor(rep(1:5,each = 5)),
                   Day = as.factor(rep(1:5,5)),
                   Treatment = as.factor(c("A","E","C","D","B",
                                           "C","B","E","A","D",
                                           "D","C","A","B","E",
                                           "E","D","B","C","A",
                                           "B","A","D","E","C")),
                   Resp = c(40.8,57.3,61.8,38.6,50.6,
                            66.3,46.5,54.8,38.7,30.2,
                            33.4,70.6,53.2,41.7,50.1,
                            60.2,35.6,54.2,64.0,45.3,
                            51.7,48.7,29.8,55.3,65.7))
dat3
m4 <- lm(Resp ~ Period + Day + Treatment,data = dat3)

# Residual diagnostics
resid <- residuals(m4)
res   <- rstudent(m4)
LeveneTest(resid,group = dat3$Treatment)
LeveneTest(res,group = dat3$Treatment)
shapiro.test(resid)
shapiro.test(res)

# ANOVA
anova(m4,test = "F") # F test

# Tukey and Duncan
par(mfrow = c(1,2))
par(family = "serif")
plot(   HSD.test(aov(m4),"Treatment"),main = "Tukey" )
plot(duncan.test(aov(m4),"Treatment"),main = "Duncan")
HSD.test(   aov(m4),"Treatment",console = T)
duncan.test(aov(m4),"Treatment",console = T)

########################################################################
#                         Factorial Experiments                        #
########################################################################
m5 <- lm(Shannon ~ RFIClass + Origin + RFIClass * Origin,data = dat)

# Residual diagnostics
resid <- residuals(m5)
res   <- rstudent(m5)
# RFIClass
LeveneTest(resid,group = dat$RFIClass)
LeveneTest(res  ,group = dat$RFIClass)
# Origin
LeveneTest(resid,group = dat$Origin)
LeveneTest(res  ,group = dat$Origin)

shapiro.test(resid)
shapiro.test(res)

# ANOVA
anova(m5,test = "F") # F test
# Because the interaction was non-significant, we would proceed to 
# investigate which levels of RFIClass are significantly different.

#### ANOTHER EXAMPLE
dat4 <- data.frame(Recipient = as.factor(rep(1:3,each = 8)),
                   Species = as.factor(rep(1:2,4)),
                   Hight = c(26.2,24.8,26.0,24.6,25.0,26.7,25.4,25.2,
                             25.7,19.6,26.3,21.1,25.1,19.0,26.4,18.6,
                             22.8,19.8,19.4,21.4,18.8,22.8,19.2,21.3))
dat4
m6 <- lm(Hight ~ Recipient + Species + Recipient*Species,data = dat4)

# ANOVA
anova(m6,test = "F")

# Species within Recipient
summary(aov(Hight ~ Recipient/Species,data = dat4),
        split = list("Recipient:Species" = list(R1 = 1,R2 = 2,R3 = 3)))

# Recipient within Species
summary(aov(Hight ~ Species/Recipient,data = dat4),
        split = list("Species:Recipient" = list(S1 = 1,S2 = 2)))

# Tukey to classify averages of Recipient(Species)
res_MSq <- sum(resid(m6)^2)/m6$df.res
mindiff <- qtukey(0.95,3,m6$df.res)*sqrt(res_MSq/4)
avgs <- with(dat4,tapply(Hight,list(Recipient,Species),mean))
# E1
m1 <- avgs[,1]
m1d <- outer(m1,m1,"-")
m1d <- m1d[lower.tri(m1d)]
m1n <- outer(names(m1),names(m1),paste,sep = "-")
names(m1d) <- m1n[lower.tri(m1n)]
data.frame(dif = m1d,sig = ifelse(abs(m1d) > mindiff,"*","ns"))
# E2
m2 <- avgs[,2]
m2d <- outer(m2,m2,"-")
m2d <- m2d[lower.tri(m2d)]
m2n <- outer(names(m2),names(m2),paste,sep = "-")
names(m2d) <- m2n[lower.tri(m2n)]
data.frame(dif = m2d,sig = ifelse(abs(m2d) > mindiff,"*","ns"))