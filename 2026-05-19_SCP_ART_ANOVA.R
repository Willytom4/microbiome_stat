dat <- data.frame(A = c(rep(1,4),rep(2,4)),
                  B = c(rep(c(1,2),each = 2)),
                  Y = c(10,12,20,22,30,34,50,54))
dat$A <- as.factor(dat$A)
dat$B <- as.factor(dat$B)

dat

mu  <- mean(dat$Y)
mA1 <- mean(dat$Y[dat$A == 1])
mA2 <- mean(dat$Y[dat$A == 2])
mB1 <- mean(dat$Y[dat$B == 1])
mB2 <- mean(dat$Y[dat$B == 2])
mA1B1 <- mean(dat$Y[dat$A == 1 & dat$B == 1])
mA1B2 <- mean(dat$Y[dat$A == 1 & dat$B == 2])
mA2B1 <- mean(dat$Y[dat$A == 2 & dat$B == 1])
mA2B2 <- mean(dat$Y[dat$A == 2 & dat$B == 2])

dat$Ya <- c(
    dat$Y[1] - mA1B1 + mA1,
    dat$Y[2] - mA1B1 + mA1,
    dat$Y[3] - mA1B2 + mA1,
    dat$Y[4] - mA1B2 + mA1,
    dat$Y[5] - mA2B1 + mA2,
    dat$Y[6] - mA2B1 + mA2,
    dat$Y[7] - mA2B2 + mA2,
    dat$Y[8] - mA2B2 + mA2)

dat$Yb <- c(
    dat$Y[1] - mA1B1 + mB1,
    dat$Y[2] - mA1B1 + mB1,
    dat$Y[3] - mA1B2 + mB2,
    dat$Y[4] - mA1B2 + mB2,
    dat$Y[5] - mA2B1 + mB1,
    dat$Y[6] - mA2B1 + mB1,
    dat$Y[7] - mA2B2 + mB2,
    dat$Y[8] - mA2B2 + mB2)

dat$Yab <- c(
    dat$Y[1] - mA1 - mB1 + mu,
    dat$Y[2] - mA1 - mB1 + mu,
    dat$Y[3] - mA1 - mB2 + mu,
    dat$Y[4] - mA1 - mB2 + mu,
    dat$Y[5] - mA2 - mB1 + mu,
    dat$Y[6] - mA2 - mB1 + mu,
    dat$Y[7] - mA2 - mB2 + mu,
    dat$Y[8] - mA2 - mB2 + mu)

dat$Ra  <- rank(dat$Ya,ties.method = "average")
dat$Rb  <- rank(dat$Yb,ties.method = "average")
dat$Rab <- rank(dat$Yab,ties.method = "average")

m1 <- lm(Ra ~ A + B + A*B,data = dat)
anova(m1)
m2 <- lm(Rb ~ A + B + A*B,data = dat)
anova(m2)
m3 <- lm(Rab ~ A + B + A*B,data = dat)
anova(m3)

library(ARTool)
m <- art(Y ~ A + B + A*B,data = dat)
anova(m)
anova(m,all.rows = T)