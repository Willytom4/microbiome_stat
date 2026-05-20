# Setting the word directory
setwd("/Users/bussiman/Documents/JEFERSON/2026")

# Loading packages
library(readxl)
library(lme4qtl)

########################################################################
#                 Functions to handle the calculations                 #
########################################################################
clean_f <- function(x,p) {
    X <- matrix(0,nrow(x),ncol(x))
    X[x != 0] <- 1
    remove_col <- which(colSums(X)/nrow(X) < p)
    x <- x[,-remove_col]
    return(x)
}

get_cov <- function(x){
    k <- ncol(x)
    x <- as.matrix(x)
    y <- t((t(x) - colMeans(x))/apply(x,2,sd))/sqrt(k)
    M <- tcrossprod(y)
    M <- M + diag(0.0001,nrow(M),ncol(M))
    return(M)
}

get_q <- function(x){
    k <- ncol(x)
    x <- as.matrix(x)
    y <- t((t(x) - colMeans(x))/apply(x,2,sd))
    colnames(y) <- names(fam)
    rownames(y) <- feces$SampleID
    return(y)
}
mme <- function(X,Z,M,Y,varu,vare) {
    XX <- crossprod(X)
    XZ <- crossprod(X,Z)
    ZX <- crossprod(Z,X)
    ZZ <- crossprod(Z) + ((vare/varu) * solve(M))
    XY <- crossprod(X,Y)
    ZY <- crossprod(Z,Y)
    C <- rbind(cbind(XX,XZ),cbind(ZX,ZZ))
    row.names(C) <- colnames(C) <- c(row.names(XX),row.names(ZZ))
    r <- rbind(XY,ZY)
    s <- solve(C,r)
    return(list("LHS" = C,"RHS" = r,"SOL" = s))
}

########################################################################
#                  Obtaining the effect of each family                 #
########################################################################

# Importing the dataset
feces <- read.table("Original_Family-level-Data_Feces.csv",
                    h = T,sep = ",")
dim(feces) # 86 rows x 196 cols

# Cleaning for a minimum prevalence of 5%
fam <- clean_f(feces[,17:ncol(feces)],0.05)
dim(fam)

# Creating the Microbiome similarity matrix
M <- get_cov(fam)
row.names(M) <- colnames(M) <- feces$Family
Mi <- solve(M)

# PCA of the Microbiome information
eig <- eigen(M)
(eig$values/sum(eig$values) * 100)[1:2] # Var explained

plot_pca <- data.frame(PC1 = eig$vectors[,1] * sqrt(eig$values[1]),
                       PC2 = eig$vectors[,2] * sqrt(eig$values[2]),
                       RFIClass = as.factor(feces$RFIClass))
head(plot_pca)

par(family = "serif")
plot(plot_pca$PC1,plot_pca$PC2,pch = 20,col = plot_pca$RFIClass,
     xlim = range(-1,1),ylim = range(-1,1),
     xlab = "PC1 (28.21%)",ylab = "PC2 (5.95%)")
abline(v = 0,lty = "dashed")
abline(h = 0,lty = "dashed")
#sum(eig$values)^2/sum(eig$values^2) # 10.42044

# Fitting the model for RFI
m <- relmatLmer(RFI ~ RumenpH + DMI + (1|Family),feces,
                relmat = list(Family = M))

# Obtaining the Family effect
X <- as.matrix(model.matrix(m))
Z <- diag(1,nrow(fam),nrow(fam))
Y <- feces$RFI
res <- mme(X,Z,M,Y,0.7812,1.0148)
m <- t(t(res$SOL[4:nrow(res$SOL),1]))
Ci <- solve(res$LHS)
Q <- get_q(fam)

eff <- (t(Q) %*% Mi %*% m)/ncol(fam)
var <- diag((t(Q) %*% Mi %*% ((M * 0.8982) - Ci[4:nrow(Ci),4:ncol(Ci)]) %*% Mi %*% Q)/(ncol(fam)*ncol(fam)))
pval <- 2 * (1 - pnorm(abs(eff)/sqrt(var)))

plot_dat <- data.frame(EFF = eff,Pval = -log10(pval))

par(family = "serif")
barplot(plot_dat$EFF,ylim = range(-0.1,0.1),
        ylab = "Units of RFI",xlab = "Family")
barplot(plot_dat$Pval,ylim = range(0,3),
        ylab = "P-value (-log10)",xlab = "Family")
abline(h = -log10(0.05/10.42044),lty = "dashed")