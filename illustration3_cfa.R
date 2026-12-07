###################
# PISA 2018: THESE ARE THE ITEMS
###################
# ST160Q01IA I read only if I have to.
# ST160Q02IA Reading is one of my favourite hobbies.
# ST160Q03IA I like talking about books with other people.
# ST160Q04IA For me, reading is a waste of time.
# ST160Q05IA I read only to get information that I need.
# -> officially "enjoy reading" scale.
# so recode: 1, 4, 5

###############################################################
# HERE we start with the analyses
###############################################################
# setwd("C:/holger/uni tuebingen/lehre/ws2026/psychometrics/example/")
setwd("/home/hannes/nc/qds/ps01-psychometrics")
dat.sub3 <- readRDS("testdat.RDS")
head(dat.sub3)
dim(dat.sub3)

y1nom <- paste0("ST160Q0",1:5,"IA")

# for now we just use the item information, not the covariates
dat1 <- dat.sub3[,y1nom]

###############################################################
###############################################################
# recode the inverted items
range(dat1[,y1nom])
dat1[,y1nom[-c(2,3)]] <- 5-dat1[,y1nom[-c(2,3)]]


###############################################################
###############################################################
library(lavaan)
library(semPlot)

# simplify the names of the variables for easier coding
colnames(dat1) <- paste0("y",1:5)

# one factor model
model1 <- '
f1 =~ y1 + y2 + y3 + y4 + y5 
'

# two factor model based on oblique results
#                PA1     PA2
# ST160Q01IA  0.3948  0.4812
# ST160Q02IA  0.9315 -0.0110
# ST160Q03IA  0.6918  0.0352
# ST160Q04IA -0.0451  0.9444
# ST160Q05IA  0.3294  0.5134
# NOTE: You should not do that with real data
# taking the efa results and rerun them with a cfa
# on the same data set is scientifically unsound.
# this is only a demonstration.

model2 <- '
f1 =~ y2 + y3 
f2 =~ y1 + y4 + y5
'
# we omit all cross loadings

###############################################################
###############################################################
# run models 1 and 2
cfa1 <- cfa(model1,dat1,std.lv=T,estimator="MLR")
cfa2 <- cfa(model2,dat1,std.lv=T,estimator="MLR")

###############################################################
###############################################################
semPaths(cfa1)
semPaths(cfa2)
# plot with different options
# semPaths(cfa1, "std")

###############################################################
###############################################################
# output: focus first on model fit
summary(cfa1,standardized=T,fit=T) # model fit is not very good.
summary(cfa2,standardized=T,fit=T) # model fit good except for RMSEA

###############################################################
###############################################################
# model comparison
anova(cfa1,cfa2)
# the two factor model fits the data significantly better.
# constraining the factor correlation to 1 (check: why are they nested) is
# producing significantly worse fit.
# AIC and BIC agree with this decision.

###############################################################
###############################################################
# modification indices: indicate if additional parameters should be freed
# NOTE: use with caution, find item-related reasons in addition to the pure numbers
# NOTE: avoid repeated use of MI's to adapt model structure.
mi2 <- modindices(cfa2)
# plot only sign. exp. changes (i.e. values above 3.84)
mi2[mi2$mi>3.84,]
# largest is y1~~y2 and y1~~y5 (ignore cross-loading suggestions)

# ST160Q01IA I read only if I have to.
# ST160Q02IA Reading is one of my favourite hobbies.
# ST160Q03IA I like talking about books with other people.
# ST160Q04IA For me, reading is a waste of time.
# ST160Q05IA I read only to get information that I need.
# nothing stands out to me in the wording. ("read" is also in y4)

###############################################################
###############################################################
summary(cfa2,standardized=T,fit=T)

#                   Estimate  Std.Err  z-value  P(>|z|)   Std.lv  Std.all
# Latent Variables:
#   Estimate  Std.Err  z-value  P(>|z|)   Std.lv  Std.all
# f1 =~                                                                 
#   y2                0.950    0.056   17.065    0.000    0.950    0.916
#   y3                0.733    0.062   11.779    0.000    0.733    0.724
# f2 =~                                                                 
#   y1                0.962    0.058   16.441    0.000    0.962    0.852
#   y4                0.889    0.051   17.351    0.000    0.889    0.817
#   y5                0.852    0.055   15.611    0.000    0.852    0.799
# 
# Covariances:
#   Estimate  Std.Err  z-value  P(>|z|)   Std.lv  Std.all
# f1 ~~                                                                 
#   f2                0.873    0.054   16.052    0.000    0.873    0.873
# high factor loadings (std.all), high factor correlation

# f1: reading as social activity(?)
# ST160Q02IA Reading is one of my favourite hobbies.
# ST160Q03IA I like talking about books with other people.
# f2: like reading
# ST160Q01IA I read only if I have to.
# ST160Q04IA For me, reading is a waste of time.
# ST160Q05IA I read only to get information that I need.


##########################################################
##########################################################
# Appendix: Residual correlation matrix
# standardized version with z-values (Check for > +1.96 or < -1.96)
#cov1 <- round(resid(cfa1,type="standardized")$cov,2)
#cov1
#cov2 <- round(resid(cfa2,type="standardized")$cov,2)
# cov2
# there is some unwanted residual correlation in cov1, e.g., between items 2/4 and 1/3
# solved in cov2 but others show up (1/5)

