# desc_analysis.R
# author: hannes
# date: 2026-11-30 13:11

#setwd("/home/hannes/nc/qds/ps01-psychometrics")
library(rio)
library(likert)
library(tidyverse)

dat_sim <- import("LLM_simulated_dataset_math_anxiety.xlsx")
dat_rea <- import("responses.dat")

complete_names=names(dat_rea)

dat_simf <- dat_sim[,c(1,4:7,10:21)]
dat_reaf <- dat_rea[,c(1,11:26)]

#Save the original names (just in case)
names(dat_reaf) <- names(dat_simf)

item_texts=map_chr(complete_names[15:26],~str_remove_all(.x," \\[|\\]"))

## Real data -----------------------------------------------------------

# Convert item columns to ordered factors
item_cols <- grep("^item", names(dat_reaf), value = TRUE)
#Create vectors with the labels
responses<-c("strongly disagree", "disagree", "slightly disagree","slightly agree", "agree", "strongly agree")

tochange<-list(gender=c("Female","Male","Other","Prefer not to say"),
               highest_degree=c("Highschool","Bachelor","Master","PHD"),
               field_of_study=c("Theology","Law","Medicine","Philosophy","Social and Economic Sciences","Natural Science","Other"),
               math_percentage=c("Less than 10 %","11%–20 %","21%–30%","31%–40%","41%–50%","51%–60%","61%–70%","71%–80%","81%–90%","More than 91%"))
nom=names(tochange)

#Change tu numeric
dat_reaf=dat_reaf |> mutate(across(c("gender":"item12"),~as.numeric(str_sub(.x,3,10))))

#Put all the labels
for (i in nom) {dat_reaf[i]<-factor(dat_reaf[[i]],levels = seq_along(tochange[[i]]),
                                    labels = tochange[[i]])}

dat_reaf[item_cols]<-lapply(dat_reaf[item_cols], factor, levels = 1:6,
                            labels = responses, ordered = TRUE)

#Validity check with original sample
table(dat_reaf$math_percentage,dat_rea$`What percentage of your degree is related to math topics`)

## Simulated data -----------------------------------------------------------

names(dat_simf)
# Convert these columns to regular factors
factor_cols <- c("ID", "gender","highest_degree","field_of_study", "math_percentage")
dat_simf[factor_cols] <- lapply(dat_simf[factor_cols], factor)

# Convert item columns to ordered factors
item_cols <- grep("^item", names(dat_simf), value = TRUE)

labels <- c("strongly disagree", "disagree", "slightly disagree",
            "slightly agree", "agree", "strongly agree")

dat_simf[item_cols] <- lapply(dat_simf[item_cols], factor, levels = 1:6,
                              labels = labels, ordered = TRUE)


## Descriptives -----------------------------------------------------------

library(likert)

items <- dat_reaf[item_cols]

likert_result <- likert(items)
plot(likert_result, type = "bar")


plot(likert_result, type = "heat")


items_likert <- items[, paste0("item", 1:12), drop = FALSE]
names(items_likert) <- item_texts

likert_result <- likert(items_likert)
plot(likert_result, type = "bar")



## item difficulty -----------------------------------------------------------

d <- function(min, max, mean) {(mean - min) / (max - min)}


d <- function(dat,item) {
  x <- dat[[item]] |> as.numeric()
  (mean(x) - min(x))   /  (max(x) - min(x))
}

a <- setNames(numeric(length(item_cols)), item_cols)

for (i in seq_along(item_cols)) {
  a[i] <- d(dat_reaf,item_cols[i])
}

a

plot(a, xlab = "item", ylab = "difficulty", type = "p", pch = 16, ylim = c(0, 1))
abline(h = c(.2, .8), pch = 2)


## variance ------------------------------------------------------------------

var_max <- function(dat,item) {
  x <- dat[[item]] |> as.numeric()
  (max(x) - min(x))^2 / 6
}

b <- NULL
for (i in seq_along(item_cols)) {
  b[i] <- var_max(dat_reaf,item_cols[i])
}

b

plot(b, xlab = "item", ylab = "max theoretical variance",
     type = "l", pch = 16, ylim = c(2, 5))


## item scale correlation ----------------------------------------------------

dat_reaf[item_cols[-1]] |> 
  mutate(rowSums())

values=NULL


for (i in seq_along(item_cols)) {
  nd=dat_reaf |> mutate(across(everything(),~as.numeric(.)))
  sumnoitem=rowSums(nd[item_cols[-i]])
  corre=cbind(item=item_cols[i],corre=cor(sumnoitem,nd[item_cols[i]]))
  values=rbind(values,corre)
}



# is_cor <- function() {
#     x <- dat[[item]]
#     sum(x * 12) / (12 - 1)
# }

