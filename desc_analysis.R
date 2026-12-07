# desc_analysis.R
# author: hannes
# date: 2026-11-30 13:11

setwd("/home/hannes/nc/qds/ps01-psychometrics")
library(readxl)
library(likert)

dat <- as.data.frame(read_excel("LLM_simulated_dataset_math_anxiety.xlsx"))

##############################################################################

# Convert these columns to regular factors
factor_cols <- c("ID", "age_group", "gender","study_program", "math_percentage")
dat[factor_cols] <- lapply(dat[factor_cols], factor)

# Convert item columns to ordered factors
item_cols <- grep("^item", names(dat), value = TRUE)

labels <- c("strongly disagree", "disagree", "slightly disagree",
  "slightly agree", "agree", "strongly agree")

dat[item_cols] <- lapply(dat[item_cols], factor, levels = 1:6,
                         labels = labels, ordered = TRUE)

# Remove source
dat$source <- NULL
dat$notes <- NULL


##############################################################################

library(likert)

items <- dat[item_cols]

likert_result <- likert(items)
plot(likert_result, type = "bar")


plot(likert_result, type = "heat")


items_likert <- items[, paste0("item", 1:12), drop = FALSE]
names(items_likert) <- item_texts

likert_result <- likert(items_likert)
plot(likert_result, type = "bar")



## item difficulty -----------------------------------------------------------

d <- function(min, max, mean) {(mean - min) / (max - min)}


d <- function(item) {
  x <- dat[[item]] |> as.numeric()
  (mean(x) - min(x))   /  (max(x) - min(x))
}

a <- setNames(numeric(length(item_cols)), item_cols)

for (i in seq_along(item_cols)) {
  a[i] <- d(item_cols[i])
}

a

plot(a, xlab = "item", ylab = "difficulty", type = "p", pch = 16, ylim = c(0, 1))
abline(h = c(.2, .8), pch = 2)


## variance ------------------------------------------------------------------

var_max <- function(item) {
  x <- dat[[item]] |> as.numeric()
  (max(x) - min(x))^2 / 6
}

b <- NULL
for (i in seq_along(item_cols)) {
  b[i] <- var_max(item_cols[i])
}

b

plot(b, xlab = "item", ylab = "max theoretical variance",
     type = "l", pch = 16, ylim = c(2, 5))


## item scale correlation ----------------------------------------------------

is_cor <- function() {
    x <- dat[[item]]
    sum(x * k) / (K - 1)
}
