## Load the needed libraries
## Do these need (one-time) installation?
library(Hmisc) ## For some nicely formatted summary stats (careful summarize conflict)
library(tidyverse) ## Includes advanced data management and graphics
library(haven) ## to read Stata and other data formats
library(labelled)
library(broom) ## Processing output
library(janitor) ## Advanced tabling commands
library(lmtest) ## For robust standard errors
library(sandwich) ## For robust standard errors
library(DT) ## datatable to view data
library(party)

## Berndt Chapter 5
## https://courses.umass.edu/econ753/berndt.poe/Ch05.pdf


## Set some options scipen controls scientific notation versus
## decimals (higher number = favor decimals over scientific notation)
## width controls the column width of output
options(scipen = 1000, width = 200)

## Get CPI for 1978, 1985, and 2022
fredr::fredr_set_key("2c43987fff98daa62e436c00e39f99ff")
cpi1978  <- as.numeric(fredr::fredr_series_observations("CPIAUCNS", observation_start = as.Date("1978-01-01"),
             observation_end = as.Date("1978-12-31"),
             frequency = "a", aggregation_method = "avg")[, "value"])
cpi1985  <- as.numeric(fredr::fredr_series_observations("CPIAUCNS", observation_start = as.Date("1985-01-01"),
             observation_end = as.Date("1985-12-31"),
             frequency = "a", aggregation_method = "avg")[, "value"])
cpi2022  <- as.numeric(fredr::fredr_series_observations("CPIAUCNS", observation_start = as.Date("2022-01-01"),
             observation_end = as.Date("2022-12-31"),
             frequency = "a", aggregation_method = "avg")[, "value"])
cpi <- tibble(year = c(1978, 1985), cpi = c(cpi1978, cpi1985))

cpi <- fredr::fredr_series_observations("CPIAUCNS", observation_start = as.Date("1978-01-01"),
             observation_end = as.Date("2022-12-31"),
             frequency = "a", aggregation_method = "avg")
cpi <- cpi |> transmute(year = year(date), cpi = value) |> filter(year %in% c(1978, 1985, 2022))




## Some work with the 1978 and 1985 CPS (Berndt, Chapter 5)
cps <- read_stata("http://courses.umass.edu/econ753/berndt/stata/chap5-cps.dta")

cps <- cps |> mutate(across(where(is.labelled), as_factor))


## Create datasets limited to 1985 and 1978 Note that this uses the
## filter function in the tidyverse package.  This will NOT work if
## you have not loaded tidyverse.
cps85 <- filter(cps, year == 1985)
cps78 <- filter(cps, year == 1978)

## list variables
names(cps)

## Basic R summary statistics
summary(cps)

cps$ed
mean(cps$ed)
sd(cps$ed)

table(cps$ed)
cps |> tabyl(ed)
stem(cps$ed)

stem(cps$lnwage)

## Tukey stem-and-leaf plot
stem(cps$lnwage, scale = 2, width = 125)

stem(exp(cps$lnwage), scale = 2, width = 125)
mean(exp(cps$lnwage))
sd(exp(cps$lnwage))


cps |> group_by(year) |> summarize(mean(lnwage), mean(exp(lnwage)), exp(mean(lnwage)), sd(exp(lnwage)), sd(lnwage))

cps$lnwage - mean(cps$lnwage)



## Some tabulation commands
## table uses "with" to specify the dataset and xtab uses use data = to specify the dataset
with(cps, table(as_factor(occupation), fe))

cps |> tabyl(occupation, fe) |> adorn_percentages("row")

cps |> tabyl(occupation, fe) |> adorn_percentages("col")

xtabs(~ occupation + fe, data = cps)
xtabs(~ as_factor(occupation) + fe, data = cps)


## Occupation comes in from Stata as labelled but the label is not
## used by default
cps |> tabyl(occupation, fe) |> adorn_title()

cps |> as_factor() |> tabyl(occupation, fe) |> adorn_percentages("row") |> adorn_title()

cps |> as_factor() |> tabyl(occupation, fe) |> adorn_percentages("col") |> adorn_title()

cps |> as_factor() |> tabyl(occupation, industry) |> adorn_percentages("row") |> adorn_title()
cps |> as_factor() |> tabyl(occupation, industry) |> adorn_percentages("col") |> adorn_title()

cps |> as_factor() |> tabyl(occupation, industry, fe) |> adorn_title()

cps |> as_factor() |> tabyl(occupation, industry, fe) |> adorn_percentages() |> adorn_title("combined")


summary(xtabs(~ as_factor(occupation) + fe, data = cps))

xtabs(~ as_factor(occupation) + fe + year, data = cps)

prop.table(xtabs(~ as_factor(occupation) + fe, data = cps))
prop.table(xtabs(~ as_factor(occupation) + fe, data = cps), margin = 2)
prop.table(xtabs(~ as_factor(occupation) + fe, data = cps), margin = 1)

with(cps, tapply(lnwage, list(year, as_factor(ethnic)), mean))

with(cps, tapply(exp(lnwage), list(year, as_factor(ethnic)), mean))

with(cps, tapply(exp(lnwage), list(year, as_factor(ethnic)), median))

with(cps, tapply(exp(lnwage), list(year, as_factor(ethnic)), sd))

with(cps, tapply(lnwage, list(year, as_factor(ethnic)), sd))


cps |> as_factor() |> group_by(year, ethnic) |> summarize(sd(lnwage))


## Join the CPI data to compute real wages
cps <- left_join(cps, cpi)


## The "mutate" function (in the tidyverse package) takes a dataset,
## adds new variables, in this case "wage" and "college", and returns
## a new dataset, in this case written on top of the existing dataset
## with "->"
cps <- mutate(cps,
              wage = exp(lnwage),
              rwage2022 = wage * cpi2022 / cpi,
              rwage1985 = wage * cpi1985 / cpi,
              lnrwage2022 = log(rwage2022),
              lnrwage1985 = log(rwage1985),
              college = (ed >= 16)
)

summarize(group_by(cps, year), mean(lnwage), sd(lnwage), mean(exp(lnwage)), sd(exp(lnwage)), exp(mean(lnwage)))
summarize(group_by(cps, year), mean(lnrwage2022), sd(lnrwage2022), mean(exp(lnrwage2022)), sd(exp(lnrwage2022)), exp(mean(lnrwage2022)))

dplyr::summarize(group_by(cps, year), mean(lnrwage1985), sd(lnrwage1985), mean(exp(lnrwage1985)), sd(exp(lnrwage1985)), exp(mean(lnrwage1985)))


dplyr::summarize(group_by(cps, year, fe), mean(lnwage), sd(lnwage), mean(exp(lnwage)), sd(exp(lnwage)), exp(mean(lnwage)))


## Introducing ggplot(), a sophisticated graphics library included in tidyverse
ggplot(cps, aes(x = factor(fe), y = lnwage)) + geom_bar(stat = "summary", fun = "mean")

ggplot(cps |> as_factor(), aes(x = occupation, y = lnwage)) + geom_bar(stat = "summary", fun = "mean")

ggplot(cps |> as_factor(), aes(x = occupation, y = rwage2022)) + geom_bar(stat = "summary", fun = "mean")

ggplot(cps |> as_factor(), aes(x = reorder(occupation, desc(rwage2022)), y = rwage2022)) +
    geom_bar(stat = "summary", fun = "mean")

ggplot(cps |> as_factor(), aes(x = reorder(occupation, desc(rwage2022)), y = rwage2022)) +
    geom_bar(stat = "summary", fun = "mean") +
    facet_grid(rows = vars(year))

ggplot(cps |> as_factor(), aes(x = reorder(occupation, desc(rwage2022)), y = rwage2022, fill = factor(year))) +
    geom_bar(stat = "summary", fun = "mean", position = "dodge")


ggplot(cps |> as_factor(), aes(x = reorder(occupation, desc(rwage2022)), y = rwage2022, fill = factor(year))) +
    geom_bar(stat = "summary", fun = "mean", position = "dodge", width = 0.5)

ggplot(cps |> as_factor(), aes(x = college, y = rwage2022, fill = factor(year))) +
    geom_bar(stat = "summary", fun = "mean", position = "dodge", width = 0.5)


ggplot(cps, aes(x = factor(fe), y = exp(lnwage), fill = factor(fe))) + geom_bar(stat = "summary", fun = "mean")



## Note that |> is the "pipe" symbol in tidyverse.  It feeds the
## dataset (on the left) into the next function on the right Many but
## not all functions are equipped to receive "piped" dataset

cps |> ggplot(aes(x = ed, y = exp(lnwage))) + geom_point()

cps |> ggplot(aes(x = ed, y = exp(lnwage), color = factor(fe))) + geom_point()

cps |> ggplot(aes(x = ed, y = exp(lnwage), color = factor(fe))) + geom_point() + geom_smooth(method = "lm")

cps |> ggplot(aes(x = ed, y = exp(lnwage), color = factor(fe), size = ex)) + geom_point()


## List the objects in R (there should be three)
ls()


## Basic OLS regrssion with the lm() (linear model) function
help.search("regression")
help.search("regression", package = "stats")
help.search("regression", package = c("stats", "lmtest"))
help(lm)




cps78.lm <- lm(lnwage ~ fe + nonwh + ed + ex + exsq, data = cps78)
## Basic regression results
summary(cps78.lm)
coeftest(cps78.lm)
## Heteroskedasticity-consistent (robust) standard errors (identical to ", robust" in Stata)
coeftest(cps78.lm, vcov = vcovHC(cps78.lm, type = "HC1"))
plot(ctree(lnwage ~ fe + nonwh + ed + ex + exsq + union, data = cps78), type = "simple")
plot(ctree(lnwage ~ fe + nonwh + ed + ex + exsq + union,
           control = ctree_control(
               mincriterion = 0.99,
               maxdepth = 3,
               minsplit = 50,
               minbucket = 20
           ),
           data = cps78
           )
     )




cps85.lm <- lm(lnwage ~ fe + nonwh + ed + ex + exsq + union, data = cps85)
## Basic regression results
summary(cps85.lm)
coeftest(cps85.lm)
## Heteroskedasticity-consistent (robust) standard errors (identical to ", robust" in Stata)
coeftest(cps85.lm, vcov = vcovHC(cps85.lm, type = "HC1"))
plot(ctree(lnwage ~ fe + nonwh + ed + ex + exsq + union, data = cps85), type = "simple")





## Try machine learning with the 1978 data
## Sample 80% of the data (training dataset)
train78_indx <- sample(1:nrow(cps78), 0.8 * nrow(cps78))
train78_data <- cps78[train78_indx, ]
## And remaining 20% (test dataset)
test78_data <- cps78[-train78_indx, ]

## OLS
cps78.lm.ml <- lm(lnwage ~ fe + nonwh + ed + ex + exsq + union, data = train78_data)
predictions <- predict(cps78.lm.ml, newdata = test78_data)
(rmse <- sqrt(mean((test78_data$lnwage - predictions)^2)))

## Classification tree
cps78.tree.ml <- ctree(lnwage ~ fe + nonwh + ed + ex + exsq + union, data = train78_data)
predictions <- predict(cps78.tree.ml, newdata = test78_data)
(rmse <- sqrt(mean((test78_data$lnwage - predictions)^2)))

## Random Forest
library(randomForest)
cps78.forest.ml <- randomForest(lnwage ~ fe + nonwh + ed + ex + exsq + union, data = train78_data)
predictions <- predict(cps78.forest.ml, newdata = test78_data)
(rmse <- sqrt(mean((test78_data$lnwage - predictions)^2)))




## Try machine learning with the 1985 data
## Sample 80% of the data (training dataset)
train85_indx <- sample(1:nrow(cps85), 0.8 * nrow(cps85))
train85_data <- cps85[train85_indx, ]
## And remaining 20% (test dataset)
test85_data <- cps85[-train85_indx, ]

## OLS
cps85.lm.ml <- lm(lnwage ~ fe + nonwh + ed + ex + exsq + union, data = train85_data)
predictions <- predict(cps85.lm.ml, newdata = test85_data)
(rmse <- sqrt(mean((test85_data$lnwage - predictions)^2)))

## Classification tree
cps85.tree.ml <- ctree(lnwage ~ fe + nonwh + ed + ex + exsq + union, data = train85_data)
predictions <- predict(cps85.tree.ml, newdata = test85_data)
(rmse <- sqrt(mean((test85_data$lnwage - predictions)^2)))

## Random Forest
library(randomForest)
cps85.forest.ml <- randomForest(lnwage ~ fe + nonwh + ed + ex + exsq + union, data = train85_data)
predictions <- predict(cps85.forest.ml, newdata = test85_data)
(rmse <- sqrt(mean((test85_data$lnwage - predictions)^2)))



## k-fold cross validation
set.seed(42)

# 1. Shuffle the data and assign each row to one of 5 folds
k <- 5
shuffled_data <- cps78[sample(nrow(cps78)), ]
folds <- cut(seq(1, nrow(shuffled_data)), breaks = k, labels = FALSE)

# 2. Create a data frame to store fold-by-fold results
results <- data.frame(
  Fold = 1:k,
  LM_RMSE = numeric(k),
  RF_RMSE = numeric(k)
)

# 2. Loop through each fold
for (i in 1:k) {
  # Split into training (4 folds) and testing (1 fold)
  test_idx   <- which(folds == i)
  test_data  <- shuffled_data[test_idx, ]
  train_data <- shuffled_data[-test_idx, ]

    
  # Linear Regression
  lm_model <- lm(lnwage ~ south + fe + nonwh + ed + ex + exsq + union + industry + occupation, data = train_data)
  lm_preds <- predict(lm_model, newdata = test_data)
  results$LM_RMSE[i] <- sqrt(mean((test_data$lnwage - lm_preds)^2))
 
  # Random Forest
  rf_model <- randomForest(lnwage ~ south + fe + nonwh + ed + ex + exsq + union + industry + occupation, data = train_data)
  rf_preds <- predict(rf_model, newdata = test_data)
  results$RF_RMSE[i] <- sqrt(mean((test_data$lnwage - rf_preds)^2))
}

# 4. Print fold-by-fold comparison and overall averages
print(round(results, 2))

cat("\nAverage 5-Fold RMSE:\n")
cat("Linear Model: ", round(mean(results$LM_RMSE), 2), "\n")
cat("Random Forest:", round(mean(results$RF_RMSE), 2), "\n")    




## Black-white difference with linear model and random forest
lm_model <- lm(lnwage ~ south + fe + nonwh + ed + ex + exsq + union + industry + occupation, data = cps85)
rf_model <- randomForest(lnwage ~ south + fe + nonwh + ed + ex + exsq + union + industry + occupation, data = cps85)

test_data[1, "south"] <- 0
test_data[1, "fe"] <- 0
test_data[1, "ed"] <- 12
test_data[1, "ex"] <- 12
test_data[1, "exsq"] <- 144
test_data[1, "union"] <- 0
test_data[1, "industry"] <- "manuf"
test_data[1, "occupation"] <- "laborer"
test_data[1, "nonwh"] <- 0
test_data[1, ]
predict(lm_model, newdata = test_data[1,])
predict(rf_model, newdata = test_data[1,])
test_data[1, "nonwh"] <- 1
predict(lm_model, newdata = test_data[1,])
predict(rf_model, newdata = test_data[1,])




## Inter-Industry Wage Differentials (IIWD)
cps85 |> tabyl(industry)
summary(cps85.iiwd.lm <- lm(lnwage ~ fe + nonwh + ed + ex + exsq + industry, data = cps85))
(relOmitIndustryPremium85 <- c(0, coef(cps85.iiwd.lm)[grep("industry", names(coef(cps85.iiwd.lm)))]))
(avgIndustryPremium85 <- (cps85 |> tabyl(industry))$percent %*% relOmitIndustryPremium85)
(relAvgIndustryPremium85 <- relOmitIndustryPremium85 - as.vector(avgIndustryPremium85))



summary(cps85.iiwd.lm <- lm(lnwage ~ 0 + fe + nonwh + ed + ex + exsq + industry, data = cps85))
coef(cps85.iiwd.lm)[grep("industry", names(coef(cps85.iiwd.lm)))]
mean(coef(cps85.iiwd.lm)[grep("industry", names(coef(cps85.iiwd.lm)))])
coef(cps85.iiwd.lm)[grep("industry", names(coef(cps85.iiwd.lm)))] - mean(coef(cps85.iiwd.lm)[grep("industry", names(coef(cps85.iiwd.lm)))])
(cps85 |> tabyl(industry))$percent %*% (coef(cps85.iiwd.lm)[grep("industry", names(coef(cps85.iiwd.lm)))] - mean(coef(cps85.iiwd.lm)[grep("industry", names(coef(cps85.iiwd.lm)))]))







## Pooled and unpooled regressions (with interaction terms)
cps.pooled.lm <- lm(lnwage ~ fe + marr + nonwh + ed + ex + exsq, data = cps85)
summary(cps.pooled.lm)
cps.separated.lm <- lm(lnwage ~ fe*(marr + nonwh + ed + ex + exsq), data = cps85)
summary(cps.separated.lm)



cps.fem.lm <- lm(lnwage ~ marr + nonwh + ed + ex + exsq, data = filter(cps85, fe == 1))


## Oaxaca-Blinder decomposition
## Run the regression separately by race
cps.lm.race <- by(cps78, cps78$nonwh,
                  function(x) lm(lnwage ~ fe + marr + ed + ex + exsq, data = x))


## Or using tidyverse syntax:
cps_lm_race <- cps78 %>%
  group_by(nonwh) %>%
  nest() %>%
  mutate(
    model = map(data, ~ lm(lnwage ~ fe + marr + ed + ex + exsq, data = .x)),
    tidied = map(model, tidy)
  ) %>%
  unnest(tidied) %>%
  select(-data, -model)




## Create the constant term (for convenience)
cps78$one <- 1

## Compute the average attributes by race
cps.mean.race <- summarize_all(group_by(cps78, nonwh), mean)
cps.mean.race <- select(cps.mean.race, lnwage, one, fe, marr, ed, ex, exsq)

## Extract average attributes by race
(attr.w <- as.matrix(cps.mean.race)[1, 2:7])
(attr.b <- as.matrix(cps.mean.race)[2, 2:7])

## Extract coefficients by race
(coef.w <- as.matrix(sapply(cps.lm.race, coef))[1:6, 1])
(coef.b <- as.matrix(sapply(cps.lm.race, coef))[1:6, 2])

## Difference in mean outcome
as.matrix(cps.mean.race[2, 1]) - as.matrix(cps.mean.race[1, 1])
attr.b %*% coef.b - attr.w %*% coef.w

## Difference attributable to attributes
(attr.b - attr.w) %*% coef.b
## Difference attributable to coefficients
(coef.b - coef.w) %*% attr.w

## As shares of total
(attr.b - attr.w) %*% coef.b / (attr.b %*% coef.b - attr.w %*% coef.w)
(coef.b - coef.w) %*% attr.w / (attr.b %*% coef.b - attr.w %*% coef.w)


(attr.b - attr.w) %*% coef.w / (attr.b %*% coef.b - attr.w %*% coef.w)
(coef.b - coef.w) %*% attr.b / (attr.b %*% coef.b - attr.w %*% coef.w)

## Decomposition 1
## Difference attributable to attributes scored by black coefficients
(attr.b - attr.w) %*% coef.b
## Difference attributable to coefficients scored at white attributes
(coef.b - coef.w) %*% attr.w
## As shares of total
(attr.b - attr.w) %*% coef.b / (attr.b %*% coef.b - attr.w %*% coef.w)
(coef.b - coef.w) %*% attr.w / (attr.b %*% coef.b - attr.w %*% coef.w)

## Decomposition 2
## Difference attributable to attributes scored by white coefficients
(attr.b - attr.w) %*% coef.w
## Difference attributable to coefficients scored at black attributes
(coef.b - coef.w) %*% attr.b
## As shares of total
(attr.b - attr.w) %*% coef.w / (attr.b %*% coef.b - attr.w %*% coef.w)
(coef.b - coef.w) %*% attr.b / (attr.b %*% coef.b - attr.w %*% coef.w)




## Oaxaca-Blinder decomposition
## Run the regression separately by sex
cps.lm.sex <- by(cps85,cps85$fe,
                   function(x) lm(lnwage ~ nonwh + marr + ed + ex + exsq, data=x))
## Create the constant term (for convenience)
cps85$one <- 1
## Compute the average attributes by sex
(cps.mean.sex <-
aggregate(subset(cps85,select=c(lnwage,one,nonwh,marr,ed,ex,exsq)),
          list(cps85$fe), mean))
## Extract average attributes by sex
(attr.m <- as.matrix(cps.mean.sex)[1,3:8])
(attr.f <- as.matrix(cps.mean.sex)[2,3:8])
## Extract coefficients by sex
(coef.m <- as.matrix(sapply(cps.lm.sex,coef))[1:6,1])
(coef.f <- as.matrix(sapply(cps.lm.sex,coef))[1:6,2])
## Difference in mean outcome
as.matrix(cps.mean.sex[2,2]) - as.matrix(cps.mean.sex[1,2])
attr.f %*% coef.f - attr.m %*% coef.m

## Decomposition 1
## Difference attributable to attributes scored by female coefficients
(attr.f - attr.m) %*% coef.f
## Difference attributable to coefficients scored at male attributes
(coef.f - coef.m) %*% attr.m
## As shares of total
(attr.f - attr.m) %*% coef.f / (attr.f %*% coef.f - attr.m %*% coef.m)
(coef.f - coef.m) %*% attr.m / (attr.f %*% coef.f - attr.m %*% coef.m)

## Decomposition 2
## Difference attributable to attributes scored by male coefficients
(attr.f - attr.m) %*% coef.m
## Difference attributable to coefficients scored at female attributes
(coef.f - coef.m) %*% attr.f
## As shares of total
(attr.f - attr.m) %*% coef.m / (attr.f %*% coef.f - attr.m %*% coef.m)
(coef.f - coef.m) %*% attr.f / (attr.f %*% coef.f - attr.m %*% coef.m)




## Different LM structure for 1978 and 1985

summary(interacted.year.lm <- lm(lnwage ~ factor(year)*(1 + ed + ex + exsq + union + fe + hisp + nonwh), data=cps))

summary(pooled.year.lm <- lm(lnwage ~ (factor(year) + ed + ex + exsq + union + fe + hisp + nonwh), data=cps))

summary(separated.78.lm <- lm(lnwage ~ (ed + ex + exsq + union + fe + hisp + nonwh), data=subset(cps,year==1978)))

summary(separated.85.lm <- lm(lnwage ~ (ed + ex + exsq + union + fe + hisp + nonwh), data=subset(cps,year==1985)))



F.chow.year <-   ( ( sum(pooled.year.lm$residuals^2) - (sum(separated.78.lm$residuals^2) + sum(separated.85.lm$residuals^2)) ) / 7 ) / 
                  ( ( sum(separated.78.lm$residuals^2) + sum(separated.85.lm$residuals^2) ) /
                   (separated.85.lm$df.residual + separated.78.lm$df.residual ) )
F.chow.year

car::linearHypothesis(interacted.year.lm,c("factor(year)1985:ed","factor(year)1985:ex","factor(year)1985:exsq","factor(year)1985:union","factor(year)1985:fe","factor(year)1985:hisp","factor(year)1985:nonwh" ))

(coef <- names(coefficients(interacted.year.lm)))
grep(":", coef,value=TRUE)
car::linearHypothesis(interacted.year.lm,grep(":", coef,value=TRUE))




## Different LM structure for men and women in 1978

chap5.cps <- read_dta("http://courses.umass.edu/econ753/berndt/stata/chap5-cps.dta")

summary(interacted.sex.lm <- lm(lnwage ~ fe*(1 + ed + ex + exsq + union + hisp + nonwh), data=subset(chap5.cps,year==1978)))
summary(pooled.sex.lm <- lm(lnwage ~ (ed + ex + exsq + union + hisp + nonwh), data=subset(chap5.cps,year==1978)))
summary(separated.f.lm <- lm(lnwage ~ (ed + ex + exsq + union + hisp + nonwh), data=subset(chap5.cps,year==1978 & fe==1)))
summary(separated.m.lm <- lm(lnwage ~ (ed + ex + exsq + union + hisp + nonwh), data=subset(chap5.cps,year==1978 & fe==0)))

## Chow test for complete equality (guess the answer!) with linearHypothesis or F-stat "by hand"
car::linearHypothesis(interacted.sex.lm,c("fe","fe:ed","fe:ex","fe:exsq","fe:union","fe:hisp","fe:nonwh" ))
(F.chow.sex.numerator <- ( sum(pooled.sex.lm$residuals^2) - ( sum(separated.f.lm$residuals^2) + sum(separated.m.lm$residuals^2) ) )  / pooled.sex.lm$rank )
(F.chow.sex.denominator <-  ( sum(separated.f.lm$residuals^2) + sum(separated.m.lm$residuals^2) ) / (separated.m.lm$df.residual + separated.f.lm$df.residual))
(F.chow.sex <- F.chow.sex.numerator / F.chow.sex.denominator)


## Chow test for differential-returns discrimination (versus simple-penalty discrimination)

chap5.cps <- read_dta("http://courses.umass.edu/econ753/berndt/stata/chap5-cps.dta")

summary(indicator.sex.lm <- lm(lnwage ~ (fe + ed + ex + exsq + union + hisp + nonwh), data=subset(chap5.cps,year==1978)))
summary(interacted.sex.lm <- lm(lnwage ~ fe*(1 + ed + ex + exsq + union + hisp + nonwh), data=subset(chap5.cps,year==1978)))

## Run linear hypothesis beta=0 for female interaction variables named explicitly
car::linearHypothesis(interacted.sex.lm,c("fe:ed","fe:ex","fe:exsq","fe:union","fe:hisp","fe:nonwh" ))
## Run linear hypothesis beta=0 for all coefficients containing "fe:" (female interaction variables)
car::linearHypothesis(interacted.sex.lm,grep("fe:", names(coef(interacted.sex.lm)),value=TRUE) )  

## Compute Chow test F-stat with standard formula
(F.chow.sex.numerator <-  (sum(indicator.sex.lm$residuals^2) -  sum(interacted.sex.lm$residuals^2)) /  (interacted.sex.lm$rank - indicator.sex.lm$rank) )
(F.chow.sex.denominator <-  sum(interacted.sex.lm$residuals^2)  / interacted.sex.lm$df.residual )
(F.chow.sex <- F.chow.sex.numerator / F.chow.sex.denominator)
1-pf(F.chow.sex, interacted.sex.lm$rank - indicator.sex.lm$rank , interacted.sex.lm$df.residual)


## Different LM structure for union and nonunion
## Experience grid
x <- 0:40

## Different LM structure for union and nonunion in 1978
summary(interacted.union.lm <- lm(lnwage ~ union*(1 + ed + ex + exsq + fe + hisp + nonwh), data=subset(chap5.cps,year==1978)))
summary(pooled.union.lm <- lm(lnwage ~ (ed + ex + exsq + fe + hisp + nonwh), data=subset(chap5.cps,year==1978)))
summary(separated.u.lm <- lm(lnwage ~ (ed + ex + exsq + fe + hisp + nonwh), data=subset(chap5.cps,year==1978 & union==1)))
summary(separated.n.lm <- lm(lnwage ~ (ed + ex + exsq + fe + hisp + nonwh), data=subset(chap5.cps,year==1978 & union==0)))

A <- pooled.union.lm$coefficients[c("(Intercept)", "ed", "fe", "hisp", "nonwh")]  %*%
    with(subset(chap5.cps,year==1978), c(1, mean(ed), mean(fe), mean(hisp), mean(nonwh)  ))
age.earnings.union <- as.vector(A) + separated.u.lm$coefficients[c("ex")] * x + separated.u.lm$coefficients[c("exsq")] * x^2
age.earnings.nonunion <- as.vector(A) + separated.n.lm$coefficients[c("ex")] * x + separated.n.lm$coefficients[c("exsq")] * x^2
plot(x,age.earnings.union)
lines(x,age.earnings.union)
lines(x,age.earnings.nonunion)

(F.chow.union.numerator <- ( sum(pooled.union.lm$residuals^2) - ( sum(separated.u.lm$residuals^2) + sum(separated.n.lm$residuals^2) ) )  / pooled.union.lm$rank)
(F.chow.union.denominator <-  ( sum(separated.u.lm$residuals^2) + sum(separated.n.lm$residuals^2) ) / (separated.n.lm$df.residual + separated.u.lm$df.residual))
(F.chow.union <- F.chow.union.numerator / F.chow.union.denominator)



## Different LM structure for union and nonunion in 1985
summary(interacted.union.lm <- lm(lnwage ~ union*(1 + ed + ex + exsq + fe + hisp + nonwh), data=subset(chap5.cps,year==1985)))
summary(pooled.union.lm <- lm(lnwage ~ (ed + ex + exsq + fe + hisp + nonwh), data=subset(chap5.cps,year==1985)))
summary(separated.u.lm <- lm(lnwage ~ (ed + ex + exsq + fe + hisp + nonwh), data=subset(chap5.cps,year==1985 & union==1)))
summary(separated.n.lm <- lm(lnwage ~ (ed + ex + exsq + fe + hisp + nonwh), data=subset(chap5.cps,year==1985 & union==0)))

A <- pooled.union.lm$coefficients[c("(Intercept)", "ed", "fe", "hisp", "nonwh")]  %*%
    with(subset(chap5.cps,year==1985), c(1, mean(ed), mean(fe), mean(hisp), mean(nonwh)  ))
age.earnings.union <- as.vector(A) + separated.u.lm$coefficients[c("ex")] * x + separated.u.lm$coefficients[c("exsq")] * x^2
age.earnings.nonunion <- as.vector(A) + separated.n.lm$coefficients[c("ex")] * x + separated.n.lm$coefficients[c("exsq")] * x^2
plot(x,age.earnings.union)
lines(x,age.earnings.union)
lines(x,age.earnings.nonunion)

(F.chow.union.numerator <- ( sum(pooled.union.lm$residuals^2) - ( sum(separated.u.lm$residuals^2) + sum(separated.n.lm$residuals^2) ) )  / pooled.union.lm$rank)
(F.chow.union.denominator <-  ( sum(separated.u.lm$residuals^2) + sum(separated.n.lm$residuals^2) ) / (separated.n.lm$df.residual + separated.u.lm$df.residual))
(F.chow.union <- F.chow.union.numerator / F.chow.union.denominator)



cps <- read_dta("http://courses.umass.edu/econ753/berndt/stata/chap5-cps.dta")
tapply(exp(cps$lnwage),list(cps$year,cps$nonwh),mean)
tapply(exp(cps$lnwage),list(cps$year,cps$nonwh,cps$fe),mean)

barplot(tapply(exp(cps$lnwage),cps$fe,mean))

barplot(tapply(exp(cps$lnwage),cps$occupation,mean))

barplot(table(cps$industry,cps$fe),legend=TRUE,beside=TRUE)

barplot(prop.table(table(cps$industry,cps$fe),2),legend=TRUE,beside=TRUE)



cps85 <- subset(cps,year==1985)

cps78 <- subset(cps,year==1978)

## Heteroskedasticity-consistent (robust) standard errors
cps85.lm <- lm(lnwage ~ fe + marr + nonwh + ed + ex + exsq, data=cps85)
summary(cps85.lm)
coeftest(cps85.lm,vcov=vcovHC(cps85.lm,type="HC1"))

## Pooled and unpooled regressions (with interaction terms)

cps.pooled.lm <- lm(lnwage ~ factor(fe) + marr + nonwh + ed + ex + exsq, data=cps85)
summary(cps.pooled.lm)
cps.separated.lm <- lm(lnwage ~ factor(fe)*( marr + nonwh + ed + ex + exsq ), data=cps85)
summary(cps.separated.lm)



## Smearing estimates
