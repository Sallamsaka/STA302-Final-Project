# load library
library(NHANES)

# chosen predictors
predictors = c("Age", "Gender", "HHIncome", "Education", "BMI", "SleepTrouble", "AlcoholYear", "DaysMentHlthBad")

# load data with chosen predictors
Useful_NHANES = NHANES[,predictors]

# get rid of rows with any missing data
Complete_NHANES = Useful_NHANES[ complete.cases(Useful_NHANES), ]

# make numeric gender column
Complete_NHANES$Gender_Numeric = NA

# convert gender to numeric values
is_male = Complete_NHANES$Gender == "male"
is_female = Complete_NHANES$Gender == "female"
Complete_NHANES$Gender_Numeric[is_male] = 1
Complete_NHANES$Gender_Numeric[is_female] = 0

# make numeric education column
Complete_NHANES$Education_Numeric = NA

# convert education to numeric values
finished_grade8 = Complete_NHANES$Education == "8th Grade"
finished_grade9to11 = Complete_NHANES$Education == "9 - 11th Grade"
finished_highschool = Complete_NHANES$Education == "High School"
did_some_college = Complete_NHANES$Education == "Some College"
finished_college = Complete_NHANES$Education == "College Grad"

Complete_NHANES$Education_Numeric[finished_grade8] = 0
Complete_NHANES$Education_Numeric[finished_grade9to11] = 1
Complete_NHANES$Education_Numeric[finished_highschool] = 2
Complete_NHANES$Education_Numeric[did_some_college] = 3
Complete_NHANES$Education_Numeric[finished_college] = 4

# make sleep trouble numeric column
Complete_NHANES$SleepTrouble_Numeric = NA

# convert sleep trouble to numeric values
has_sleep_trouble = Complete_NHANES$SleepTrouble == "Yes"
has_no_sleep_trouble = Complete_NHANES$SleepTrouble == "No"
Complete_NHANES$SleepTrouble_Numeric[has_sleep_trouble] = 1
Complete_NHANES$SleepTrouble_Numeric[has_no_sleep_trouble] = 0

# realized they already had their own numeric mappings :/ could've saved some time
Complete_NHANES$HHIncome_Numeric = as.numeric(Complete_NHANES$HHIncome) - 1

# new dataframe id use with only the data ill work with
Numeric_Predictors = c("Age", "Gender_Numeric", "HHIncome_Numeric", "Education_Numeric", "BMI", "SleepTrouble_Numeric", "AlcoholYear", "DaysMentHlthBad")
Numeric_NHANES = Complete_NHANES[,Numeric_Predictors]
boxplot(Numeric_NHANES$DaysMentHlthBad)

# used the for loop below to get summaries of each variable
# for (variable in names(Numeric_NHANES)) {
#   print(paste("Column:", variable))
#   print(summary(Numeric_NHANES[[variable]]))
#   print(sd(Numeric_NHANES[[variable]]))
# }

# fit the linear model
model <- lm(
  BMI ~ HHIncome_Numeric
  + SleepTrouble_Numeric
  + Gender_Numeric
  + Age
  + Education_Numeric
  + DaysMentHlthBad
  + AlcoholYear,
  + DaysMentHlthBad,
  data = Numeric_NHANES
)

# view the results
summary(model)

# default diagnostic plots
par(mfrow=c(2,2))   
plot(model)          
par(mfrow=c(1,1))     

library(lmtest)
bptest(model)



# Q–Q plot of the raw residuals
qqnorm(residuals(model),
       main = "Normal Q–Q Plot of Residuals")
qqline(residuals(model), col = "red", lty = 2)

# Histogram with overlaid normal density
resid_vals <- residuals(model)
hist(resid_vals, breaks = 30, freq = FALSE,
     main = "Histogram of Residuals",
     xlab = "Residuals")
# overlay a Normal density with matching mean & sd
x_seq <- seq(min(resid_vals), max(resid_vals), length.out = 200)
lines(x_seq,
      dnorm(x_seq, mean = mean(resid_vals), sd = sd(resid_vals)),
      col = "blue", lwd = 2)

# shapiro–wilk test for normality
if(length(resid_vals) <= 5000) {
  shapiro.test(resid_vals)
} else {
  shapiro.test(sample(resid_vals, 5000))
}

# anderson–darling test
if (!requireNamespace("nortest", quietly = TRUE)) {
  install.packages("nortest")
}
library(nortest)
ad.test(resid_vals)


# Residuals in the order of the data
plot(residuals(model), type="o",
     main="Residuals in Observation Order",
     ylab="Residuals", xlab="Index")

# ACF of residuals
acf(residuals(model),
    main="ACF of Residuals")
