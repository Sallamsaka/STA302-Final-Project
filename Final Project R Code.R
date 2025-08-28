# ---------- Setup ----------
if (!requireNamespace("NHANES", quietly = TRUE)) install.packages("NHANES")
if (!requireNamespace("MASS",   quietly = TRUE)) install.packages("MASS")
install.packages("lmtest")             
install.packages("sandwich")
library(NHANES); library(MASS)
library(lmtest); library(sandwich)

set.seed(42)

# ---------- Data ----------
vars <- c("BMI","Age","Gender","Race1","Education","HHIncomeMid",
          "PhysActive","PhysActiveDays","SleepHrsNight","SleepTrouble",
          "AlcoholYear","SmokeNow","DaysMentHlthBad","Diabetes","HealthGen")
df <- na.omit(NHANES[, vars])
df$HealthGen <- factor(df$HealthGen,
                       levels=c("Poor","Fair","Good","Vgood","Excellent"),
                       ordered=TRUE)

# Train/Test split
n   <- nrow(df)
idx <- sample.int(n, floor(0.8*n))
train <- df[idx, ]
test  <- df[-idx, ]

# center on TRAIN means then apply to both sets
m_age   <- mean(train$Age);   m_sleep <- mean(train$SleepHrsNight)
train$Age_c           <- train$Age           - m_age
test$Age_c            <- test$Age            - m_age
train$SleepHrsNight_c <- train$SleepHrsNight - m_sleep
test$SleepHrsNight_c  <- test$SleepHrsNight  - m_sleep

# threshold version of mental-health days
train$AnyMentDays <- as.integer(train$DaysMentHlthBad >= 1L)
test$AnyMentDays  <- as.integer(test$DaysMentHlthBad  >= 1L)

# Lower (main effects). We drop DaysMentHlthBad from the base to keep it optional.
f_lower <- BMI ~ Age + Gender + Race1 + Education + HHIncomeMid +
  PhysActive + PhysActiveDays + SleepHrsNight + SleepTrouble +
  AlcoholYear + SmokeNow + Diabetes + HealthGen

# Upper = lower + targeted nonlinearity/interactions + optional mental-health encodings
f_upper <- update(f_lower, . ~ . +
                    I(Age_c^2) + I(SleepHrsNight_c^2) +      # curved effects (centered)
                    DaysMentHlthBad + AnyMentDays +          # let selection pick one or neither
                    Gender:HHIncomeMid + Gender:SleepTrouble # targeted interactions
)

# Stepwise search
m0     <- lm(f_lower, data=train)
m_aic  <- stepAIC(m0, scope=list(lower=f_lower, upper=f_upper),
                  direction="both", trace=FALSE)
m_bic  <- stepAIC(m0, scope=list(lower=f_lower, upper=f_upper),
                  direction="both", k=log(nrow(train)), trace=FALSE)

# ---------- Test-set evaluation ----------
r2   <- function(y, yhat) 1 - sum((y - yhat)^2) / sum((y - mean(y))^2)
rmse <- function(y, yhat) sqrt(mean((y - yhat)^2))

pa <- predict(m_aic, newdata=test)
pb <- predict(m_bic, newdata=test)

cat("AIC model:\n  ", deparse(formula(m_aic)), "\n",
    "R^2(test) =", r2(test$BMI, pa), " RMSE(test) =", rmse(test$BMI, pa), "\n\n")
cat("BIC model:\n  ", deparse(formula(m_bic)), "\n",
    "R^2(test) =", r2(test$BMI, pb), " RMSE(test) =", rmse(test$BMI, pb), "\n")

M <- m_bic   # or m_aic; they’re identical

Anova(M, type = 2, white.adjust = "hc3")

## Residual diagnostics
par(mfrow=c(2,2)); plot(M); par(mfrow=c(1,1))

## Assumption checks ---
# Heteroskedasticity (Breusch–Pagan; “White” style as a variant)
lmtest::bptest(M)

# Independence/serial correlation (mostly relevant if data are ordered/time-like)
dwtest(M)
bgtest(M, order=4)

# Normality
shapiro.test(residuals(M))  # (skip if n > 5000)

## Robust inference if heteroskedasticity is present 
coeftest(M, vcov = vcovHC(M, type = "HC3"))           # robust coefficient table
Anova(M, type = 2, white.adjust = "hc3")              # per-term (partial) tests, robust

##Collinearity (VIF / GVIF for multi-df terms)
v <- vif(M)
if (is.matrix(v)) {
  gvif_tbl <- data.frame(term=rownames(v), GVIF=v[,"GVIF"], Df=v[,"Df"])
  gvif_tbl$GVIF_adj <- gvif_tbl$GVIF^(1/(2*gvif_tbl$Df))   # compare to thresholds ~5–10
  gvif_tbl[order(-gvif_tbl$GVIF_adj), ]
} else {
  data.frame(term=names(v), VIF=as.numeric(v))             
}

##Influence & outliers
# Cook’s distance, DFBETAS; flag for review 
n <- nrow(model.frame(M)); p <- length(coef(M)) - 1
cook_thr <- 4/(n - p - 1); dfb_thr <- 2/sqrt(n)

cd <- cooks.distance(M)
which(cd > cook_thr)                                     # influential by Cook’s rule of thumb

dfb <- dfbeta(M)
apply(dfb, 2, function(col) which(abs(col) > dfb_thr))   # obs that shift specific betas

# Summaries
r2   <- function(y, yhat) 1 - sum((y-yhat)^2)/sum((y-mean(y))^2)
rmse <- function(y, yhat) sqrt(mean((y-yhat)^2))
cat("Test R^2 =", r2(test$BMI, pred_test), "  Test RMSE =", rmse(test$BMI, pred_test), "\n")

