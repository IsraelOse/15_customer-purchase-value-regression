# =============================================================================
# DAMO-520 MARKETING ANALYTICS
# Regression Analysis of Customer Purchase Behaviour
# Author: Israel Obokohwo (NF1041893)
# Dataset: marketing_analytics_dataset_5000 (n = 5000, 15 variables)
# =============================================================================

# ---- 0. SETUP --------------------------------------------------------------
pkgs <- c("readxl","car","lmtest","MASS","corrplot")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
library(readxl); library(car); library(lmtest); library(MASS); library(corrplot)

set.seed(2026)
# NOTE: the data object is named mkt, NOT df, because df masks stats::df
# (the F-distribution density). Naming it df breaks MASS::boxcox on refit.
mkt <- as.data.frame(read_excel("DAMO_520-Assignment 2.xlsx",
                                sheet = "marketing_analytics_dataset_500"))

dir.create("figures", showWarnings = FALSE)

# ---- 1. DATA QUALITY CHECKS ------------------------------------------------
cat("Dimensions:", dim(mkt), "\n")
str(mkt)
colSums(is.na(mkt))            # zero missing across all 15 columns
sum(duplicated(mkt$CustomerID)) # zero duplicate IDs
summary(mkt)

table(mkt$Gender); table(mkt$Region); table(mkt$PromoUsed); table(mkt$Churn)

# ---- 2. EXPLORATORY ANALYSIS (PART A, STEP 1) ------------------------------
num <- mkt[, sapply(mkt, is.numeric)]
num <- num[, setdiff(names(num), "CustomerID")]
cm  <- cor(num)

# Correlations with the dependent variable, ranked
round(sort(cm[, "PurchaseAmount"], decreasing = TRUE), 4)

# Group means for the categorical variables
tapply(mkt$PurchaseAmount, mkt$Gender,    mean)
tapply(mkt$PurchaseAmount, mkt$Region,    mean)
tapply(mkt$PurchaseAmount, mkt$PromoUsed, mean)

# Binned means: used to inspect functional form before fitting anything
bins <- cut(mkt$Income, quantile(mkt$Income, seq(0, 1, .1)), include.lowest = TRUE)
round(tapply(mkt$PurchaseAmount, bins, mean), 2)   # near-constant increments
round(tapply(mkt$PurchaseAmount, mkt$PagesViewed, mean), 2)

# ---- Figure 1: correlation matrix ----
cmv <- cor(mkt[, c("PurchaseAmount","Income","PromoUsed","PagesViewed","WebsiteVisits",
                   "TimeOnSite","EmailOpens","AdImpressions","Clicks",
                   "SatisfactionScore","Age")])
corrplot(cmv, method = "color", type = "upper", addCoef.col = "black",
         tl.col = "black", tl.srt = 45, number.cex = 0.62, tl.cex = 0.8,
         col = colorRampPalette(c("#B2182B","white","#2166AC"))(200),
         mar = c(0,0,2,0), title = "Figure 1: Correlation Matrix")

dev.copy(png, "figures/fig1_correlation_matrix.png", width = 2000, height = 1800, res = 220)
dev.off()

# ---- Figure 2: scatterplots with OLS and LOWESS overlays ----
par(mfrow = c(2,2), mar = c(4.4,4.4,2.6,1))
plot(mkt$Income, mkt$PurchaseAmount, pch = 16, col = rgb(0,0,.6,.12),
     xlab = "Income ($)", ylab = "Purchase Amount ($)", main = "A: Income (r = 0.583)")
abline(lm(PurchaseAmount ~ Income, mkt), col = "red", lwd = 2.5)
lines(lowess(mkt$Income, mkt$PurchaseAmount), col = "green3", lwd = 2.5, lty = 2)
legend("topleft", c("OLS","LOWESS"), col = c("red","green3"),
       lty = c(1,2), lwd = 2, bty = "n", cex = .85)

plot(jitter(mkt$PagesViewed), mkt$PurchaseAmount, pch = 16, col = rgb(0,0,.6,.12),
     xlab = "Pages Viewed", ylab = "Purchase Amount ($)", main = "B: Pages Viewed (r = 0.373)")
abline(lm(PurchaseAmount ~ PagesViewed, mkt), col = "red", lwd = 2.5)
lines(lowess(mkt$PagesViewed, mkt$PurchaseAmount), col = "green3", lwd = 2.5, lty = 2)

plot(jitter(mkt$WebsiteVisits), mkt$PurchaseAmount, pch = 16, col = rgb(0,0,.6,.12),
     xlab = "Website Visits", ylab = "Purchase Amount ($)", main = "C: Website Visits (r = 0.294)")
abline(lm(PurchaseAmount ~ WebsiteVisits, mkt), col = "red", lwd = 2.5)
lines(lowess(mkt$WebsiteVisits, mkt$PurchaseAmount), col = "green3", lwd = 2.5, lty = 2)

boxplot(PurchaseAmount ~ PromoUsed, mkt, col = c("#E8A0A0","#A0C4E8"),
        names = c("No Promo","Promo"), ylab = "Purchase Amount ($)",
        xlab = "Promotion Used", main = "D: Promotion (+$20.01)")

dev.copy(png, "figures/fig2_scatterplots.png", width = 2200, height = 1700, res = 210)
dev.off()

# ---- Figure 3: distributions ----
par(mfrow = c(2,3), mar = c(4.2,4.2,2.6,1))
hist(mkt$PurchaseAmount, breaks = 45, col = "#7FA8D4", border = "white",
     prob = TRUE, main = "Purchase Amount", xlab = "$")
lines(density(mkt$PurchaseAmount), col = "red", lwd = 2.5)

hist(mkt$Income, breaks = 45, col = "#7FA8D4", border = "white",
     prob = TRUE, main = "Income", xlab = "$")
lines(density(mkt$Income), col = "red", lwd = 2.5)

hist(mkt$PagesViewed, breaks = 19, col = "#7FA8D4", border = "white",
     main = "Pages Viewed", xlab = "Pages")

hist(mkt$WebsiteVisits, breaks = 24, col = "#7FA8D4", border = "white",
     main = "Website Visits", xlab = "Visits")

boxplot(PurchaseAmount ~ Region, mkt, col = "#A8D4A8", main = "By Region", ylab = "$")
boxplot(PurchaseAmount ~ Gender, mkt, col = "#D4C4A8", main = "By Gender", ylab = "$")

dev.copy(png, "figures/fig3_distributions.png", width = 2200, height = 1500, res = 210)
dev.off()

# ---- 3. MODEL DEVELOPMENT (PART A, STEP 2) ---------------------------------

# Model 1: baseline, single strongest predictor
m1 <- lm(PurchaseAmount ~ Income, mkt)
summary(m1); confint(m1)

# Model 2: multiple regression, the four predictors with real signal
m2 <- lm(PurchaseAmount ~ Income + PromoUsed + PagesViewed + WebsiteVisits, mkt)
summary(m2); confint(m2)

# Model 3: alternative form, Income x PromoUsed interaction
m3 <- lm(PurchaseAmount ~ Income * PromoUsed + PagesViewed + WebsiteVisits, mkt)
summary(m3); confint(m3)

# Formal test: does the interaction earn its degree of freedom?
anova(m2, m3)   # F = 0.800, p = 0.371 -> it does not


# ---- 3b. JUSTIFYING THE MODEL FORM -----------------------------------------

# Confirm the 8 remaining variables carry no signal (joint nested F-test)
m_all <- lm(PurchaseAmount ~ Age + Gender + Income + Region + WebsiteVisits +
              TimeOnSite + PagesViewed + AdImpressions + Clicks + EmailOpens +
              PromoUsed + SatisfactionScore + Churn, mkt)
anova(m2, m_all)   # F = 1.700, p = 0.067 -> retain the parsimonious Model 2

# Box-Cox: is a transformation of the response warranted?
bc  <- boxcox(m2, lambda = seq(0.5, 1.5, 0.01), plotit = FALSE)
lam <- bc$x[which.max(bc$y)]                                     # 1.00
range(bc$x[bc$y > max(bc$y) - qchisq(.95, 1)/2])                # [0.95, 1.06]
# CI contains 1, so the untransformed response is correct.

# Alternative specifications, all benchmarked against Model 2
cands <- list(
  m3a = lm(PurchaseAmount ~ Income + I(Income^2) + PromoUsed + PagesViewed + WebsiteVisits, mkt),
  m3b = lm(PurchaseAmount ~ Income * PromoUsed + PagesViewed + WebsiteVisits, mkt),
  m3c = lm(PurchaseAmount ~ log(Income) + PromoUsed + PagesViewed + WebsiteVisits, mkt),
  m3e = lm(PurchaseAmount ~ (Income + PromoUsed + PagesViewed + WebsiteVisits)^2, mkt),
  m3f = lm(PurchaseAmount ~ Income + PromoUsed + PagesViewed * WebsiteVisits, mkt))
round(t(sapply(cands, function(m) c(adjR2 = summary(m)$adj.r.squared,
                                    AIC = AIC(m), BIC = BIC(m),
                                    RSE = summary(m)$sigma))), 4)
c(adjR2 = summary(m2)$adj.r.squared, AIC = AIC(m2), BIC = BIC(m2), RSE = summary(m2)$sigma)

# A log-response model actively destroys assumptions that currently hold
m3d <- lm(log(PurchaseAmount) ~ Income + PromoUsed + PagesViewed + WebsiteVisits, mkt)
shapiro.test(residuals(m3d))$p.value   # ~0, normality broken
bptest(m3d)$p.value                    # ~0, heteroscedasticity introduced

# Exhaustive two-way interaction search, none significant
vars  <- c("Income","PromoUsed","PagesViewed","WebsiteVisits")
combs <- combn(vars, 2, simplify = FALSE)
t(sapply(combs, function(p) {
  m <- update(m2, paste0(". ~ . + ", p[1], ":", p[2]))
  a <- anova(m2, m)
  c(F = a$F[2], p = a$"Pr(>F)"[2], adjR2 = summary(m)$adj.r.squared)
}))

# ---- 4. DIAGNOSTIC TESTING (PART B) ----------------------------------------

vif(m2)              # all ~1.00, no multicollinearity
bptest(m2)           # BP = 2.380, p = 0.666, homoscedastic
shapiro.test(residuals(m2))   # W = 0.9997, p = 0.717, residuals normal
resettest(m2)        # p = 0.795, functional form correctly specified
dwtest(m2)           # DW = 2.013, p = 0.679, no autocorrelation

# Residual shape
r <- residuals(m2)
mean((r - mean(r))^3) / sd(r)^3   # skew  ~ 0.0004
mean((r - mean(r))^4) / sd(r)^4   # kurt  ~ 2.944

# Influence
cd  <- cooks.distance(m2)
max(cd)                    # 0.0038, far below the cutoff of 1
sum(cd > 4/nrow(mkt))      # 255 flagged by the lenient 4/n rule
sum(cd > 0.5); sum(cd > 1) # 0 and 0
sum(abs(rstudent(m2)) > 3) # 8 of 5000

# Sensitivity check: refit without every flagged point
m_ex <- lm(PurchaseAmount ~ Income + PromoUsed + PagesViewed + WebsiteVisits,
           mkt[cd <= 4/nrow(mkt), ])
round(100 * (coef(m_ex) - coef(m2)) / coef(m2), 3)  # slopes move under 1.5%


# ---- Figure 4: diagnostic panel ----
par(mfrow = c(2,2), mar = c(4.4,4.4,2.8,1))
plot(m2, which = 1, pch = 16, col = rgb(0,0,.6,.12))
plot(m2, which = 2, pch = 16, col = rgb(0,0,.6,.12))
plot(m2, which = 3, pch = 16, col = rgb(0,0,.6,.12))
plot(cd, type = "h", col = "steelblue", ylab = "Cooks Distance",
     xlab = "Observation", main = "Cooks Distance")
abline(h = 4/nrow(mkt), col = "red", lty = 2, lwd = 2)
legend("topright", "4/n threshold", col = "red", lty = 2, bty = "n", cex = .85)

dev.copy(png, "figures/fig4_diagnostics.png", width = 2200, height = 1700, res = 210)
dev.off()

# ---- Figure 5: component + residual plots ----
# Smoothers are fitted only to the continuous terms. Applying a LOWESS
# smoother to the binary PromoUsed produces singularity warnings.
par(mfrow = c(2,2), mar = c(4.4,4.4,3,1))
crPlot(m2, "Income",        col = rgb(0,0,.6,.10), col.lines = c("red","green3"), pch = 16, smooth = TRUE)
crPlot(m2, "PagesViewed",   col = rgb(0,0,.6,.10), col.lines = c("red","green3"), pch = 16, smooth = TRUE)
crPlot(m2, "WebsiteVisits", col = rgb(0,0,.6,.10), col.lines = c("red","green3"), pch = 16, smooth = TRUE)
crPlot(m2, "PromoUsed",     col = rgb(0,0,.6,.10), col.lines = "red", pch = 16, smooth = FALSE)

dev.copy(png, "figures/fig5_crplots.png", width = 2200, height = 1600, res = 210)
dev.off()

# ---- 5. VALIDATION AND EFFECT SIZES ----------------------------------------

# 10-fold cross-validation, the decisive out-of-sample comparison
kfold <- function(form, data, K = 10) {
  idx <- sample(rep(1:K, length.out = nrow(data)))
  sqrt(mean(sapply(1:K, function(k) {
    tr <- data[idx != k, ]; te <- data[idx == k, ]
    mean((te$PurchaseAmount - predict(lm(form, tr), te))^2)
  })))
}
forms <- list(
  "Model 1"        = PurchaseAmount ~ Income,
  "Model 2"        = PurchaseAmount ~ Income + PromoUsed + PagesViewed + WebsiteVisits,
  "Model 3"        = PurchaseAmount ~ Income * PromoUsed + PagesViewed + WebsiteVisits,
  "All 2-way int." = PurchaseAmount ~ (Income + PromoUsed + PagesViewed + WebsiteVisits)^2,
  "log(Income)"    = PurchaseAmount ~ log(Income) + PromoUsed + PagesViewed + WebsiteVisits)
round(sort(sapply(forms, kfold, data = mkt)), 4)

# Standardized coefficients: importance on a common scale
z  <- as.data.frame(scale(mkt[, c("PurchaseAmount","Income","PromoUsed",
                                  "PagesViewed","WebsiteVisits")]))
mz <- lm(PurchaseAmount ~ Income + PromoUsed + PagesViewed + WebsiteVisits, z)
round(sort(abs(coef(mz)[-1]), decreasing = TRUE), 4)

# Partial R-squared: unique variance explained by each predictor
for (v in c("Income","PromoUsed","PagesViewed","WebsiteVisits")) {
  red <- update(m2, paste0(". ~ . - ", v))
  cat(sprintf("%-14s partial R2 = %.4f | drop in R2 = %.4f\n", v,
              (sum(residuals(red)^2) - sum(residuals(m2)^2)) / sum(residuals(red)^2),
              summary(m2)$r.squared - summary(red)$r.squared))
}

# Translating coefficients into business quantities
b <- coef(m2); mn <- mean(mkt$PurchaseAmount)
b["Income"] * 10000         # dollar effect of +$10k income
b["PromoUsed"]                  # promotional lift
100 * b["PromoUsed"] / mn      # lift as a percentage of the average basket
b["PagesViewed"] * 5           # effect of five additional pages
b["WebsiteVisits"] * 4         # effect of four additional visits

# ---- 6. SESSION INFO -------------------------------------------------------
sessionInfo()
# =============================================================================
# END OF SCRIPT
# =============================================================================