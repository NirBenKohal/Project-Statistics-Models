# =============================================================================
# Statistical Modeling Project - Part A (A1 + A2)
# Mobile game in-app purchases: is spending related to total game time?
# Group: Nir Ben Kohal, Yotam Krispil, Itai Menes
#
# Data: Kaggle, "Mobile game in-app purchases dataset 2025"
#   https://www.kaggle.com/datasets/pratyushpuri/mobile-game-in-app-purchases-dataset-2025
# Preparation already done in Excel before this script (see report, A1 section 4):
#   - PaymentMethod and LastPurchaseDate columns removed.
#   - 136 players with empty purchase cells (no purchase): InAppPurchaseAmount = 0
#     and FirstPurchaseDaysAfterInstall = 0.
#   - +1 added to FirstPurchaseDaysAfterInstall for all other players
#     (1 = purchase on the installation day, 0 = no purchase).
#   - TotalGameTime = SessionCount * AverageSessionLength (minutes).
# =============================================================================

# ---- 0. Packages -------------------------------------------------------------
if (!requireNamespace("readxl", quietly = TRUE)) install.packages("readxl")
library(readxl)

if (!requireNamespace("ggplot2", quietly = TRUE)) install.packages("ggplot2")
library(ggplot2)

if (!requireNamespace("dplyr", quietly = TRUE)) install.packages("dplyr")
library(dplyr)


dir.create("figures", showWarnings = FALSE)

# ---- 1. Load data ------------------------------------------------------------
df <- read_excel("data/Template ProjectSMN.xlsx")
df <- as.data.frame(df)

cat("Observations (rows):", nrow(df), "\n")            # 3,024
str(df)

# Quick checks on the prepared data
cat("TotalGameTime = SessionCount * AverageSessionLength? max diff:",
    max(abs(df$SessionCount * df$AverageSessionLength - df$TotalGameTime)), "\n")
cat("Duplicate players:", sum(duplicated(df$UserID)), "\n")

# ---- 2. Missing values and observations after cleaning (A1) -----------------
vars_used <- c("TotalGameTime", "InAppPurchaseAmount",
               "FirstPurchaseDaysAfterInstall", "Age", "Device")
cat("\nMissing values per variable:\n")
print(colSums(is.na(df[, vars_used])))                 # Age 60, Device 60

n_A2 <- sum(complete.cases(df[, c("TotalGameTime", "InAppPurchaseAmount",
                                  "FirstPurchaseDaysAfterInstall")]))
n_all <- sum(complete.cases(df[, vars_used]))
cat("Players used in the A2 regressions:", n_A2, "\n")       # 3,024
cat("Players with a value in all planned variables:", n_all, "\n")  # 2,905

# Players who did not make a purchase
no_purchase <- df$FirstPurchaseDaysAfterInstall == 0
cat("Players who did not make a purchase (day = 0):", sum(no_purchase), "\n")      # 136
cat("Players with purchase amount 0:", sum(df$InAppPurchaseAmount == 0), "\n")     # 137
# The extra player has a recorded purchase of $0 (day of first purchase is not 0):
print(df[df$InAppPurchaseAmount == 0 & !no_purchase,
         c("UserID", "InAppPurchaseAmount", "FirstPurchaseDaysAfterInstall")])

# Impossible values check
cat("Any negative values?",
    any(df[, c("TotalGameTime", "InAppPurchaseAmount", "Age")] < 0, na.rm = TRUE), "\n")

# ---- 3. Summary statistics table (A1) ---------------------------------------
summ <- function(x) c(N = sum(!is.na(x)), Mean = mean(x, na.rm = TRUE),
                      SD = sd(x, na.rm = TRUE), Min = min(x, na.rm = TRUE),
                      Max = max(x, na.rm = TRUE))
summary_table <- t(sapply(df[, c("TotalGameTime", "InAppPurchaseAmount", "Age",
                                 "FirstPurchaseDaysAfterInstall")], summ))
cat("\nTable: summary statistics\n")
print(round(summary_table, 2))

cat("\nDevice (categorical):\n")
print(table(df$Device))
print(round(100 * prop.table(table(df$Device)), 1))      # Android 58.6%, iOS 41.4%

# ---- 4. Main regression (A2, Step 2) ----------------------------------------
# TotalGameTime_i = b0 + b1 * InAppPurchaseAmount_i + u_i
m1 <- lm(TotalGameTime ~ InAppPurchaseAmount, data = df)
summary(m1)
cat("95% CI:\n"); print(confint(m1))

b1 <- coef(m1)["InAppPurchaseAmount"]
cat("\nSlope:", format(round(b1, 4), scientific = FALSE), "minutes per dollar\n")
cat("Predicted difference for $100 more:", round(100 * b1, 2), "minutes\n")
cat("p-value:", round(summary(m1)$coefficients[2, 4], 3), "\n")
cat("R-squared:", signif(summary(m1)$r.squared, 2), "\n")


# ---- 5. Additional regression (A2, Step 3) ----------------------------------
# TotalGameTime_i = a0 + a1 * FirstPurchaseDaysAfterInstall_i + v_i
m2 <- lm(TotalGameTime ~ FirstPurchaseDaysAfterInstall, data = df)
summary(m2)
cat("95% CI:\n"); print(confint(m2))

# ---- 6. Table 1: both regressions in one table ------------------------------
# One column per model, SE in parentheses under each coefficient,
# blank cell when a predictor is not in the model, R2 and N at the bottom.
fmt_cell <- function(model, term, digits) {
  cf <- summary(model)$coefficients
  if (!term %in% rownames(cf)) return(c("", ""))
  c(formatC(cf[term, 1], format = "f", digits = digits),
    paste0("(", formatC(cf[term, 2], format = "f", digits = digits), ")"))
}
rows <- list(
  c("InAppPurchaseAmount (USD)", 4),
  c("FirstPurchaseDaysAfterInstall (days)", 4),
  c("(Intercept)", 2)
)
terms <- c("InAppPurchaseAmount", "FirstPurchaseDaysAfterInstall", "(Intercept)")
tab <- NULL
for (k in seq_along(terms)) {
  d <- as.numeric(rows[[k]][2])
  c1 <- fmt_cell(m1, terms[k], d); c2 <- fmt_cell(m2, terms[k], d)
  tab <- rbind(tab, c(rows[[k]][1], c1[1], c2[1]), c("", c1[2], c2[2]))
}
tab <- rbind(tab,
  c("R-squared", formatC(summary(m1)$r.squared, format = "f", digits = 6),
                 formatC(summary(m2)$r.squared, format = "f", digits = 6)),
  c("Observations", nobs(m1), nobs(m2)))
colnames(tab) <- c("Outcome: TotalGameTime (minutes)", "(1) Main", "(2) Additional")
cat("\nTable 1. Simple regressions of total game time\n")
print(noquote(tab), right = FALSE)
cat("Standard errors in parentheses.\n")
write.csv(tab, "figures/table1_regressions.csv", row.names = FALSE)

# ---- 7. Diagnostic plots (A2, Step 4) ---------------------------------------

# Figure 1: scatter plot with the regression line
p1 <- ggplot(df, aes(x = InAppPurchaseAmount, y = TotalGameTime)) +
  geom_point(color = "steelblue", alpha = 0.35) +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  labs(title = "All players",
       x = "In-app purchase amount (USD)",
       y = "Total game time (minutes)") +
  theme_minimal()

# Same plot, zoomed in on players who spent up to $20
p1_zoom <- p1 +
  coord_cartesian(xlim = c(0, 20)) +
  labs(title = "Zoom: up to $20")

# Show the plots
p1
p1_zoom

# Save the plots
ggsave("figures/fig1_scatter.png", p1, width = 8, height = 5, dpi = 220)
ggsave("figures/fig1_zoom.png", p1_zoom, width = 8, height = 5, dpi = 220)

# Figure 2: residuals vs fitted (a) and residuals vs x (b)
# Figure 2a: residuals vs. fitted values
p2 <- ggplot(df, aes(x = fitted(m1), y = resid(m1))) +
  geom_point(color = "steelblue", alpha = 0.35) +
  geom_hline(yintercept = 0, color = "red", linewidth = 1) +
  labs(title = "Residuals vs. fitted",
       x = "Fitted values (minutes)",
       y = "Residuals (minutes)") +
  theme_minimal()
p2
ggsave("figures/fig2_resid_fitted.png", p2, width = 8, height = 5, dpi = 220)


# Figure 2b: residuals vs. x
p3 <- ggplot(df, aes(x = InAppPurchaseAmount, y = resid(m1))) +   # changed: x
  geom_point(color = "steelblue", alpha = 0.35) +
  geom_hline(yintercept = 0, color = "red", linewidth = 1) +
  labs(title = "Residuals vs. x",                                 # changed: title
       x = "In-app purchase amount (USD)",                        # changed: axis name
       y = "Residuals (minutes)") +
  theme_minimal()
p3
ggsave("figures/fig2_resid_x.png", p3, width = 8, height = 5, dpi = 220)  # changed: file name

# Figure 2c: residuals vs. x, zoomed in on players who spent up to $20
p3_zoom <- p3 +
  coord_cartesian(xlim = c(0, 20)) +
  labs(title = "Residuals vs. x, up to $20")
p3_zoom
ggsave("figures/fig2_resid_zoom.png", p3_zoom, width = 8, height = 5, dpi = 220)

# Numbers used in the discussion of the plots
cat("\nMedian purchase amount:", round(median(df$InAppPurchaseAmount), 2), "\n")  # < $12
big <- df$InAppPurchaseAmount > 500
cat("Players who spent more than $500:", sum(big),
    "(", round(100 * mean(big), 1), "% )\n")                                      # 63 (2.1%)
m1_small <- lm(TotalGameTime ~ InAppPurchaseAmount, data = df[!big, ])
cat("Slope without them:", round(coef(m1_small)[2], 3),
    " p =", round(summary(m1_small)$coefficients[2, 4], 3), "\n")                 # -0.017, 0.428
cat("Residual SD, spent <= $500:", round(sd(resid(m1)[!big])), "minutes\n")        # 109
cat("Residual SD, spent > $500:", round(sd(resid(m1)[big])), "minutes\n")          # 118
cat("Residual range:", round(range(resid(m1))), "\n")                              # -191, 530
cat("Fitted values range:", round(range(fitted(m1)), 1), "\n")                     # 202-204
cat("Game time range:", range(df$TotalGameTime), "\n")                             # 11-732

# ---- 8. Optional transformation: log(1 + purchases) (A2, Step 5) ------------
# log(1 + x) because some players have a purchase amount of 0
df$log_purchase <- log(1 + df$InAppPurchaseAmount)
m3 <- lm(TotalGameTime ~ log_purchase, data = df)
summary(m3)
cat("95% CI:\n"); print(confint(m3))
cat("Effect of a 10% increase in (1 + purchases):",
    round(coef(m3)[2] * log(1.1), 2), "minutes\n")                                 # about -0.08

# Figure 3: total game time vs. log(1 + purchases)
p4 <- ggplot(df, aes(x = log_purchase, y = TotalGameTime)) +
  geom_point(color = "steelblue", alpha = 0.35) +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  labs(title = "Log transformation",
       x = "log(1 + in-app purchase amount)",
       y = "Total game time (minutes)") +
  theme_minimal()
p4
ggsave("figures/fig3_log.png", p4, width = 8, height = 5, dpi = 220)

# ---- 9. Robustness: only players who made a purchase (Limitations) ----------
buyers <- df[!no_purchase, ]
cat("\nPlayers who made a purchase:", nrow(buyers), "\n")                          # 2,888
r1 <- lm(TotalGameTime ~ InAppPurchaseAmount, data = buyers)
r2 <- lm(TotalGameTime ~ FirstPurchaseDaysAfterInstall, data = buyers)
cat("Main slope p-value:", round(summary(r1)$coefficients[2, 4], 3), "\n")         # 0.934
cat("Additional slope p-value:", round(summary(r2)$coefficients[2, 4], 3), "\n")   # 0.307

cat("\nDone. Figures and Table 1 are in the 'figures' folder.\n")


# ===== זום על השחקנים שהוציאו סכום נמוך =====
# מניח שכבר קיימים df (הנתונים) ו-m1 (הרגרסיה הפשוטה של y על x)

limit <- 20                         # הגבול העליון של הזום בדולרים. אפשר לשנות ל-50, 100 וכו'
small <- df$InAppPurchaseAmount <= limit
# וקטור TRUE/FALSE: TRUE לכל שחקן שהוציא עד הגבול

cat("Players up to $", limit, ":", sum(small),
    "(", round(100 * mean(small)), "% )\n")
# מדפיס כמה שחקנים בזום ואיזה אחוז הם מכלל השחקנים
# sum סופר את ה-TRUE, ו-mean נותן את השיעור שלהם

# ----- גרף 1: פיזור y מול x, כל השחקנים לעומת הזום -----
par(mfrow = c(1, 2))                # מחלק את חלון הגרף לשורה אחת ושתי עמודות

dir.create("figures", showWarnings = FALSE)   # יוצר את התיקייה אם היא לא קיימת
png("figures/fig1_zoom.png", width = 2200, height = 1000, res = 220)
# פותח קובץ תמונה: מעכשיו הציור נכנס אליו ולא למסך

plot(df$InAppPurchaseAmount, df$TotalGameTime,   # x על הציר האופקי, y על האנכי
     pch = 16, cex = 0.6,                        # נקודות מלאות וקטנות
     main = "(a) All players",                   # כותרת הגרף
     xlab = "In-app purchase amount (USD)",      # שם הציר האופקי
     ylab = "Total game time (minutes)")         # שם הציר האנכי
abline(m1, col = "red", lwd = 3)                 # מוסיף את קו הרגרסיה באדום ועבה

plot(df$InAppPurchaseAmount[small], df$TotalGameTime[small],
     # [small] משאיר רק את השחקנים שבזום
     pch = 16, cex = 0.6,
     main = paste0("(b) Zoom: up to $", limit), # paste0 מחבר טקסט ומספר לכותרת אחת
     xlab = "In-app purchase amount (USD)",
     ylab = "Total game time (minutes)")
abline(m1, col = "red", lwd = 3)    # אותו קו בדיוק מהרגרסיה על כל השחקנים, לא רגרסיה חדשה
dev.off()                                     # סוגר ושומר את הקובץ


# ----- גרף 2: שאריות מול x, כל השחקנים לעומת הזום -----
par(mfrow = c(1, 2))                # שוב שני גרפים זה לצד זה

dir.create("figures", showWarnings = FALSE)   # יוצר את התיקייה אם היא לא קיימת
png("figures/fig2_zoom.png", width = 2200, height = 1000, res = 220)
# פותח קובץ תמונה: מעכשיו הציור נכנס אליו ולא למסך

plot(df$InAppPurchaseAmount, resid(m1),          # resid(m1) מחזיר את השאריות של המודל
     pch = 16, cex = 0.6,
     main = "(a) Residuals vs. x",
     xlab = "In-app purchase amount (USD)",
     ylab = "Residuals (minutes)")
abline(h = 0, col = "red", lwd = 3) # קו אופקי ב-0: השאריות אמורות להתפזר סביבו באופן אחיד

plot(df$InAppPurchaseAmount[small], resid(m1)[small],
     # גם כאן מסננים את x ואת השאריות לאותם שחקנים
     pch = 16, cex = 0.6,
     main = paste0("(b) Zoom: up to $", limit),
     xlab = "In-app purchase amount (USD)",
     ylab = "Residuals (minutes)")
abline(h = 0, col = "red", lwd = 3)
dev.off()                                     # סוגר ושומר את הקובץ


par(mfrow = c(1, 1))                # מחזיר את החלון לגרף אחד, כדי שגרפים הבאים לא יתחלקו

