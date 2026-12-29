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
# Run once if needed: install.packages(c("readxl", "ggplot2", "dplyr"))
library(readxl)
library(ggplot2)
library(dplyr)

dir.create("figures", showWarnings = FALSE)

# ---- 1. Load data ------------------------------------------------------------
df <- read_excel("data/Template ProjectSMN.xlsx")
nrow(df)   # 3,024 players

# ---- 2. Missing values (A1) --------------------------------------------------
vars_used <- c("TotalGameTime", "InAppPurchaseAmount",
               "FirstPurchaseDaysAfterInstall", "Age", "Device")
colSums(is.na(df[, vars_used]))            # Age 60, Device 60
nrow(na.omit(df[, vars_used]))             # 2,905 complete players
sum(df$FirstPurchaseDaysAfterInstall == 0) # 136 without a purchase
sum(df$InAppPurchaseAmount == 0)           # 137 with amount 0

# ---- 3. Summary statistics (A1) ----------------------------------------------
summary(df[, vars_used])                   # mean, min, max
sd(df$TotalGameTime)
sd(df$InAppPurchaseAmount)
sd(df$FirstPurchaseDaysAfterInstall)
sd(df$Age, na.rm = TRUE)                   # ignore missing ages
prop.table(table(df$Device))               # Android 58.6%, iOS 41.4%

# ---- 4. Main regression (A2, Step 2) -----------------------------------------
m1 <- lm(TotalGameTime ~ InAppPurchaseAmount, data = df)
summary(m1)
confint(m1)   # 95% confidence interval

# ---- 5. Additional regression (A2, Step 3) -----------------------------------
m2 <- lm(TotalGameTime ~ FirstPurchaseDaysAfterInstall, data = df)
summary(m2)
confint(m2)

# ---- 6. Diagnostic plots (A2, Step 4) ---------------------------------------

# Figure 1: scatter plot with the regression line
p1 <- ggplot(df, aes(x = InAppPurchaseAmount, y = TotalGameTime)) +
  geom_point(color = "steelblue", alpha = 0.35) +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  labs(title = "All players",
       x = "In-app purchase amount (USD)",
       y = "Total game time (minutes)") +
  theme_minimal()

# Figure 1a: Same plot, zoomed in on players who spent up to $20
p1_zoom <- p1 +
  coord_cartesian(xlim = c(0, 20)) +
  labs(title = "Zoom: up to $20")

# Show the plots
p1
p1_zoom

# Save the plots
ggsave("figures/fig1_allplayers.png", p1, width = 8, height = 5, dpi = 220)
ggsave("figures/fig1a_allplayers_zoom.png", p1_zoom, width = 8, height = 5, dpi = 220)

# Figure 2: residuals vs. fitted values
p2 <- ggplot(df, aes(x = fitted(m1), y = resid(m1))) +
  geom_point(color = "steelblue", alpha = 0.35) +
  geom_hline(yintercept = 0, color = "red", linewidth = 1) +
  labs(title = "Residuals vs. fitted",
       x = "Fitted values (minutes)",
       y = "Residuals (minutes)") +
  theme_minimal()
p2
ggsave("figures/fig2_resid_fitted.png", p2, width = 8, height = 5, dpi = 220)


# Figure 2a: residuals vs. x
p3 <- ggplot(df, aes(x = InAppPurchaseAmount, y = resid(m1))) +   # changed: x
  geom_point(color = "steelblue", alpha = 0.35) +
  geom_hline(yintercept = 0, color = "red", linewidth = 1) +
  labs(title = "Residuals vs. x",                                 # changed: title
       x = "In-app purchase amount (USD)",                        # changed: axis name
       y = "Residuals (minutes)") +
  theme_minimal()
p3
ggsave("figures/fig2a_resid_x.png", p3, width = 8, height = 5, dpi = 220)  # changed: file name

# Figure 2b: residuals vs. x, zoomed in on players who spent up to $20
p3_zoom <- p3 +
  coord_cartesian(xlim = c(0, 20)) +
  labs(title = "Residuals vs. x, up to $20")
p3_zoom
ggsave("figures/fig2b_resid_x_zoom.png", p3_zoom, width = 8, height = 5, dpi = 220)

# Numbers used in the discussion of the plots
df$residual <- resid(m1)
small <- filter(df, InAppPurchaseAmount <= 20)
usual <- filter(df, InAppPurchaseAmount <= 500)
big   <- filter(df, InAppPurchaseAmount > 500)

nrow(small) / nrow(df)            # 85% of players
nrow(big)                         # 63 players
median(df$InAppPurchaseAmount)    # less than $12
sd(small$residual)                # 109
sd(usual$residual)                # 109
sd(big$residual)                  # 118
range(df$residual)                # -191 to 530
range(fitted(m1))                 # 202 to 204
summary(lm(TotalGameTime ~ InAppPurchaseAmount, data = usual)) # p = 0.428

# ---- 7. Optional transformation: log(1 + purchases) (A2, Step 5) ------------
# log(1 + x) because some players have a purchase amount of 0
df$log_purchase <- log(1 + df$InAppPurchaseAmount)
m3 <- lm(TotalGameTime ~ log_purchase, data = df)
summary(m3)
confint(m3)
coef(m3)[2] * log(1.1)   # 10% more spending: about -0.08 minutes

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

# ---- 8. Robustness: only players who made a purchase (Limitations) ----------
buyers <- filter(df, FirstPurchaseDaysAfterInstall > 0)
summary(lm(TotalGameTime ~ InAppPurchaseAmount, data = buyers))           # p = 0.934
summary(lm(TotalGameTime ~ FirstPurchaseDaysAfterInstall, data = buyers)) # p = 0.307
