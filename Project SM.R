# =====================================================================
#  פרויקט מודלים סטטיסטיים - Template_ProjectSMN.xlsx
#  שאלת המחקר: האם יש קשר בין סכום הרכישות במשחק (InAppPurchaseAmount)
#              לבין זמן המשחק הכולל של השחקן (TotalGameTime)?
#
#  הסקריפט מכסה:
#    חלק 1-2  טעינת הנתונים, בדיקות איכות והכנת משתנים
#    חלק 3    סטטיסטיקה תיאורית (הטבלה מ-A1)
#    חלק 4    רגרסיות פשוטות (A2): עמודות (1) ו-(2) בטבלה 1
#    חלק 5    דיאגנוסטיקה: גרפים, הטרוסקדסטיות, חריגים, שגיאות תקן עמידות
#    חלק 6    בדיקות עמידות לתוצאה (בלי חריגים, בלי אפסים, לוג, קטגוריות)
#    חלק 7    חלק B: רגרסיה מרובה עם משתני בקרה (Age, Device, FirstPurchase)
#    חלק 8    הרחבות: אינטראקציה, לוג, קטגוריות הוצאה, עמידות, "מה אי אפשר לשלול"
#    חלק 9    שמירת כל התוצרים לתיקייה output
#
#  איך מריצים: פותחים ב-RStudio, שמים את קובץ האקסל באותה תיקייה
#  (או Session > Set Working Directory > To Source File Location),
#  ואז Ctrl+A ואחריו Ctrl+Enter. או שורה-שורה עם Ctrl+Enter.
#
#  הערה: הפלט (כותרות, גרפים) באנגלית בכוונה, כדי שלא יהיו בעיות
#  קידוד בקונסולה. אם ההערות בעברית נראות משובשות:
#  File > Reopen with Encoding > UTF-8.
# =====================================================================


# ---------------------------------------------------------------------
# 0. חבילות
# ---------------------------------------------------------------------
# readxl   - קריאת קובצי אקסל
# ggplot2  - גרפים
# lmtest   - בדיקות (Breusch-Pagan) ו-coeftest
# sandwich - שגיאות תקן עמידות להטרוסקדסטיות (vcovHC)
# car      - VIF (בדיקת מולטיקולינאריות)
# writexl  - כתיבת קובצי אקסל
# broom    - הופך תוצאות מודל לטבלה מסודרת
pkgs <- c("readxl", "ggplot2", "lmtest", "sandwich", "car", "writexl", "broom")

# מתקין רק מה שחסר (פעם אחת, צריך אינטרנט), ואז טוען הכל
missing_pkgs <- pkgs[!sapply(pkgs, requireNamespace, quietly = TRUE)]
if (length(missing_pkgs) > 0) install.packages(missing_pkgs)
invisible(lapply(pkgs, library, character.only = TRUE))

# תיקיית התוצרים. showWarnings=FALSE = לא להתלונן אם כבר קיימת
out_dir <- "output"
dir.create(out_dir, showWarnings = FALSE)


# ---------------------------------------------------------------------
# 1. טעינת הנתונים ובדיקות איכות
# ---------------------------------------------------------------------
data_file <- "Template_ProjectSMN.xlsx"
# אם הקובץ לא נמצא בתיקיית העבודה, נפתח חלון לבחירת קובץ
if (!file.exists(data_file)) data_file <- file.choose()

# read_excel קורא את הגיליון הראשון. as.data.frame הופך ל-data.frame רגיל
df <- as.data.frame(read_excel(data_file))

str(df)                         # סוגי המשתנים ודוגמה לערכים
dim(df)                         # צפוי: 3024 שורות, 12 עמודות
colSums(is.na(df))              # חסרים בכל עמודה (Age, Gender, Country, Device, GameGenre: 60 כל אחד)
sum(duplicated(df$UserID))      # צפוי 0: כל שחקן מופיע פעם אחת

# בדיקה שזמן המשחק אכן מחושב מהמשתנים האחרים. הפער הצפוי הוא 0
# (עד שגיאת עיגול). זו הסיבה שאין להכניס SessionCount ו-AverageSessionLength
# כמשתני בקרה: הם מגדירים את y מתמטית ולא "מסבירים" אותו.
max(abs(df$SessionCount * df$AverageSessionLength - df$TotalGameTime))

# האפסים: 137 שחקנים עם סכום 0, אבל רק 136 עם "יום רכישה ראשונה" = 0.
# שחקן אחד (שורה 926) קנה ביום 25 בסכום 0 - רשומה חשודה. כדאי להזכיר בדוח.
sum(df$InAppPurchaseAmount == 0)
sum(df$FirstPurchaseDaysAfterInstall == 0)
df[df$InAppPurchaseAmount == 0 & df$FirstPurchaseDaysAfterInstall > 0,
   c("UserID", "InAppPurchaseAmount", "FirstPurchaseDaysAfterInstall", "TotalGameTime")]

# SpendingSegment נגזר ישירות מהסכום (Minnow עד 20$, Dolphin 20-500$, Whale מעל 500$)
# ולכן הוא לא משתנה בקרה לגיטימי: הוא פשוט x בצורה אחרת.
table(df$SpendingSegment)
tapply(df$InAppPurchaseAmount[df$InAppPurchaseAmount > 0],
       df$SpendingSegment[df$InAppPurchaseAmount > 0], range)

# הקשר בין הסכום לקבוצות: 25 שחקנים עם "אפס" הם Dolphin/Whale, כלומר כנראה חסר אצלהם ערך
table(df$SpendingSegment[df$InAppPurchaseAmount == 0])


# ---------------------------------------------------------------------
# 2. הכנת משתנים
# ---------------------------------------------------------------------
# Device כ-factor. הקטגוריה הראשונה ב-levels היא קטגוריית הייחוס (Android),
# ולכן המקדם של iOS יהיה "iOS לעומת Android".
df$Device <- factor(df$Device, levels = c("Android", "iOS"))
df$SpendingSegment <- factor(df$SpendingSegment, levels = c("Minnow", "Dolphin", "Whale"))

# משתנה דמי: 1 = אין רשומת רכישה (ביום הרכישה כתוב 0). חשוב ברגרסיה עם
# FirstPurchaseDaysAfterInstall: בלעדיו, "0" מתנהג כמו "קנה לפני יום 1", וזה לא נכון.
df$NoPurchaseRecord <- as.integer(df$FirstPurchaseDaysAfterInstall == 0)

# iOS כמשתנה 0/1 מספרי (נחוץ לזהות ה-OVB בחלק 7)
df$iOS <- as.integer(df$Device == "iOS")

# הסכום ביחידות של 100$: מקדם כמו 0.0003 לדולר קשה לקריאה,
# ו"דקות לכל 100$" קל יותר להצגה ולפרשנות
df$Amount100 <- df$InAppPurchaseAmount / 100

# log(1+x): הלוג של 0 לא מוגדר, ולכן מוסיפים 1. log1p(x) = log(1+x)
df$logAmount <- log1p(df$InAppPurchaseAmount)

# לוג של זמן המשחק (לבדיקת רגישות; y מוטה ימינה)
df$logTime <- log(df$TotalGameTime)

# סימון המוציאים הגדולים (מעל 500$) לבדיקת עמידות
df$HeavySpender <- as.integer(df$InAppPurchaseAmount > 500)

# מדגם לחלק B: רק שחקנים עם ערך בכל המשתנים. צפוי 2905
vars_B <- c("TotalGameTime", "InAppPurchaseAmount",
            "FirstPurchaseDaysAfterInstall", "Age", "Device")
df_b <- df[complete.cases(df[, vars_B]), ]
nrow(df_b)


# ---------------------------------------------------------------------
# 3. סטטיסטיקה תיאורית (משחזר את הטבלה מחלק A1)
# ---------------------------------------------------------------------
num_vars <- c("TotalGameTime", "InAppPurchaseAmount", "Age",
              "FirstPurchaseDaysAfterInstall")

desc <- data.frame(
  Variable = num_vars,
  N    = sapply(df[num_vars], function(v) sum(!is.na(v))),   # בלי חסרים
  Mean = sapply(df[num_vars], mean, na.rm = TRUE),
  SD   = sapply(df[num_vars], sd,   na.rm = TRUE),
  Min  = sapply(df[num_vars], min,  na.rm = TRUE),
  Max  = sapply(df[num_vars], max,  na.rm = TRUE),
  row.names = NULL
)
print(desc, digits = 5)

# חציון וכמה אחוזונים: הסכום מוטה מאוד (חציון ~11$, ממוצע ~98$)
quantile(df$InAppPurchaseAmount, c(.25, .5, .75, .9, .95, .99))
table(df$Device) / sum(!is.na(df$Device))      # אחוזי Android / iOS

# מטריצת מתאמים. שימו לב: כל המתאמים עם TotalGameTime קרובים ל-0
# (חוץ מ-SessionCount ו-AverageSessionLength, שמגדירים אותו)
round(cor(df[c("TotalGameTime", "InAppPurchaseAmount",
               "FirstPurchaseDaysAfterInstall", "Age")],
          use = "pairwise.complete.obs"), 3)


# ---------------------------------------------------------------------
# 4. חלק A2: רגרסיות פשוטות
# ---------------------------------------------------------------------
# lm(y ~ x, data) = OLS. הנוסחה: TotalGameTime = b0 + b1 * InAppPurchaseAmount
m1 <- lm(TotalGameTime ~ InAppPurchaseAmount, data = df)           # הרגרסיה הראשית
m2 <- lm(TotalGameTime ~ FirstPurchaseDaysAfterInstall, data = df) # הרגרסיה הנוספת

summary(m1)    # מקדמים, שגיאות תקן, t, p-value, R^2, F
confint(m1)    # רווחי סמך 95% (צפוי בערך [-0.0084, 0.0091])
summary(m2)
confint(m2)

# פונקציית עזר: שורה אחת עם מקדם אחד מתוך מודל (אומדן, שגיאת תקן, p, רווח סמך, R^2)
get_row <- function(model, term, label) {
  s  <- coef(summary(model))
  ci <- confint(model)
  data.frame(Model    = label,
             Term     = term,
             Estimate = unname(s[term, "Estimate"]),
             SE       = unname(s[term, "Std. Error"]),
             p_value  = unname(s[term, "Pr(>|t|)"]),
             CI_low   = unname(ci[term, 1]),
             CI_high  = unname(ci[term, 2]),
             R2       = summary(model)$r.squared,
             Adj_R2   = summary(model)$adj.r.squared,
             N        = nobs(model),
             row.names = NULL)
}

table1 <- rbind(
  get_row(m1, "InAppPurchaseAmount",           "(1) Main"),
  get_row(m2, "FirstPurchaseDaysAfterInstall", "(2) Additional")
)
print(table1, digits = 4)

# פרשנות מעשית: מה זה 100$ בדקות? (המקדם כפול 100, וגם הקצה העליון של הרווח)
b1  <- coef(m1)["InAppPurchaseAmount"]
ci1 <- confint(m1)["InAppPurchaseAmount", ]
cat("Slope per $100:", round(100 * b1, 3), "minutes\n")
cat("95% CI per $100:", round(100 * ci1, 3), "minutes\n")

# אותו דבר ישירות מהמודל: כשהסכום ביחידות של 100$, המקדם הוא כבר "דקות לכל 100$"
# (אותה רגרסיה בדיוק, רק עם קנה מידה אחר ל-x. ה-p-value וה-R^2 לא משתנים)
m1_100 <- lm(TotalGameTime ~ Amount100, data = df)
coef(summary(m1_100))["Amount100", ]
confint(m1_100)["Amount100", ]


# ---------------------------------------------------------------------
# 5. דיאגנוסטיקה של הרגרסיה הראשית
# ---------------------------------------------------------------------
df$fitted_m1 <- fitted(m1)       # ערכים חזויים
df$resid_m1  <- resid(m1)        # שאריות = y בפועל פחות y חזוי

# 5א. פיזור עם קו הרגרסיה. alpha = שקיפות, כי הרבה נקודות צפופות ליד 0
p_scatter <- ggplot(df, aes(InAppPurchaseAmount, TotalGameTime)) +
  geom_point(alpha = 0.25, colour = "#2b5797") +
  geom_smooth(method = "lm", se = TRUE, colour = "#c0392b") +
  labs(x = "In-app purchase amount (USD)", y = "Total game time (minutes)",
       title = "Game time vs purchases") +
  theme_bw()
p_scatter

# 5ב. אותו גרף עם ציר x בלוג: מפזר את הנקודות הצפופות ליד 0
p_scatter_log <- ggplot(df, aes(logAmount, TotalGameTime)) +
  geom_point(alpha = 0.25, colour = "#2b5797") +
  geom_smooth(method = "lm", se = TRUE, colour = "#c0392b") +
  labs(x = "log(1 + purchase amount)", y = "Total game time (minutes)",
       title = "Game time vs log purchases") +
  theme_bw()
p_scatter_log

# 5ג. שאריות מול x. ברגרסיה פשוטה "שאריות מול ערכים חזויים" זה אותו גרף בדיוק
# (החזוי הוא פונקציה ליניארית של x), ולכן מספיק גרף אחד.
p_resid <- ggplot(df, aes(InAppPurchaseAmount, resid_m1)) +
  geom_point(alpha = 0.25, colour = "#2b5797") +
  geom_hline(yintercept = 0, colour = "#c0392b") +
  labs(x = "In-app purchase amount (USD)", y = "Residuals (minutes)",
       title = "Residuals vs x") +
  theme_bw()
p_resid

# 5ד. התפלגות השאריות: היסטוגרמה (הם מוטות ימינה, כי זמן לא יכול להיות שלילי)
p_hist <- ggplot(df, aes(resid_m1)) +
  geom_histogram(bins = 40, fill = "#2b5797", colour = "white") +
  labs(x = "Residuals (minutes)", y = "Count", title = "Residual distribution") +
  theme_bw()
p_hist

# 5ה. ארבעת הגרפים הסטנדרטיים של R (שאריות, QQ, scale-location, leverage)
par(mfrow = c(2, 2)); plot(m1); par(mfrow = c(1, 1))

# 5ו. הטרוסקדסטיות. H0 של Breusch-Pagan = שונות קבועה. p גדול = אין עדות להפרה
bptest(m1)
# סטיית תקן של השאריות לפי קבוצה (עד 500$ מול מעל 500$)
tapply(df$resid_m1, df$HeavySpender, sd)

# 5ז. שגיאות תקן עמידות (HC3): נכונות גם אם יש הטרוסקדסטיות.
# מדווחים אותן לצד הרגילות. אם הן דומות, המסקנה לא תלויה בהנחה.
coeftest(m1, vcov = vcovHC(m1, type = "HC3"))
coefci(m1,   vcov = vcovHC(m1, type = "HC3"))

# 5ח. נקודות משפיעות: Cook's distance ו-leverage
cd <- cooks.distance(m1)
head(sort(cd, decreasing = TRUE), 5)     # 5 המשפיעות ביותר
sum(cd > 4 / nrow(df))                   # כמה עוברות את כלל האצבע 4/n
head(sort(hatvalues(m1), decreasing = TRUE), 5)   # leverage: המוציאים הגדולים


# ---------------------------------------------------------------------
# 6. בדיקות עמידות לרגרסיות הפשוטות
# ---------------------------------------------------------------------
# 6א. בלי המוציאים הגדולים (מעל 500$). בדוח: שיפוע -0.017, p = 0.428
m1_noheavy <- lm(TotalGameTime ~ InAppPurchaseAmount, data = subset(df, HeavySpender == 0))
get_row(m1_noheavy, "InAppPurchaseAmount", "Drop spenders > $500")

# 6ב. רק שחקנים עם רשומת רכישה (2888). בדוח: p = 0.934 ו-p = 0.307
df_rec <- subset(df, NoPurchaseRecord == 0)
m1_rec <- lm(TotalGameTime ~ InAppPurchaseAmount,           data = df_rec)
m2_rec <- lm(TotalGameTime ~ FirstPurchaseDaysAfterInstall, data = df_rec)
rbind(get_row(m1_rec, "InAppPurchaseAmount",           "Only players with a purchase record (x)"),
      get_row(m2_rec, "FirstPurchaseDaysAfterInstall", "Only players with a purchase record (z)"))

# 6ג. טרנספורמציית לוג על x. בדוח: שיפוע -0.84, p = 0.508
m_log <- lm(TotalGameTime ~ logAmount, data = df)
get_row(m_log, "logAmount", "log(1 + amount)")
# פרשנות: עלייה של 10% ב-(1+x) קשורה לשינוי של b * log(1.1) דקות
coef(m_log)["logAmount"] * log(1.1)

# 6ד. לוג על y (זמן המשחק מוטה ימינה). המקדם ב-% בקירוב: 100 * b לכל דולר
m_logy <- lm(logTime ~ InAppPurchaseAmount, data = df)
get_row(m_logy, "InAppPurchaseAmount", "log(TotalGameTime) on amount")
m_logy_log <- lm(logTime ~ logAmount, data = df)
get_row(m_logy_log, "logAmount", "log(TotalGameTime) on log(1+amount)")

# 6ה. קטגוריות הוצאה (Minnow / Dolphin / Whale) כמשתנה הסבר. משווה ממוצעי זמן בין הקבוצות
m_seg <- lm(TotalGameTime ~ SpendingSegment, data = df)
summary(m_seg)
anova(m_seg)                                  # F-test: האם הממוצעים שונים?
tapply(df$TotalGameTime, df$SpendingSegment, mean)

p_box <- ggplot(df, aes(SpendingSegment, TotalGameTime)) +
  geom_boxplot(fill = "#d6e4f5", outlier.alpha = 0.3) +
  labs(x = "Spending segment", y = "Total game time (minutes)",
       title = "Game time by spending segment") +
  theme_bw()
p_box


# ---------------------------------------------------------------------
# 7. חלק B: רגרסיה מרובה
# ---------------------------------------------------------------------
# כל המודלים כאן על אותו מדגם (df_b, 2905 שחקנים), כדי שההשוואה בין
# המקדמים תהיה הוגנת. אם משווים מודל על 3024 למודל על 2905, חלק מהשינוי
# במקדם נובע מהשינוי במדגם ולא מהוספת המשתנים.

# מודל 0: רגרסיה פשוטה על מדגם B (נקודת ההשוואה)
b0 <- lm(TotalGameTime ~ InAppPurchaseAmount, data = df_b)

# מודל 1: + יום רכישה ראשונה + משתנה "אין רכישה"
b1 <- lm(TotalGameTime ~ InAppPurchaseAmount +
           FirstPurchaseDaysAfterInstall + NoPurchaseRecord, data = df_b)

# מודל 2: + גיל
b2 <- update(b1, . ~ . + Age)          # update מוסיף משתנה למודל קיים

# מודל 3 (המלא): + מכשיר (iOS מול Android)
b3 <- update(b2, . ~ . + Device)

summary(b3)
confint(b3)

# טבלת השוואה: איך המקדם של InAppPurchaseAmount (β1) משתנה כשמוסיפים בקרות
tableB <- rbind(
  get_row(b0, "InAppPurchaseAmount", "(0) Simple, same sample"),
  get_row(b1, "InAppPurchaseAmount", "(1) + FirstPurchase days"),
  get_row(b2, "InAppPurchaseAmount", "(2) + Age"),
  get_row(b3, "InAppPurchaseAmount", "(3) + Device (full)")
)
print(tableB, digits = 4)

# מבחן F משותף: האם כל הבקרות יחד מסבירות משהו? (השוואת מודל מלא למצומצם)
# H0: כל המקדמים של הבקרות = 0. p גדול = הבקרות לא תורמות
anova(b0, b3)

# מולטיקולינאריות: VIF מעל ~5 (או 10) זו בעיה. כאן צפוי קרוב ל-1
vif(b3)

# שגיאות תקן עמידות למודל המלא
coeftest(b3, vcov = vcovHC(b3, type = "HC3"))

# נוסחת ההטיה של משתנה מושמט (OVB): β_קצר = β_ארוך + Σ γ_k * δ_k
#   γ_k = המקדם של בקרה k במודל המלא
#   δ_k = המקדם של x ברגרסיה של בקרה k על x בלבד
# ההפרש בין הרגרסיה הפשוטה למלאה (על אותו מדגם) שווה בדיוק לסכום הזה.
# זה מראה לכם *אילו* בקרות גרמו לשינוי ב-β1, ואפשר לצטט בדוח.
fm <- lm(TotalGameTime ~ InAppPurchaseAmount + FirstPurchaseDaysAfterInstall +
           NoPurchaseRecord + Age + iOS, data = df_b)   # אותו מודל כמו b3, עם iOS מספרי
ctrls <- c("FirstPurchaseDaysAfterInstall", "NoPurchaseRecord", "Age", "iOS")
ovb <- data.frame(
  Control = ctrls,
  gamma = unname(coef(fm)[ctrls]),
  delta = sapply(ctrls, function(z)
    coef(lm(reformulate("InAppPurchaseAmount", response = z), data = df_b))[["InAppPurchaseAmount"]])
)
ovb$contribution <- ovb$gamma * ovb$delta
print(ovb, digits = 4)
cat("Short - Long =", coef(b0)["InAppPurchaseAmount"] - coef(fm)["InAppPurchaseAmount"], "\n")
cat("Sum of contributions =", sum(ovb$contribution), "\n")    # אותו מספר


# ---------------------------------------------------------------------
# 8. הרחבות (לפי הזמן והעניין)
# ---------------------------------------------------------------------
# 8א. אינטראקציה: האם הקשר בין הוצאה לזמן שונה ב-iOS ו-Android?
# המקדם של InAppPurchaseAmount:DeviceiOS = ההפרש בין השיפועים
b_int <- update(b3, . ~ . + InAppPurchaseAmount:Device)
summary(b_int)$coefficients["InAppPurchaseAmount:DeviceiOS", ]

# 8ב. המודל המלא עם לוג של הסכום
b_log <- lm(TotalGameTime ~ logAmount + FirstPurchaseDaysAfterInstall +
              NoPurchaseRecord + Age + Device, data = df_b)
get_row(b_log, "logAmount", "Full model, log(1 + amount)")

# 8ג. המודל המלא עם קטגוריות ההוצאה במקום הסכום הרציף.
# (לא מכניסים יחד את הסכום ואת הקטגוריות: הקטגוריות נגזרות מהסכום)
b_seg <- lm(TotalGameTime ~ SpendingSegment + FirstPurchaseDaysAfterInstall +
              NoPurchaseRecord + Age + Device, data = df_b)
summary(b_seg)$coefficients[c("SpendingSegmentDolphin", "SpendingSegmentWhale"), ]

# 8ד. הגרסה של הבקרות בלבד: האם גיל/מכשיר/יום מסבירים משהו בזמן המשחק?
b_ctrl_only <- lm(TotalGameTime ~ FirstPurchaseDaysAfterInstall +
                    NoPurchaseRecord + Age + Device, data = df_b)
summary(b_ctrl_only)$adj.r.squared

# 8ה. עמידות של המודל המלא: (i) בלי מוציאים גדולים, (ii) רק שחקנים עם רשומת רכישה.
# במדגם (ii) NoPurchaseRecord קבוע (תמיד 0), ולכן מוציאים אותו מהנוסחה.
b3_noheavy <- lm(TotalGameTime ~ InAppPurchaseAmount + FirstPurchaseDaysAfterInstall +
                   NoPurchaseRecord + Age + Device,
                 data = subset(df_b, HeavySpender == 0))
b3_rec <- lm(TotalGameTime ~ InAppPurchaseAmount + FirstPurchaseDaysAfterInstall +
               Age + Device,
             data = subset(df_b, NoPurchaseRecord == 0))
robustB <- rbind(
  get_row(b3,         "InAppPurchaseAmount", "Full model, all (N=2905)"),
  get_row(b3_noheavy, "InAppPurchaseAmount", "Full model, drop spenders > $500"),
  get_row(b3_rec,     "InAppPurchaseAmount", "Full model, only players with a purchase record")
)
print(robustB, digits = 4)

# 8ו. "מה אי אפשר לשלול": תוצאה לא מובהקת היא לא "אין קשר". הרווח הסמך אומר
# איזה גודל אפקט עדיין מתיישב עם הנתונים. נבטא אותו בדקות לכל 100$
# ובדקות לשינוי של סטיית תקן אחת בהוצאה (~444$).
ci_b3 <- confint(b3)["InAppPurchaseAmount", ]
cat("Full model, per $100 (95% CI):", round(100 * ci_b3, 2), "minutes\n")
cat("Full model, per 1 SD of spending (95% CI):",
    round(sd(df_b$InAppPurchaseAmount) * ci_b3, 2), "minutes\n")
cat("Mean game time:", round(mean(df_b$TotalGameTime), 1), "minutes\n")


# ---------------------------------------------------------------------
# 9. שמירת תוצרים (ה-"Save As" של R, ראו גם ההסבר בדוח)
# ---------------------------------------------------------------------
# גרפים. ggsave שומר את הגרף האחרון או גרף שנתנו לו. dpi=300 לאיכות הדפסה
ggsave(file.path(out_dir, "fig1_scatter.png"),     p_scatter,     width = 7, height = 4, dpi = 300)
ggsave(file.path(out_dir, "fig2_scatter_log.png"), p_scatter_log, width = 7, height = 4, dpi = 300)
ggsave(file.path(out_dir, "fig3_residuals.png"),   p_resid,       width = 7, height = 4, dpi = 300)
ggsave(file.path(out_dir, "fig4_resid_hist.png"),  p_hist,        width = 7, height = 4, dpi = 300)
ggsave(file.path(out_dir, "fig5_boxplot.png"),     p_box,         width = 7, height = 4, dpi = 300)

# גרף של base R נשמר אחרת: פותחים קובץ, מציירים, סוגרים (dev.off)
png(file.path(out_dir, "fig6_lm_diagnostics.png"), width = 1800, height = 1800, res = 200)
par(mfrow = c(2, 2)); plot(m1); par(mfrow = c(1, 1))
dev.off()

# טבלאות לאקסל. write_xlsx מקבל רשימה בשם גיליון = שם הטבלה
write_xlsx(list(Descriptive = desc,
                Table1_simple = table1,
                TableB_beta1 = tableB,
                RobustB = robustB,
                OVB = ovb),
           file.path(out_dir, "results_tables.xlsx"))

# כל המקדמים של המודל המלא (עם רווחי סמך) ל-CSV. tidy מ-broom
write.csv(tidy(b3, conf.int = TRUE), file.path(out_dir, "model_B_full_coefficients.csv"),
          row.names = FALSE)

# נתונים נקיים (אחרי הוספת המשתנים החדשים). fileEncoding = "UTF-8" שומר שמות מדינות וכו' בקידוד תקין
write.csv(df,   file.path(out_dir, "data_clean.csv"),   row.names = FALSE, fileEncoding = "UTF-8")
write.csv(df_b, file.path(out_dir, "data_sampleB.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# שמירת אובייקטים של R (מודלים, נתונים) בצורה שמשחזרת אותם במדויק.
# טעינה בהמשך: models <- readRDS("output/models.rds")
saveRDS(list(m1 = m1, m2 = m2, b0 = b0, b1 = b1, b2 = b2, b3 = b3),
        file.path(out_dir, "models.rds"))

# סיכום הרגרסיה בטקסט (כדי להדביק בדוח או לשמור): capture.output תופס את מה שהיה מודפס
writeLines(capture.output(summary(m1), confint(m1), summary(b3), confint(b3)),
           file.path(out_dir, "regression_summaries.txt"))

# גרסאות החבילות, לשחזור (שימושי כשעובדים בקבוצה)
writeLines(capture.output(sessionInfo()), file.path(out_dir, "session_info.txt"))

cat("\nDone. Files saved in:", normalizePath(out_dir), "\n")


