library(zoo)

# 1. ربط البيانات وحفظ أسماء الدول جانباً
df2 <- Ratio_pauvreté
pays <- df2[[1]] 

# 2. تدوير المصفوفة (Transposition) وتصحيح الفاصلة العشرية الفرنسية قبل التحويل لأرقام
df2_trans <- as.data.frame(t(df2[, -1]))
df2_trans <- as.data.frame(lapply(df2_trans, function(x) {
  suppressWarnings(as.numeric(gsub(",", ".", as.character(x))))
}))
colnames(df2_trans) <- make.names(pays, unique = TRUE)

# 3. التقرير التشخيصي: حساب نسبة القيم المفقودة (%) لكل دولة بعد التدوير
taux_na <- round(colMeans(is.na(df2_trans)) * 100, 2)

rapport_df2 <- data.frame(
  Pays_Variable = names(taux_na),
  Valides = colSums(!is.na(df2_trans)),
  Manquantes = colSums(is.na(df2_trans)),
  Pourcentage_NA = taux_na,
  Decision = ifelse(taux_na > 30, "حذف المتغير (> 30%)", "تعويض القيم (5% - 30%)")
)
print(rapport_df2)

# 4. استبعاد المتغيرات (الدول) التي تتجاوز نسبة القيم المفقودة فيها 30%
df2_clean <- df2_trans[, taux_na <= 30, drop = FALSE]
cat("\nعدد الدول المتبقية للتعويض (<= 30% NA):", ncol(df2_clean), "\n")
print(names(df2_clean))

# 5. تطبيق طرق التعويض الخمس المقابلة لـ SPSS:
imp_moyenne <- as.data.frame(lapply(df2_clean, function(x) ifelse(is.na(x), mean(x, na.rm = TRUE), x)))
imp_adjacents <- as.data.frame(na.fill(na.approx(df2_clean, maxgap = 1, na.rm = FALSE), "extend"))
imp_mediane <- as.data.frame(lapply(df2_clean, function(x) ifelse(is.na(x), median(x, na.rm = TRUE), x)))
imp_interpolation <- as.data.frame(na.approx(df2_clean, na.rm = FALSE))
imp_tendance <- as.data.frame(lapply(df2_clean, function(y) {
  t <- seq_along(y)
  modele <- lm(y ~ t)
  ifelse(is.na(y), predict(modele, newdata = data.frame(t = t)), y)
}))

View(rapport_df2)
View(imp_tendance)

