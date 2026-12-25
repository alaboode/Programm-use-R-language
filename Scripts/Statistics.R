# File: Statistics.R
# Role: Exploratory Statistical Analysis & Pre-Modeling Diagnostics
# ==============================================================================

if (!require("tidyverse")) install.packages("tidyverse")
if (!require("psych")) install.packages("psych")
library(tidyverse)
library(psych)

# 1. قراءة البيانات النظيفة القادمة من ملف Data_Cleaning.R
# تأكد من مطابقة اسم الملف مع زميلك المسؤول عن التنظيف
data_path <- "cleaned_data.csv" 
df <- if (file.exists(data_path)) read.csv(data_path) else iris

# فصل الأعمدة الرقمية والفئوية
num_df <- df %>% select(where(is.numeric))
cat_df <- df %>% select(where(is.factor), where(is.character))

# 2. الإحصاء الوصفي الشامل (مقاييس النزعة المركزية والتشتت والشكل)
desc_table <- psych::describe(num_df) %>%
  as.data.frame() %>%
  select(n, mean, sd, median, min, max, range, skew, kurtosis) %>%
  round(3)

cat("\n=== 1. Descriptive Statistics Summary ===\n")
print(desc_table)

# حفظ الجدول الإحصائي كملف CSV لاستخدامه في التقرير النهائي
dir.create("Outputs", showWarnings = FALSE)
write.csv(desc_table, "Outputs/statistical_summary.csv", row.names = TRUE)

# 3. فحص القيم المتطرفة (Outliers Detection via IQR) - مهم جداً قبل K-Means
cat("\n=== 2. Outlier Count per Numeric Feature (IQR Method) ===\n")
outlier_counts <- sapply(num_df, function(x) {
  Q1 <- quantile(x, 0.25, na.rm = TRUE)
  Q3 <- quantile(x, 0.75, na.rm = TRUE)
  IQR_val <- Q3 - Q1
  sum(x < (Q1 - 1.5 * IQR_val) | x > (Q3 + 1.5 * IQR_val), na.rm = TRUE)
})
print(outlier_counts)

# 4. اختبار التوزيع الطبيعي (Shapiro-Wilk Test)
cat("\n=== 3. Normality Test (Shapiro-Wilk) ===\n")
normality <- sapply(num_df, function(x) {
  # أخذ عينة بحد أقصى 5000 صف لأن دالة shapiro.test تقبل حتى 5000 فقط
  sample_x <- if(length(x) > 5000) sample(x, 5000) else x
  round(shapiro.test(sample_x)$p.value, 4)
})
print(data.frame(Feature = names(normality), P_Value = normality, 
                 Normal_Dist = ifelse(normality > 0.05, "Yes", "No")))

# 5. الإحصاء الاستنتاجي: اختبار الفروق بين الفئات (ANOVA) لدعم Supervised ML
if (ncol(cat_df) > 0 && ncol(num_df) > 0) {
  target_cat <- names(cat_df)[1]
  target_num <- names(num_df)[1]
  
  cat(paste0("\n=== 4. One-Way ANOVA (", target_num, " across ", target_cat, ") ===\n"))
  aov_res <- aov(as.formula(paste(target_num, "~", target_cat)), data = df)
  print(summary(aov_res))
}

