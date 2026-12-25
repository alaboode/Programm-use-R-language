# ==============================================================================
# File: Statistics.R
# Role: Statistical Analysis for Laptop Dataset
# ==============================================================================

if (!require("tidyverse")) install.packages("tidyverse")
if (!require("psych")) install.packages("psych")
library(tidyverse)
library(psych)

# 1. البحث التلقائي عن ملف البيانات (CSV) في المجلد الرئيسي أو مجلد Data
csv_files <- list.files(path = c(".", "..", "Data", "../Data"), pattern = "\\.csv$", full.names = TRUE)
# استبعاد ملفات المخرجات إن وجدت
csv_files <- csv_files[!grepl("statistical_summary", csv_files)]

if (length(csv_files) > 0) {
  # تفضيل الملف النظيف إن وجد، وإلا أخذ أول ملف CSV متاح
  clean_file <- csv_files[grepl("clean", csv_files, ignore.case = TRUE)]
  target_file <- if (length(clean_file) > 0) clean_file[1] else csv_files[1]
  cat("Loaded Dataset:", target_file, "\n")
  df <- read.csv(target_file)
} else {
  stop("No CSV dataset found! Please check the file path.")
}

# حذف عمود الترقيم الزائد (Unnamed: 0) إن وجد
df <- df %>% select(-matches("^Unnamed|^X$"))

# فصل الأعمدة الرقمية والفئوية
num_df <- df %>% select(where(is.numeric))
cat_df <- df %>% select(where(is.factor), where(is.character))

# 2. الإحصاء الوصفي الشامل
desc_table <- psych::describe(num_df) %>%
  as.data.frame() %>%
  select(n, mean, sd, median, min, max, range, skew, kurtosis) %>%
  round(3)

cat("\n=== 1. Descriptive Statistics (Numeric Features) ===\n")
print(desc_table)

dir.create("Outputs", showWarnings = FALSE)
write.csv(desc_table, "Outputs/statistical_summary.csv", row.names = TRUE)

# 3. الإحصاء الوصفي حسب الشركة أو نوع الجهاز (Company / TypeName)
group_col <- intersect(c("Company", "TypeName"), names(df))[1]
if (!is.na(group_col) && ncol(num_df) > 0) {
  cat(paste0("\n=== 2. Summary Statistics Grouped by ", group_col, " ===\n"))
  grouped_stats <- df %>%
    group_by(.data[[group_col]]) %>%
    summarise(
      Count = n(),
      across(where(is.numeric), list(
        Mean = ~round(mean(.x, na.rm = TRUE), 2),
        Median = ~round(median(.x, na.rm = TRUE), 2)
      ), .names = "{.col}_{.fn}")
    ) %>%
    arrange(desc(Count))
  print(head(grouped_stats, 10))
}

# 4. فحص القيم المتطرفة (Outliers) قبل النمذجة
cat("\n=== 3. Outlier Count per Numeric Feature (IQR Method) ===\n")
outlier_counts <- sapply(num_df, function(x) {
  Q1 <- quantile(x, 0.25, na.rm = TRUE)
  Q3 <- quantile(x, 0.75, na.rm = TRUE)
  IQR_val <- Q3 - Q1
  sum(x < (Q1 - 1.5 * IQR_val) | x > (Q3 + 1.5 * IQR_val), na.rm = TRUE)
})
print(outlier_counts)

# 5. اختبار التباين (ANOVA) لفحص اختلاف السعر أو الحجم باختلاف نوع اللابتوب
target_num <- if ("Price" %in% names(num_df)) "Price" else names(num_df)[1]
if (!is.na(group_col) && length(target_num) > 0) {
  cat(paste0("\n=== 4. One-Way ANOVA: ", target_num, " across ", group_col, " ===\n"))
  print(summary(aov(as.formula(paste(target_num, "~", group_col)), data = df)))
}
