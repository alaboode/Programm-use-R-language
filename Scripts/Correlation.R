# File: Correlation.R
# Role: Feature Correlation & Multicollinearity Check for ML Models
# ========================================================================

if (!require("tidyverse")) install.packages("tidyverse")
if (!require("corrplot")) install.packages("corrplot")
if (!require("Hmisc")) install.packages("Hmisc")
library(tidyverse)
library(corrplot)
library(Hmisc)

# 1. تحميل البيانات النظيفة
data_path <- "cleaned_data.csv"
df <- if (file.exists(data_path)) read.csv(data_path) else iris

num_df <- df %>% select(where(is.numeric))

# 2. حساب مصفوفة ارتباط بيرسون واختبار الدلالة الإحصائية
rcorr_obj <- Hmisc::rcorr(as.matrix(num_df), type = "pearson")
corr_matrix <- rcorr_obj$r
p_matrix <- rcorr_obj$P

cat("\n=== 1. Pearson Correlation Matrix ===\n")
print(round(corr_matrix, 3))

# 3. تحديد الأزواج ذات الارتباط القوي جداً (|r| > 0.80) لتنبيه فريق ML
cat("\n=== 2. High Multicollinearity Alert (|r| > 0.80) ===\n")
high_corr <- which(abs(corr_matrix) > 0.80 & upper.tri(corr_matrix), arr.ind = TRUE)
if (nrow(high_corr) > 0) {
  for (i in 1:nrow(high_corr)) {
    v1 <- rownames(corr_matrix)[high_corr[i, 1]]
    v2 <- colnames(corr_matrix)[high_corr[i, 2]]
    val <- round(corr_matrix[high_corr[i, 1], high_corr[i, 2]], 3)
    cat(sprintf("- Strong correlation between [%s] and [%s]: r = %s\n", v1, v2, val))
  }
} else {
  cat("No severe multicollinearity detected (all |r| <= 0.80).\n")
}

# 4. رسم وحفظ مصفوفة الارتباط في مجلد Outputs
dir.create("Outputs", showWarnings = FALSE)
png("Outputs/correlation_heatmap.png", width = 900, height = 900, res = 130)
corrplot(corr_matrix,
         method = "color",
         type = "upper",
         order = "hclust",
         addCoef.col = "black",
         number.cex = 0.85,
         tl.col = "black",
         tl.srt = 45,
         p.mat = p_matrix,
         sig.level = 0.05,
         insig = "blank",
         diag = FALSE,
         col = colorRampPalette(c("#2166AC", "#F7F7F7", "#B2182B"))(200),
         title = "Feature Correlation Matrix (Significant at p < 0.05)",
         mar = c(0, 0, 2, 0))
dev.off()
cat("\n[Saved] Outputs/correlation_heatmap.png\n")

