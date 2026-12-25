# File: Visualization.R
# Role: Visual Exploration for Clustering & Classification Patterns
# ==============================================================================

if (!require("tidyverse")) install.packages("tidyverse")
if (!require("patchwork")) install.packages("patchwork")
if (!require("GGally")) install.packages("GGally")
library(tidyverse)
library(patchwork)
library(GGally)

# 1. تحميل البيانات النظيفة
data_path <- "cleaned_data.csv"
df <- if (file.exists(data_path)) read.csv(data_path) else iris

num_vars <- names(df %>% select(where(is.numeric)))
cat_vars <- names(df %>% select(where(is.factor), where(is.character)))

v1 <- num_vars[1]
v2 <- num_vars[2]
grp <- if (length(cat_vars) > 0) cat_vars[1] else NULL

dir.create("Outputs", showWarnings = FALSE)

# إعداد تنسيق موحد وأنيق
pro_theme <- theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5, size = 14),
    plot.subtitle = element_text(hjust = 0.5, color = "gray40", size = 10),
    legend.position = "bottom"
  )

# 2. رسم التوزيع (Density + Histogram)
p_dist <- ggplot(df, aes(x = .data[[v1]], fill = if (!is.null(grp)) .data[[grp]] else NULL)) +
  geom_histogram(aes(y = after_stat(density)), bins = 20, alpha = 0.5, position = "identity") +
  geom_density(alpha = 0.3, linewidth = 0.9) +
  labs(title = paste("Distribution of", v1), x = v1, y = "Density") +
  pro_theme

# 3. رسم الصندوق (Boxplot) لكشف القيم المتطرفة وتباين الفئات
p_box <- if (!is.null(grp)) {
  ggplot(df, aes(x = .data[[grp]], y = .data[[v1]], fill = .data[[grp]])) +
    geom_boxplot(alpha = 0.75, outlier.color = "red", outlier.size = 2) +
    labs(title = paste(v1, "by", grp), x = grp, y = v1) +
    pro_theme + theme(legend.position = "none")
} else {
  ggplot(df, aes(y = .data[[v1]])) +
    geom_boxplot(fill = "#3182BD", alpha = 0.75) +
    labs(title = paste("Boxplot of", v1), y = v1) + pro_theme
}

# 4. رسم الانتشار (Scatter Plot) لإظهار قابلية الفصل (Clusters / Classes)
p_scatter <- ggplot(df, aes(x = .data[[v1]], y = .data[[v2]], color = if (!is.null(grp)) .data[[grp]] else NULL)) +
  geom_point(size = 2.5, alpha = 0.8) +
  geom_smooth(method = "lm", se = FALSE, linetype = "dashed") +
  labs(title = paste("Cluster/Class Separation:", v1, "vs", v2), x = v1, y = v2) +
  pro_theme

# دمج الرسومات الثلاثة في لوحة واحدة (Dashboard)
dashboard <- (p_dist | p_box) / p_scatter
ggsave("Outputs/EDA_Dashboard.png", plot = dashboard, width = 12, height = 8, dpi = 300)

# 5. مصفوفة العلاقات الشاملة (Pair Plot) - مثالية لتوضيح K-Means و Supervised ML
# نأخذ أول 5 أعمدة رقمية كحد أقصى لضمان وضوح الرسمة
selected_num <- head(num_vars, 5)
pair_plot <- ggpairs(
  df,
  columns = selected_num,
  mapping = if (!is.null(grp)) aes(color = .data[[grp]], alpha = 0.6) else NULL,
  title = "Multivariate Feature Relationships"
) + theme_bw()

ggsave("Outputs/Pair_Relationships.png", plot = pair_plot, width = 12, height = 10, dpi = 300)
cat("\n[Saved] Outputs/EDA_Dashboard.png & Outputs/Pair_Relationships.png\n")

