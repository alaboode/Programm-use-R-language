# ============================================================
# Person 1 : Dataset & Data Cleaning
# Part A : Dataset Selection, Description, Reading & Exploration
# Course  : R Programming - 908302
# ============================================================

# ------------------------------------------------------------
# 1) Dataset Selection (اختيار مجموعة البيانات ومصدرها)
# ------------------------------------------------------------
# Dataset : Laptop Prices Dataset
# File    : Data/laptopData(in).csv
# Source  : Public laptop specifications & prices dataset (Kaggle - "Laptop Price").
# Goal    : Predict / analyse laptop price based on hardware specifications.
# Target variable (class)  : Company  (used for class-distribution analysis)
# Problem type             : Supervised learning (regression on Price / classification on Company)

# ------------------------------------------------------------
# 2) Read Data (قراءة ملف CSV باستخدام R)
# ------------------------------------------------------------
# Read the CSV file. Empty strings and "?" are treated as missing values (NA).
data_path <- "Data/laptopData(in).csv"

df <- read.csv(
  data_path,
  header           = TRUE,
  na.strings       = c("", " ", "NA", "?"),
  stringsAsFactors = FALSE,
  check.names      = FALSE
)

# Drop the redundant index column that comes from the CSV export.
if ("Unnamed: 0" %in% names(df)) {
  df[["Unnamed: 0"]] <- NULL
}

# ------------------------------------------------------------
# 3) Dataset Description (كتابة وصف البيانات)
# ------------------------------------------------------------
cat("================ DATASET DESCRIPTION ================\n")
cat("Dimensions (rows x cols):", nrow(df), "x", ncol(df), "\n\n")

cat("Column names:\n")
print(names(df))

cat("\nFirst rows of the dataset:\n")
print(head(df))

cat("\nStructure of the dataset:\n")
str(df)

cat("\nStatistical summary:\n")
print(summary(df))

# Short description of each variable:
# Company          : Laptop manufacturer (e.g. Apple, HP, Dell).
# TypeName         : Laptop category (Ultrabook, Notebook, Gaming, ...).
# Inches           : Screen size in inches (numeric).
# ScreenResolution : Screen resolution / panel type (text).
# Cpu              : Processor description (text).
# Ram              : Memory, stored as text with "GB" suffix (e.g. "8GB").
# Memory           : Storage, stored as text (e.g. "256GB SSD").
# Gpu              : Graphics card description (text).
# OpSys            : Operating system (Windows, macOS, Linux, No OS, ...).
# Weight           : Weight, stored as text with "kg" suffix (e.g. "1.37kg").
# Price            : Laptop price (numeric) - main response variable.

# ------------------------------------------------------------
# 4) Data Types (التأكد من أنواع المتغيرات)
# ------------------------------------------------------------
cat("\n================ DATA TYPES ================\n")
types_before <- sapply(df, class)
print(types_before)

# Convert the columns that store numbers as text into true numeric columns.
# Ram  : remove the "GB" unit, keep the number.
# Weight: remove the "kg" unit, keep the number.
if ("Ram" %in% names(df)) {
  df$Ram <- as.numeric(gsub("GB", "", df$Ram, ignore.case = TRUE))
}
if ("Weight" %in% names(df)) {
  df$Weight <- as.numeric(gsub("kg", "", df$Weight, ignore.case = TRUE))
}

# Make sure numeric columns are numeric.
for (col in c("Inches", "Price")) {
  if (col %in% names(df)) df[[col]] <- as.numeric(df[[col]])
}

# Convert the categorical (text) columns into factors.
cat_cols <- c("Company", "TypeName", "OpSys")
for (col in cat_cols) {
  if (col %in% names(df)) df[[col]] <- as.factor(df[[col]])
}

cat("\nData types after conversion:\n")
print(sapply(df, class))

# ------------------------------------------------------------
# 5) Class Distribution (تحليل توزيع الفئات)
# ------------------------------------------------------------
cat("\n================ CLASS DISTRIBUTION ================\n")

# Distribution of the main class variable: Company
cat("\nDistribution of 'Company':\n")
company_counts <- sort(table(df$Company), decreasing = TRUE)
print(company_counts)

cat("\nProportions of 'Company' (%):\n")
print(round(prop.table(company_counts) * 100, 2))

# Distribution of the laptop type.
if ("TypeName" %in% names(df)) {
  cat("\nDistribution of 'TypeName':\n")
  print(sort(table(df$TypeName), decreasing = TRUE))
}

# Distribution of the operating system.
if ("OpSys" %in% names(df)) {
  cat("\nDistribution of 'OpSys':\n")
  print(sort(table(df$OpSys), decreasing = TRUE))
}

# Simple bar chart for the class distribution of Company.
barplot(
  company_counts,
  main = "Class Distribution - Company",
  xlab = "Company",
  ylab = "Count",
  las  = 2,
  col  = "steelblue"
)

cat("\nData description & exploration completed.\n")
