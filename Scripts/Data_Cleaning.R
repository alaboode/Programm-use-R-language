# ============================================================
# Person 1 : Dataset & Data Cleaning
# Part B : Data Cleaning & Handling Missing Values
# Course  : R Programming - 908302
# ============================================================

# ------------------------------------------------------------
# 1) Read Data (قراءة ملف CSV باستخدام R)
# ------------------------------------------------------------
# Empty strings and "?" are treated as missing values (NA) while reading.
data_path <- "Data/laptopData(in).csv"

df <- read.csv(
  data_path,
  header           = TRUE,
  na.strings       = c("", " ", "NA", "?"),
  stringsAsFactors = FALSE,
  check.names      = FALSE
)

# Drop the redundant index column coming from the CSV export.
if ("Unnamed: 0" %in% names(df)) {
  df[["Unnamed: 0"]] <- NULL
}

cat("Rows before cleaning:", nrow(df), "\n")

# ------------------------------------------------------------
# 2) Fix data types so cleaning works on real numbers
# ------------------------------------------------------------
# Ram and Weight are stored as text with units ("8GB", "1.37kg").
if ("Ram" %in% names(df)) {
  df$Ram <- as.numeric(gsub("GB", "", df$Ram, ignore.case = TRUE))
}
if ("Weight" %in% names(df)) {
  df$Weight <- as.numeric(gsub("kg", "", df$Weight, ignore.case = TRUE))
}
for (col in c("Inches", "Price")) {
  if (col %in% names(df)) df[[col]] <- as.numeric(df[[col]])
}

# ------------------------------------------------------------
# 3) Inspect Missing Values (معالجة Missing Values)
# ------------------------------------------------------------
cat("\n============ MISSING VALUES (before) ============\n")
missing_per_col <- colSums(is.na(df))
print(missing_per_col)
cat("Total missing cells:", sum(missing_per_col), "\n")

# Remove rows that are completely empty (all columns are NA).
all_na_rows <- rowSums(is.na(df)) == ncol(df)
cat("\nCompletely empty rows removed:", sum(all_na_rows), "\n")
df <- df[!all_na_rows, ]

# ------------------------------------------------------------
# 4) Handle remaining Missing Values
#    - Numeric columns  : fill with the column median.
#    - Categorical cols : fill with the most frequent value (mode).
# ------------------------------------------------------------
get_mode <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) return(NA)
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}

for (col in names(df)) {
  if (is.numeric(df[[col]])) {
    med <- median(df[[col]], na.rm = TRUE)
    df[[col]][is.na(df[[col]])] <- med
  } else {
    mode_val <- get_mode(df[[col]])
    df[[col]][is.na(df[[col]])] <- mode_val
  }
}

# ------------------------------------------------------------
# 5) Remove duplicate rows
# ------------------------------------------------------------
dups <- sum(duplicated(df))
cat("\nDuplicate rows removed:", dups, "\n")
df <- df[!duplicated(df), ]

# ------------------------------------------------------------
# 6) Convert categorical columns to factors
# ------------------------------------------------------------
cat_cols <- c("Company", "TypeName", "OpSys")
for (col in cat_cols) {
  if (col %in% names(df)) df[[col]] <- as.factor(df[[col]])
}

# ------------------------------------------------------------
# 7) Final check
# ------------------------------------------------------------
cat("\n============ MISSING VALUES (after) ============\n")
print(colSums(is.na(df)))
cat("Total missing cells:", sum(is.na(df)), "\n")
cat("Rows after cleaning:", nrow(df), "\n")

cat("\nStructure of the cleaned dataset:\n")
str(df)

# Save the cleaned dataset for the next stages (analysis / ML).
output_path <- "Data/laptopData_clean.csv"
write.csv(df, output_path, row.names = FALSE)
cat("\nCleaned dataset saved to:", output_path, "\n")
cat("Data cleaning completed.\n")
