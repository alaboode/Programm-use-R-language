# K-Means Clustering


if (!requireNamespace("cluster", quietly = TRUE)) {
  install.packages("cluster")
}

library(cluster)



possible_files <- c(
  "Data.csv",
  "../Data.csv",
  "Data/dataset.csv",
  "../Data/dataset.csv",
  "Data/laptopData(in).csv",
  "../Data/laptopData(in).csv",
  "laptopData(in).csv",
  "../laptopData(in).csv"
)

available_files <- possible_files[file.exists(possible_files)]

if (length(available_files) == 0) {
  stop("Dataset file was not found. Check the dataset location.")
}
# ============================================================
# Load Dataset
# ============================================================

data <- read.csv(
  available_files[1],
  stringsAsFactors = FALSE,
  na.strings = c("", "NA", "N/A", "?")
)

cat("Dataset loaded successfully!\n")
cat("Original Rows:", nrow(data), "\n")
cat("Columns:", ncol(data), "\n")


# ============================================================
# Remove Duplicate Records
# ============================================================

data <- data[
  !duplicated(data),
  ,
  drop = FALSE
]

cat("\nRecords after removing duplicates:", nrow(data), "\n")


# ============================================================
# Check Required Columns
# ============================================================

required_columns <- c(
  "Inches",
  "Ram",
  "Weight",
  "Price"
)

missing_columns <- setdiff(
  required_columns,
  names(data)
)

if (length(missing_columns) > 0) {
  
  stop(
    paste(
      "Missing columns:",
      paste(missing_columns, collapse = ", ")
    )
  )
  
}


# ============================================================
# Convert Numeric Columns
# ============================================================

clean_numeric <- function(x) {
  
  x <- as.character(x)
  
  x <- gsub(",", "", x)
  
  x <- gsub(
    "[^0-9.-]",
    "",
    x
  )
  
  suppressWarnings(
    as.numeric(x)
  )
  
}


numeric_columns <- c(
  "Inches",
  "Ram",
  "Weight",
  "Price"
)

for (column in numeric_columns) {
  
  data[[column]] <- clean_numeric(
    data[[column]]
  )
  
}


# ============================================================
# Remove Invalid Prices
# ============================================================

data <- data[
  !is.na(data$Price) &
    is.finite(data$Price) &
    data$Price > 0,
  ,
  drop = FALSE
]


# ============================================================
# Prepare K-Means Dataset
# ============================================================

kmeans_data <- data.frame(
  Inches = data$Inches,
  Ram = data$Ram,
  Weight = data$Weight,
  Price = data$Price
)


# ============================================================
# Handle Missing Values Using Median
# ============================================================

missing_before <- colSums(
  is.na(kmeans_data)
)

cat("\nMissing Values Before Imputation:\n")

print(missing_before)


for (column in names(kmeans_data)) {
  
  median_value <- median(
    kmeans_data[[column]],
    na.rm = TRUE
  )
  
  if (!is.finite(median_value)) {
    
    stop(
      paste(
        "Cannot calculate median for:",
        column
      )
    )
    
  }
  
  missing_indices <- is.na(
    kmeans_data[[column]]
  )
  
  kmeans_data[[column]][missing_indices] <- median_value
  
}


cat(
  "\nTotal Missing Values Imputed:",
  sum(missing_before),
  "\n"
)


# ============================================================
# Final Dataset Verification
# ============================================================

cat(
  "\nRecords after cleaning:",
  nrow(kmeans_data),
  "\n"
)

cat(
  "Remaining Missing Values:",
  sum(is.na(kmeans_data)),
  "\n"
)

if (any(!is.finite(as.matrix(kmeans_data)))) {
  
  stop("Invalid numeric values remain in K-Means dataset.")
  
}

if (nrow(kmeans_data) < 5) {
  
  stop("Not enough records to perform K-Means.")
  
}

if (nrow(kmeans_data) < 5) {
  stop("Not enough records to perform K-Means.")
}



varying_columns <- vapply(
  kmeans_data,
  function(x) length(unique(x)) > 1,
  logical(1)
)

kmeans_data <- kmeans_data[
  ,
  varying_columns,
  drop = FALSE
]

if (ncol(kmeans_data) < 2) {
  stop("Not enough numeric variables for clustering.")
}



x <- scale(kmeans_data)

cat("\nData prepared and scaled successfully!\n")



set.seed(123)

k_values <- c(2, 3, 4, 5)

models <- list()

comparison <- data.frame(
  K = integer(),
  Total_Within_SS = numeric(),
  Between_SS = numeric()
)

for (k in k_values) {
  
  cat("\n====================================\n")
  cat("K-Means with K =", k, "\n")
  cat("====================================\n")
  
  model <- kmeans(
    x,
    centers = k,
    nstart = 25
  )
  
  models[[paste0("K", k)]] <- model
  
  comparison <- rbind(
    comparison,
    data.frame(
      K = k,
      Total_Within_SS = model$tot.withinss,
      Between_SS = model$betweenss
    )
  )
  
  cat("Cluster Sizes:\n")
  print(model$size)
  
  cat("Total Within-Cluster Sum of Squares:\n")
  print(model$tot.withinss)
}


# ==========================================
# 8. Compare Results
# ==========================================

cat("\n====================================\n")
cat("K-Means Comparison\n")
cat("====================================\n")

print(comparison)



old_par <- par(no.readonly = TRUE)

par(mfrow = c(2, 2))

for (k in k_values) {
  
  model <- models[[paste0("K", k)]]
  
  clusplot(
    x,
    model$cluster,
    color = TRUE,
    shade = TRUE,
    labels = 2,
    lines = 0,
    main = paste("K-Means Clustering - K =", k)
  )
}

par(old_par)



output_dir <- if (dir.exists("Scripts")) {
  "Scripts"
} else {
  "."
}

write.csv(
  comparison,
  file = file.path(output_dir, "KMeans_Comparison.csv"),
  row.names = FALSE
)



cat("\nK-Means Clustering Completed Successfully!\n")
cat("Comparison results saved successfully!\n")
