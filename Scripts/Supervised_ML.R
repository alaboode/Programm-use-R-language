# Supervised Machine Learning


required_packages <- c("e1071", "rpart", "class")

for (pkg in required_packages) {
  
  if (!requireNamespace(pkg, quietly = TRUE)) {
    
    install.packages(
      pkg,
      repos = "https://cloud.r-project.org"
    )
    
  }
  
}

library(e1071)
library(rpart)
library(class)





script_file <- NULL

frames <- sys.frames()

for (i in rev(seq_along(frames))) {
  
  if (!is.null(frames[[i]]$ofile)) {
    
    script_file <- frames[[i]]$ofile
    break
    
  }
  
}

if (!is.null(script_file)) {
  
  project_root <- dirname(
    dirname(
      normalizePath(script_file, winslash = "/")
    )
  )
  
} else {
  
  project_root <- getwd()
  
}



csv_files <- list.files(
  project_root,
  pattern = "\\.csv$",
  recursive = TRUE,
  full.names = TRUE,
  ignore.case = TRUE
)


csv_files <- csv_files[
  !grepl(
    "[/\\\\](results|output)[/\\\\]",
    tolower(csv_files)
  )
]

preferred_names <- c(
  "data.csv",
  "laptop_data.csv",
  "laptop.csv",
  "laptops.csv"
)

preferred_files <- csv_files[
  tolower(basename(csv_files)) %in% preferred_names
]

if (length(preferred_files) > 0) {
  
  dataset_path <- preferred_files[1]
  
} else {
  
  cat("Dataset was not found automatically.\n")
  cat("Please select your dataset CSV file.\n")
  
  dataset_path <- file.choose()
  
}

cat("\nDataset Path:\n")
cat(dataset_path, "\n")


# Create output directory

output_dir <- file.path(
  project_root,
  "results",
  "Supervised_ML"
)

if (!dir.exists(output_dir)) {
  
  dir.create(
    output_dir,
    recursive = TRUE
  )
  
}



data <- read.csv(
  dataset_path,
  stringsAsFactors = FALSE,
  check.names = FALSE,
  na.strings = c("", "NA", "N/A", "?")
)

names(data) <- trimws(names(data))

cat("\nDataset loaded successfully!\n")

cat("Rows:", nrow(data), "\n")
cat("Columns:", ncol(data), "\n")



required_columns <- c(
  "Company",
  "TypeName",
  "Inches",
  "ScreenResolution",
  "Cpu",
  "Ram",
  "Memory",
  "Gpu",
  "OpSys",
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
      "Missing required columns:",
      paste(missing_columns, collapse = ", ")
    )
    
  )
  
}



data <- data[
  !duplicated(data),
]


# Convert numeric columns

clean_numeric <- function(x) {
  
  x <- as.character(x)
  
  x <- gsub(
    ",",
    "",
    x
  )
  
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



data <- data[
  !is.na(data$Price) &
    is.finite(data$Price) &
    data$Price > 0,
]


# Clean categorical values

categorical_columns <- c(
  "Company",
  "TypeName",
  "ScreenResolution",
  "Cpu",
  "Memory",
  "Gpu",
  "OpSys"
)

for (column in categorical_columns) {
  
  data[[column]] <- trimws(
    as.character(data[[column]])
  )
  
  data[[column]][
    is.na(data[[column]]) |
      data[[column]] == ""
  ] <- "Unknown"
  
}



for (column in numeric_columns) {
  
  median_value <- median(
    data[[column]],
    na.rm = TRUE
  )
  
  data[[column]][
    is.na(data[[column]]) |
      !is.finite(data[[column]])
  ] <- median_value
  
}


cat("\nRecords after cleaning:", nrow(data), "\n")



price_breaks <- quantile(
  data$Price,
  probs = c(0, 1/3, 2/3, 1),
  na.rm = TRUE,
  names = FALSE
)

price_breaks <- unique(price_breaks)

if (length(price_breaks) == 4) {
  
  data$Price_Class <- cut(
    data$Price,
    breaks = price_breaks,
    labels = c("Low", "Medium", "High"),
    include.lowest = TRUE
  )
  
} else {
  

  ordered_rows <- order(data$Price)
  
  class_labels <- rep(
    NA_character_,
    nrow(data)
  )
  
  n <- length(ordered_rows)
  
  groups <- pmin(
    3,
    ceiling(seq_len(n) * 3 / n)
  )
  
  class_labels[ordered_rows] <- c(
    "Low",
    "Medium",
    "High"
  )[groups]
  
  data$Price_Class <- factor(
    class_labels,
    levels = c("Low", "Medium", "High")
  )
  
}

data$Price_Class <- droplevels(
  data$Price_Class
)

cat("\nPrice Class Distribution:\n")

print(
  table(data$Price_Class)
)



predictors <- data[
  ,
  required_columns[required_columns != "Price"],
  drop = FALSE
]

# Make categorical variables factors

for (column in names(predictors)) {
  
  if (!is.numeric(predictors[[column]])) {
    
    predictors[[column]] <- as.factor(
      predictors[[column]]
    )
    
  }
  
}



x_all <- model.matrix(
  ~ . - 1,
  data = predictors
)

# Standardize column names

colnames(x_all) <- make.names(
  colnames(x_all),
  unique = TRUE
)

y_all <- factor(
  data$Price_Class,
  levels = c("Low", "Medium", "High")
)

cat("\nData prepared successfully!\n")

cat("Number of Features:", ncol(x_all), "\n")




set.seed(123)

train_index <- unlist(
  lapply(
    levels(y_all),
    function(class_name) {
      
      class_rows <- which(
        y_all == class_name
      )
      
      train_count <- floor(
        length(class_rows) * 0.80
      )
      
      train_count <- max(
        1,
        min(
          train_count,
          length(class_rows) - 1
        )
      )
      
      sample(
        class_rows,
        size = train_count
      )
      
    }
  )
)

train_index <- sort(
  train_index
)

test_index <- setdiff(
  seq_len(nrow(x_all)),
  train_index
)


x_train_raw <- x_all[
  train_index,
  ,
  drop = FALSE
]

x_test_raw <- x_all[
  test_index,
  ,
  drop = FALSE
]

y_train <- y_all[
  train_index
]

y_test <- y_all[
  test_index
]


cat("\nTraining Records:", nrow(x_train_raw), "\n")
cat("Testing Records:", nrow(x_test_raw), "\n")



train_sd <- apply(
  x_train_raw,
  2,
  sd
)

valid_columns <- is.finite(train_sd) &
  train_sd > 0

x_train_raw <- x_train_raw[
  ,
  valid_columns,
  drop = FALSE
]

x_test_raw <- x_test_raw[
  ,
  valid_columns,
  drop = FALSE
]


if (ncol(x_train_raw) == 0) {
  
  stop("No valid features available for modeling.")
  
}



train_means <- colMeans(
  x_train_raw
)

train_sd <- apply(
  x_train_raw,
  2,
  sd
)

train_sd[
  !is.finite(train_sd) |
    train_sd == 0
] <- 1


# Scale Training Data

x_train <- sweep(
  x_train_raw,
  2,
  train_means,
  "-"
)

x_train <- sweep(
  x_train,
  2,
  train_sd,
  "/"
)



x_test <- sweep(
  x_test_raw,
  2,
  train_means,
  "-"
)

x_test <- sweep(
  x_test,
  2,
  train_sd,
  "/"
)


cat("\nFeature scaling completed!\n")



# IMPORTANT:
# Use exactly the same feature names
# in training and testing datasets.

predictor_names <- make.names(
  colnames(x_train),
  unique = TRUE
)

colnames(x_train) <- predictor_names
colnames(x_test) <- predictor_names

colnames(x_train_raw) <- predictor_names
colnames(x_test_raw) <- predictor_names


# Decision Tree Training Data

train_df <- data.frame(
  Price_Class = y_train,
  x_train_raw,
  check.names = FALSE
)


# Decision Tree Testing Data

test_df <- as.data.frame(
  x_test_raw,
  check.names = FALSE
)


# Verify names

stopifnot(
  identical(
    names(train_df)[-1],
    names(test_df)
  )
)

cat("\nTraining and testing columns matched successfully!\n")


models <- list()

predictions <- list()



cat("\n====================================\n")
cat("Training Naive Bayes Model...\n")
cat("====================================\n")

tryCatch({
  
  naive_bayes_model <- naiveBayes(
    x = as.data.frame(x_train),
    y = y_train
  )
  
  pred_nb <- predict(
    naive_bayes_model,
    newdata = as.data.frame(x_test)
  )
  
  models$Naive_Bayes <- naive_bayes_model
  
  predictions$Naive_Bayes <- factor(
    pred_nb,
    levels = levels(y_all)
  )
  
  cat("Naive Bayes completed successfully!\n")
  
}, error = function(e) {
  
  cat(
    "Naive Bayes Error:",
    conditionMessage(e),
    "\n"
  )
  
})




cat("\n====================================\n")
cat("Training Decision Tree Model...\n")
cat("====================================\n")

tryCatch({
  
  decision_tree_model <- rpart(
    Price_Class ~ .,
    data = train_df,
    method = "class",
    control = rpart.control(
      cp = 0.01
    )
  )
  
  pred_dt <- predict(
    decision_tree_model,
    newdata = test_df,
    type = "class"
  )
  
  models$Decision_Tree <- decision_tree_model
  
  predictions$Decision_Tree <- factor(
    pred_dt,
    levels = levels(y_all)
  )
  
  cat("Decision Tree completed successfully!\n")
  
}, error = function(e) {
  
  cat(
    "Decision Tree Error:",
    conditionMessage(e),
    "\n"
  )
  
})



cat("\n====================================\n")
cat("Training KNN Model...\n")
cat("====================================\n")

tryCatch({
  
  k_value <- min(
    5,
    nrow(x_train)
  )
  
  knn_prediction <- knn(
    train = x_train,
    test = x_test,
    cl = y_train,
    k = k_value
  )
  
  predictions$KNN <- factor(
    knn_prediction,
    levels = levels(y_all)
  )
  
  models$KNN <- list(
    k = k_value
  )
  
  cat("KNN completed successfully!\n")
  
  cat("K Value:", k_value, "\n")
  
}, error = function(e) {
  
  cat(
    "KNN Error:",
    conditionMessage(e),
    "\n"
  )
  
})


cat("\n====================================\n")
cat("Training SVM Model...\n")
cat("====================================\n")

tryCatch({
  
  svm_model <- svm(
    x = x_train,
    y = y_train,
    kernel = "radial",
    cost = 1,
    gamma = 1 / ncol(x_train),
    scale = FALSE
  )
  
  pred_svm <- predict(
    svm_model,
    x_test
  )
  
  models$SVM <- svm_model
  
  predictions$SVM <- factor(
    pred_svm,
    levels = levels(y_all)
  )
  
  cat("SVM completed successfully!\n")
  
}, error = function(e) {
  
  cat(
    "SVM Error:",
    conditionMessage(e),
    "\n"
  )
  
})




evaluate_model <- function(actual, predicted) {
  
  actual <- factor(
    actual,
    levels = levels(y_all)
  )
  
  predicted <- factor(
    predicted,
    levels = levels(y_all)
  )
  
  confusion <- table(
    Actual = actual,
    Predicted = predicted
  )
  
  accuracy <- sum(
    diag(confusion)
  ) / sum(confusion)
  
  precision <- diag(confusion) /
    pmax(
      colSums(confusion),
      1
    )
  
  recall <- diag(confusion) /
    pmax(
      rowSums(confusion),
      1
    )
  
  f1 <- 2 * precision * recall /
    pmax(
      precision + recall,
      1e-10
    )
  
  list(
    
    Accuracy = accuracy,
    
    Precision = mean(
      precision,
      na.rm = TRUE
    ),
    
    Recall = mean(
      recall,
      na.rm = TRUE
    ),
    
    F1_Score = mean(
      f1,
      na.rm = TRUE
    ),
    
    Confusion_Matrix = confusion
    
  )
  
}



cat("\n====================================\n")
cat("MODEL EVALUATION\n")
cat("====================================\n")

results <- list()

for (model_name in names(predictions)) {
  
  cat("\nEvaluating:", model_name, "\n")
  
  evaluation <- evaluate_model(
    y_test,
    predictions[[model_name]]
  )
  
  results[[model_name]] <- data.frame(
    
    Model = model_name,
    
    Accuracy = evaluation$Accuracy,
    
    Precision = evaluation$Precision,
    
    Recall = evaluation$Recall,
    
    F1_Score = evaluation$F1_Score
    
  )
  
  cat("\nConfusion Matrix:\n")
  
  print(
    evaluation$Confusion_Matrix
  )
  
}



if (length(results) == 0) {
  
  stop("All models failed. No evaluation results available.")
  
}

comparison <- do.call(
  rbind,
  results
)

rownames(comparison) <- NULL

comparison <- comparison[
  order(
    comparison$Accuracy,
    decreasing = TRUE
  ),
]


cat("\n====================================\n")
cat("FINAL MODEL COMPARISON\n")
cat("====================================\n")

print(
  comparison
)



write.csv(
  comparison,
  file.path(
    output_dir,
    "Supervised_ML_Results.csv"
  ),
  row.names = FALSE
)




prediction_results <- data.frame(
  
  Actual = y_test
  
)

for (model_name in names(predictions)) {
  
  prediction_results[[model_name]] <- predictions[[model_name]]
  
}

write.csv(
  prediction_results,
  file.path(
    output_dir,
    "Model_Predictions.csv"
  ),
  row.names = FALSE
)




for (model_name in names(predictions)) {
  
  evaluation <- evaluate_model(
    y_test,
    predictions[[model_name]]
  )
  
  write.csv(
    as.data.frame.matrix(
      evaluation$Confusion_Matrix
    ),
    file.path(
      output_dir,
      paste0(
        model_name,
        "_Confusion_Matrix.csv"
      )
    )
  )
  
}



for (model_name in names(models)) {
  
  saveRDS(
    models[[model_name]],
    file.path(
      output_dir,
      paste0(
        model_name,
        "_Model.rds"
      )
    )
  )
  
}



png(
  file.path(
    output_dir,
    "Model_Accuracy_Comparison.png"
  ),
  width = 1200,
  height = 800
)

barplot(
  comparison$Accuracy,
  names.arg = comparison$Model,
  main = "Supervised ML Accuracy Comparison",
  xlab = "Machine Learning Algorithms",
  ylab = "Accuracy",
  ylim = c(0, 1),
  las = 2,
  cex.names = 0.9
)

dev.off()



png(
  file.path(
    output_dir,
    "Model_F1_Comparison.png"
  ),
  width = 1200,
  height = 800
)

barplot(
  comparison$F1_Score,
  names.arg = comparison$Model,
  main = "F1 Score Comparison",
  xlab = "Machine Learning Algorithms",
  ylab = "F1 Score",
  ylim = c(0, 1),
  las = 2,
  cex.names = 0.9
)

dev.off()


if ("Decision_Tree" %in% names(models)) {
  
  png(
    file.path(
      output_dir,
      "Decision_Tree.png"
    ),
    width = 1600,
    height = 1200
  )
  
  plot(
    models$Decision_Tree,
    uniform = TRUE,
    main = "Decision Tree Model"
  )
  
  text(
    models$Decision_Tree,
    use.n = TRUE,
    cex = 0.6
  )
  
  dev.off()
  
}



project_information <- list(
  
  Dataset = basename(dataset_path),
  
  Total_Records = nrow(data),
  
  Training_Records = nrow(x_train),
  
  Testing_Records = nrow(x_test),
  
  Number_of_Features = ncol(x_train),
  
  Algorithms = names(predictions),
  
  Results = comparison,
  
  Random_Seed = 123
  
)

saveRDS(
  project_information,
  file.path(
    output_dir,
    "Project_Information.rds"
  )
)



cat("\n\n")
cat("============================================\n")
cat("SUPERVISED MACHINE LEARNING COMPLETED!\n")
cat("============================================\n")

cat("\nSuccessful Models:\n")

print(
  names(predictions)
)

cat("\nFinal Results:\n")

print(
  comparison
)

cat("\nResults saved in:\n")

cat(
  output_dir,
  "\n"
)

cat("\nAll available operations completed successfully!\n")

cat("============================================\n")
