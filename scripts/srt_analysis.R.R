file_path <- "data/srt_dataset.csv"
if (!file.exists(file_path)) {
  stop("데이터 파일을 찾을 수 없습니다. data 폴더에 srt_dataset.csv가 있는지 확인해주세요.")
}

dataset <- read.csv(file_path, fileEncoding = "UTF-8", row.names = 1)
rownames(dataset) <- as.Date(rownames(dataset), format = "%Y-%m-%d")
dataset[dataset == ""] <- NA
str(dataset)
selected_columns <- c(
    "검색량", "국내유가", "도로공사수", 
    "평균기온", "공연수", "축제수", 
    "공휴일여부", "주말여부", "코스피지수", 
    "해외출국자수", "SRT이용객수"
  )
  
  for (col in selected_columns) {
    if (any(is.na(dataset[[col]]))) {
      cat(sprintf("'%s' 열에 비어있는 값이 있습니다.\n", col))
    } else {
      cat(sprintf("'%s' 열에 비어있는 값이 없습니다.\n", col))
    }
  }
  
  selected_columns <- colnames(dataset)  # 모든 열 이름 가져오기
  

  for (column in selected_columns) {

    missing_count <- sum(is.na(dataset[[column]]))
    

    if (missing_count > 0) {
      cat(sprintf("'%s' 열에서 %d개의 결측치가 있습니다.\n", column, missing_count))
    }
  }
  

  dataset <- dataset[!is.na(dataset$SRT이용객수), ]
  

  cat(sprintf("결측치 제거 후 남은 행 수: %d\n", nrow(dataset)))
  cat("결측치 처리 완료 후:\n")
  for (column in selected_columns) {
    missing_count <- sum(is.na(dataset[[column]]))
    cat(sprintf("'%s' 열에서 %d개의 결측치가 있습니다.\n", column, missing_count))
  }
  
  # 숫자형 열만 선택 (범주형 제외)
  numeric_dataset <- dataset[sapply(dataset, function(x) is.numeric(x) && length(unique(x)) > 2)]
  
  
  boxplot(numeric_dataset,
          main = "이상치 확인",
          xlab = "",
          ylab = "",
          las = 2, 
          col = "lightblue",
          outline = TRUE)  
  
  
  
 
  standardized_dataset <- scale(numeric_dataset)
  
  
  par(mar = c(12, 5, 4, 2))
  

  boxplot(standardized_dataset,
          xlab = "",    
          ylab = "",  
          las = 2,       # x축 라벨 수직 배치
          col = "lightgray",  
          border = "black",  
          outline = TRUE,  
          cex.axis = 0.8,   
          cex.names = 0.8)   
  
  
  outlier_counts <- sapply(as.data.frame(standardized_dataset), function(x) {
    Q1 <- quantile(x, 0.25, na.rm = TRUE)
    Q3 <- quantile(x, 0.75, na.rm = TRUE)
    IQR <- Q3 - Q1
    lower_bound <- Q1 - 1.5 * IQR
    upper_bound <- Q3 + 1.5 * IQR
    sum(x < lower_bound | x > upper_bound, na.rm = TRUE)
  })
  
  

  par(mar = c(5, 8, 4, 2))
  
 
  barplot(outlier_counts,
          horiz = TRUE,           
          xlab = "이상치 개수",     
          col = "lightgray",       
          las = 1,                 
          cex.names = 0.8,       
          border = "black")       
  
  str(dataset)
  
  
  # 시간 순서대로 데이터 분할 (9:1 비율)
  train_size <- floor(0.9 * nrow(dataset))
  train_data <- dataset[1:train_size, ]
  test_data <- dataset[(train_size + 1):nrow(dataset), ]
  
  

  model <- lm(SRT이용객수 ~ ., data = train_data)
  summary(model)
  
  
  library(leaps)             
  regfit.full <- regsubsets(SRT이용객수 ~ ., data = train_data, nvmax = ncol(train_data) - 1)
  reg.summary <- summary(regfit.full)
  reg.summary
  num_models <- nrow(reg.summary$which)
  
  

  

  k <- 10
  set.seed(123)
  folds <- sample(1:k, nrow(train_data), replace = TRUE)
  
  cv_results <- data.frame(
    num_vars = integer(),
    avg_test_mse = numeric(),
    avg_test_rmse = numeric(),
    avg_test_r2 = numeric()
  )
  
  predict.regsubsets <- function(object, newdata, id) {
    form <- as.formula(object$call[[2]])
    mat <- model.matrix(form, newdata)
    coefi <- coef(object, id = id)
    xvars <- names(coefi)
    mat[, xvars] %*% coefi
  }
  

  for (i in 1:num_models) {
    selected_vars <- names(coef(regfit.full, i))[-1]
    formula <- as.formula(paste("SRT이용객수 ~", paste(selected_vars, collapse = " + ")))
    
    test_mse_values <- c()
    test_r2_values <- c()
    
    for (fold_idx in 1:k) {
      train_fold <- train_data[folds != fold_idx, ]
      test_fold <- train_data[folds == fold_idx, ]
      
      model_fold <- lm(formula, data = train_fold)
      
      test_predictions <- predict(model_fold, newdata = test_fold)
      test_actual <- test_fold$SRT이용객수
      
      test_mse <- mean((test_actual - test_predictions)^2)
      test_mse_values <- c(test_mse_values, test_mse)
      
      sst <- sum((test_actual - mean(test_actual))^2)
      ssr <- sum((test_actual - test_predictions)^2)
      test_r2 <- 1 - (ssr / sst)
      test_r2_values <- c(test_r2_values, test_r2)
    }
    
    avg_test_mse <- mean(test_mse_values)
    avg_test_rmse <- sqrt(avg_test_mse)
    avg_test_r2 <- mean(test_r2_values)
    
    cv_results <- rbind(cv_results, data.frame(
      num_vars = i,
      avg_test_mse = avg_test_mse,
      avg_test_rmse = avg_test_rmse,
      avg_test_r2 = avg_test_r2
    ))
  }
  
  print(cv_results)
  
 
  plot(cv_results$num_vars, cv_results$avg_test_mse, type = "b", col = "red", pch = 19,
       xlab = "Number of Predictors", ylab = "Average Test MSE (CV)",
       main = "Average CV MSE")
  
  plot(cv_results$num_vars, cv_results$avg_test_rmse, type = "b", col = "blue", pch = 19,
       xlab = "Number of Predictors", ylab = "Average Test RMSE (CV)",
       main = "Average CV RMSE")
  
  plot(cv_results$num_vars, cv_results$avg_test_r2, type = "b", col = "green", pch = 19,
       xlab = "Number of Predictors", ylab = "Average Test R² (CV)",
       main = "Average CV R²")
  

  train_mse_list <- list()
  train_rmse_list <- list()
  test_mse_list <- list()
  test_rmse_list <- list()
  
  for (i in 1:num_models) {
    selected_vars <- names(coef(regfit.full, i))[-1]
    formula <- as.formula(paste("SRT이용객수 ~", paste(selected_vars, collapse = " + ")))
    
    model <- lm(formula, data = train_data)
    

    train_predictions <- predict(model, newdata = train_data)
    train_actual <- train_data$SRT이용객수
    train_mse <- mean((train_actual - train_predictions)^2)
    train_rmse <- sqrt(train_mse)
    

    test_predictions <- predict(model, newdata = test_data)
    test_actual <- test_data$SRT이용객수
    test_mse <- mean((test_actual - test_predictions)^2)
    test_rmse <- sqrt(test_mse)
    
    train_mse_list[[i]] <- train_mse
    train_rmse_list[[i]] <- train_rmse
    test_mse_list[[i]] <- test_mse
    test_rmse_list[[i]] <- test_rmse
    
    cat("\n", i, "개의 변수로 구성된 모델\n")
    print(summary(model))
    
    assign(paste0("normal_fit", i, "_MSE"), c(train_mse,test_mse))
    assign(paste0("normal_fit", i, "_RMSE"), c(train_rmse,test_rmse))
  }
  
  
  
  
  normal_fit1_MSE
  normal_fit1_RMSE
  
  normal_fit2_MSE
  normal_fit2_RMSE
  
  normal_fit3_MSE
  normal_fit3_RMSE
  
  normal_fit4_MSE
  normal_fit4_RMSE
  
  normal_fit5_MSE
  normal_fit5_RMSE
  
  normal_fit6_MSE
  normal_fit6_RMSE
  
  normal_fit7_MSE
  normal_fit7_RMSE
  
  normal_fit8_MSE
  normal_fit8_RMSE
  
  normal_fit9_MSE
  normal_fit9_RMSE
  
  normal_fit10_MSE
  normal_fit10_RMSE
  
  srt_data <- dataset$SRT이용객수
  summary_stats <- summary(srt_data)
  cat("SRT 이용객 수 데이터 요약 통계량:\n")
  print(summary_stats)
  
  
  test_mse_values <- unlist(test_mse_list)  
  num_predictors <- 1:length(test_mse_values) 
  plot(num_predictors, test_mse_values, type = "b", col = "red", pch = 19,
       xlab = "Predictors", ylab = "Test MSE",
       main = "normal_fit MSE",
       ylim = range(test_mse_values))

    

  selected_vars <- names(coef(regfit.full, 9))[-1]
  formula <- as.formula(paste("SRT이용객수 ~", paste(selected_vars, collapse = " + ")))
  

  normal_fit9_model <- lm(formula, data = train_data)
  

  normal_fit9_test_pred <- predict(normal_fit9_model, newdata = test_data)
  

  comparison_data <- data.frame(
    data = 1:length(test_data$SRT이용객수), 
    Actual = test_data$SRT이용객수,         
    normal_fit9 = normal_fit9_test_pred     
  )
  
  # Plot 생성
  windows(width = 20, height = 6)  
  plot(comparison_data$data, comparison_data$Actual, 
       type = "o", col = "red", pch = 19, lwd = 1, cex = 0.7,
       xlab = "Data", ylab = "SRT 이용객 수", 
       main = "normal_fit9",
       ylim = range(c(comparison_data$Actual, comparison_data$normal_fit9)))
  
  lines(comparison_data$data, comparison_data$normal_fit9, 
        type = "o", col = "blue", pch = 1, lwd = 1, cex = 0.7)
  
  
  
  
  
  
  
  
  
  library(randomForest)
  
  mtry_values <- c(3,4)
  ntree_values <- seq(50, 500, by=50)
  
  y_test <- test_data$SRT이용객수
  
  results <- data.frame(
    ntree=integer(),
    mtry=integer(),
    MSE=double(),
    RMSE=double(),
    stringsAsFactors=FALSE
  )
  
  for(m in mtry_values){
    for(n in ntree_values){
      set.seed(1)
      rf.model <- randomForest(SRT이용객수 ~ ., data=train_data,
                               ntree=n, mtry=m, importance=TRUE)
      rf.pred <- predict(rf.model, newdata=test_data)
      mse_val <- mean((rf.pred - y_test)^2)
      rmse_val <- sqrt(mse_val)
      
      cat("\n")
      cat("ntree:", n, "\n")
      cat("mtry:", m, "\n")
      cat("MSE", round(mse_val,3), "\n")
      cat("RMSE", round(rmse_val,3), "\n\n")
      
      print(rf.model)
      results <- rbind(results, data.frame(ntree=n, mtry=m, MSE=mse_val, RMSE=rmse_val))
    }
  }
  


  subset_m3 <- subset(results, mtry==3)
 
  plot(subset_m3$ntree, subset_m3$MSE, type="o", col="blue", pch=1, lwd=2,
       xlab="ntree", ylab="Test MSE", main="Random Forest (mtry=3)")
  min_idx_m3 <- which.min(subset_m3$MSE)
  points(subset_m3$ntree[min_idx_m3], subset_m3$MSE[min_idx_m3],
         col="red", pch=19, cex=1.5)
  

  subset_m4 <- subset(results, mtry==4)

  plot(subset_m4$ntree, subset_m4$MSE, type="o", col="blue", pch=1, lwd=2,
       xlab="ntree", ylab="Test MSE", main="Random Forest (mtry=4)")
  min_idx_m4 <- which.min(subset_m4$MSE)
  points(subset_m4$ntree[min_idx_m4], subset_m4$MSE[min_idx_m4],
         col="red", pch=19, cex=1.5)
  
  
  
  

  set.seed(1)
  rf3_fit250 <- randomForest(SRT이용객수 ~ ., data=train_data,
                             ntree=250, mtry=3, importance=TRUE)
  
  set.seed(1)
  rf4_fit400 <- randomForest(SRT이용객수 ~ ., data=train_data,
                             ntree=400, mtry=4, importance=TRUE)
  
  
  print(importance(rf3_fit250))
  varImpPlot(rf3_fit250, main="Variable Importance (rf3_fit250)")
  
  print(importance(rf4_fit400))
  varImpPlot(rf4_fit400, main="Variable Importance (rf4_fit400)")
  
  
  
  
  rf3fit250_training_pred <- predict(rf3_fit250, newdata = train_data)
  rf3fit250_training_mse <- mean((train_data$SRT이용객수 - rf3fit250_training_pred)^2)
  rf3fit250_training_rmse <- sqrt(rf3fit250_training_mse)
  
  rf3fit250_test_pred <- predict(rf3_fit250, newdata = test_data)
  rf3fit250_test_mse <- mean((test_data$SRT이용객수 - rf3fit250_test_pred)^2)
  rf3fit250_test_rmse <- sqrt(rf3fit250_test_mse)
  
  
  rf4fit400_training_pred <- predict(rf4_fit400, newdata = train_data)
  rf4fit400_training_mse <- mean((train_data$SRT이용객수 - rf4fit400_training_pred)^2)
  rf4fit400_training_rmse <- sqrt(rf4fit400_training_mse)
  
  rf4fit400_test_pred <- predict(rf4_fit400, newdata = test_data)
  rf4fit400_test_mse <- mean((test_data$SRT이용객수 - rf4fit400_test_pred)^2)
  rf4fit400_test_rmse <- sqrt(rf4fit400_test_mse)
  

  rf3fit250_training_mse
  rf3fit250_training_rmse
  rf3fit250_test_mse
  rf3fit250_test_rmse
  
  
  rf4fit400_training_mse
  rf4fit400_training_rmse
  rf4fit400_test_mse
  rf4fit400_test_rmse
  
  
  
  
  
  
  
  par(mfrow = c(1, 1), mar = c(5, 5, 4, 2))
  
  # 1. rf3_fit250
  windows(width = 20, height = 6)
  plot(test_data$SRT이용객수, type = "o", col = "red", pch = 19, lwd = 1, cex = 0.7,
       xlab = "Data", ylab = "SRT 이용객 수", main = "rf3_fit250",
       ylim = range(c(test_data$SRT이용객수, rf3fit250_test_pred)))
  lines(rf3fit250_test_pred, type = "o", col = "blue", pch = 1, lwd = 1, cex =  0.7)

  
  
  # 2. rf4_fit400
  plot(test_data$SRT이용객수, type = "o", col = "red", pch = 19, lwd = 1, cex =  0.7,
       xlab = "Data", ylab = "SRT 이용객 수", main = "rf4_fit400",
       ylim = range(c(test_data$SRT이용객수, rf4fit400_test_pred)))
  lines(rf4fit400_test_pred, type = "o", col = "blue", pch = 1, lwd = 1, cex =  0.7)
  
  
  windows(width = 20, height = 10)
  # 3. rf3_fit250 vs rf4_fit400
  plot(test_data$SRT이용객수, type = "o", col = "red", pch = 19, lwd = 1, cex =  0.7,
       xlab = "Data", ylab = "SRT 이용객 수", main = "Model Accuracy Comparison",
       ylim = range(c(test_data$SRT이용객수, rf3fit250_test_pred, rf4fit400_test_pred)))
  lines(rf3fit250_test_pred, type = "o", col = "blue", pch = 1, lwd = 1, cex =  0.7)
  lines(rf4fit400_test_pred, type = "o", col = "green", pch = 1, lwd = 1, cex =  0.7)
  
  
  
  
  
  
  
  library(gbm)
  set.seed(123)
  

  shrinkage_vals <- c(0.01, 0.1)
  interaction_depth_vals <- c(4, 5)
  bag_fraction_vals <- c(0.8, 0.9)
  cv_folds_vals <- c(4, 5)
  tree_vals <- c(50, 100, 150, 200, 250, 300, 350, 400, 450, 500)
  

  results <- data.frame(
    shrinkage = numeric(),
    interaction_depth = integer(),
    bag_fraction = numeric(),
    cv_folds = integer(),
    n.trees = integer(),
    cv_mse = numeric()
  )
  
 
  counter <- 1
  for (shrink in shrinkage_vals) {
    for (depth in interaction_depth_vals) {
      for (bag in bag_fraction_vals) {
        for (fold in cv_folds_vals) {
          for (n_tree in tree_vals) {
            

            model <- gbm(
              SRT이용객수 ~ ., 
              data = train_data,
              distribution = "gaussian",
              n.trees = n_tree,
              shrinkage = shrink,
              interaction.depth = depth,
              bag.fraction = bag,
              cv.folds = fold,
              verbose = FALSE
            )
            
          
            best.iter <- gbm.perf(model, method = "cv", plot.it = FALSE)
            cv_mse <- model$cv.error[best.iter]
            
  
            results <- rbind(results, data.frame(
              shrinkage = shrink,
              interaction_depth = depth,
              bag_fraction = bag,
              cv_folds = fold,
              n.trees = n_tree,
              cv_mse = cv_mse
            ))
            counter <- counter + 1
          }
        }
      }
    }
  }
  
  best_model <- results[which.min(results$cv_mse), ]
  print(best_model)
  
  

  
  shrinkage <- 0.1
  depth <- 5
  bag <- 0.9
  folds <- 5
  tree_vals <- c(50, 100, 150, 200, 250, 300, 350, 400, 450, 500)
  

  mse_rmse_results <- data.frame(
    n.trees = integer(),
    MSE = numeric(),
    RMSE = numeric()
  )

  for (n_tree in tree_vals) {
    
    model <- gbm(
      SRT이용객수 ~ ., 
      data = train_data,
      distribution = "gaussian",
      n.trees = n_tree,
      shrinkage = shrinkage,
      interaction.depth = depth,
      bag.fraction = bag,
      cv.folds = folds,
      verbose = FALSE
    )
    
    best.iter <- gbm.perf(model, method = "cv", plot.it = FALSE)
    mse <- model$cv.error[best.iter]
    rmse <- sqrt(mse)  
    

    mse_rmse_results <- rbind(mse_rmse_results, data.frame(
      n.trees = n_tree,
      MSE = mse,
      RMSE = rmse
    ))
  }
  print(mse_rmse_results)
  
  plot(tree_vals, mse_rmse_results$MSE, type = "b", col = "blue", pch = 20,
       xlab = "tree", ylab = "Test MSE",
       main = "Boosting")
  points(tree_vals[which.min(mse_rmse_results$MSE)], min(mse_rmse_results$MSE),
         col = "red", pch = 19, cex = 1.5)
  
  
  

  
  
  shrinkage <- 0.1
  interaction_depth <- 5
  bag_fraction <- 0.9
  cv_folds <- 5
  ntree <- 200
  

  set.seed(123)
  best_model <- gbm(
    SRT이용객수 ~ ., 
    data = train_data,
    distribution = "gaussian",
    n.trees = ntree,
    shrinkage = shrinkage,
    interaction.depth = interaction_depth,
    bag.fraction = bag_fraction,
    cv.folds = cv_folds,
    verbose = FALSE
  )
  
  best.iter <- gbm.perf(best_model, method = "cv", plot.it = FALSE)
  
  train_pred <- predict(best_model, newdata = train_data, n.trees = best.iter)
  bt_fit_training_mse <- mean((train_data$SRT이용객수 - train_pred)^2)
  bt_fit_training_rmse <- sqrt(bt_fit_training_mse)
  

  test_pred <- predict(best_model, newdata = test_data, n.trees = best.iter)
  bt_fit_test_mse <- mean((test_data$SRT이용객수 - test_pred)^2)
  bt_fit_test_rmse <- sqrt(bt_fit_test_mse)
  

bt_fit_training_mse
bt_fit_training_rmse
bt_fit_test_mse
bt_fit_test_rmse
  


comparison_data <- data.frame(
  data = 1:length(test_data$SRT이용객수), 
  Actual = test_data$SRT이용객수,        
  bt_fit = test_pred                      
)


windows(width = 20, height = 6)
plot(comparison_data$data, comparison_data$Actual, type = "o", col = "red", pch = 19, lwd = 1, cex = 0.7,
     xlab = "Data", ylab = "SRT 이용객 수", main = "Model Accuracy Comparison",
     ylim = range(c(comparison_data$Actual, comparison_data$bt_fit)))


lines(comparison_data$data, comparison_data$bt_fit, type = "o", col = "blue", pch = 1, lwd = 1, cex = 0.7)



model_results <- data.frame(
  Model = c("normal_fit9", "rf4_fit400", "bt_fit"),
  RMSE = c(13072.272, 7944.294, 7914.655),
  MSE = c(170884297, 63111801, 62641766)
)

windows(width = 30, height = 10)
barplot(
  model_results$MSE,
  names.arg = model_results$Model,
  horiz = TRUE,
  col = "gray",
  xlab = "Test MSE",
  main = "Model Accuracy",
  cex.names = 0.9
)



comparison_data <- data.frame(
  Data = 1:length(test_data$SRT이용객수), 
  Actual = test_data$SRT이용객수,          
  normal_fit9 = normal_fit9_test_pred,     
  rf4_fit400 = rf4fit400_test_pred,       
  bt_fit = test_pred                      
)


windows(width = 30, height = 10) 

plot(comparison_data$Data, comparison_data$Actual, 
     type = "o", col = "black", pch = 19, lwd = 1, cex = 0.7,
     xlab = "Data", ylab = "SRT 이용객 수", 
     main = "Model Accuracy Comparison",
     ylim = range(c(comparison_data$Actual, comparison_data$normal_fit9, 
                    comparison_data$rf4_fit400, comparison_data$bt_fit)))

# normal_fit9
lines(comparison_data$Data, comparison_data$normal_fit9, 
      type = "o", col = "red", pch = 15, lwd = 1, cex = 0.7)

# rf4_fit400
lines(comparison_data$Data, comparison_data$rf4_fit400, 
      type = "o", col = "blue", pch = 17, lwd = 1, cex = 0.7)

# bt_fit
lines(comparison_data$Data, comparison_data$bt_fit, 
      type = "o", col = "green", pch = 18, lwd = 1, cex = 0.7)

