library(shiny)
library(shinyjs)
library(bslib)

# ---- Training (runs in a background process) --------------------------------
#
# Trains a Build Your Own Model model on the uploaded data. It is sent to a
# background R process (background_tasks.R), which has none of the app's
# other functions or the user's session, so everything it needs is defined
# inside it, loaded with library() or passed in as an argument (the cross-
# validation settings used to be read from input$cvtype / input$kfold /
# input$shuffle). The training functions below are unchanged apart from that.
#
# Returns list(ok = TRUE, model = ..., pca = ...) or list(ok = FALSE,
# error = ...). A trained Keras (CNN) model is a Python object that can't be
# passed back between R processes, so it is saved to cnn_model_file here and
# the returned model holds keras_model_file instead of keras_model.
byo_train_model <- function(data, train_type, do_pca, var_thresh, train_percent,
                            res_var, cv_type, kfold, repeats, params,
                            cnn_model_file = NULL) {
  suppressPackageStartupMessages({ library(caret); library(caTools) })
  if (train_type == "CNN") suppressPackageStartupMessages(library(keras))
  # Use this process's parallel workers if it has them (parallel_training.R)
  if (exists("ensure_training_cluster", mode = "function")) ensure_training_cluster()

  # COmputing error metrics (non CNN)   
  computeErrorMetrics <- function(model, train_data, test_data, res_var) {
    if (!is.null(model$bestTune)) {
      best_tune <- model$bestTune
      row_match <- rep(TRUE, nrow(model$results))
      for (param_name in names(best_tune)) {
        row_match <- row_match & (round(model$results[[param_name]], 6) == round(best_tune[[param_name]], 6))
      }
      
      RMSE.cal <- model$results[row_match, "RMSE"]
      R2.cal   <- model$results[row_match, "Rsquared"]
    } else {
      pred_cal <- predict(model, train_data)
      obs_cal  <- train_data[[res_var]]
      RMSE.cal <- sqrt(mean((pred_cal - obs_cal)^2))
      R2.cal   <- cor(pred_cal, obs_cal)^2
    }
    obs_cal <- train_data[[res_var]]
    RPD.cal  <- sd(obs_cal) / RMSE.cal
    RPIQ.cal <- (quantile(obs_cal, 0.75) - quantile(obs_cal, 0.25)) / RMSE.cal
    pred_val <- predict(model, test_data[, setdiff(names(test_data), res_var), drop = FALSE])
    
    
    # print(pred_val)
    obs_val  <- test_data[[res_var]]
    RMSE.val <- sqrt(mean((pred_val - obs_val)^2))
    R2.val   <- cor(pred_val, obs_val)^2
    RPD.val  <- sd(obs_val) / RMSE.val
    RPIQ.val <- (quantile(obs_val, 0.75) - quantile(obs_val, 0.25)) / RMSE.val
    ME.val  <- mean(pred_val - obs_val)
    MEC.val <- 1 - sum((obs_val - pred_val)^2) / sum((obs_val - mean(obs_val))^2)
    CCC.f <- function(predicted, observed) {
      cov_xy <- cov(predicted, observed)
      var_x  <- var(predicted)
      var_y  <- var(observed)
      mean_x <- mean(predicted)
      mean_y <- mean(observed)
      2 * cov_xy / (var_x + var_y + (mean_x - mean_y)^2)
    }
    CCC.val <- CCC.f(pred_val, obs_val)
    list(
      R2.cal    = R2.cal,
      RMSE.cal  = RMSE.cal,
      RPD.cal   = RPD.cal,
      RPIQ.cal  = RPIQ.cal,
      R2.val    = R2.val,
      RMSE.val  = RMSE.val,
      RPD.val   = RPD.val,
      RPIQ.val  = RPIQ.val,
      ME.val    = ME.val,
      MEC.val   = MEC.val,
      CCC.val   = CCC.val
    )
  }

  ###### 3. PCA Helper Function ######
  train_pca <- function(trainDF, testDF, varianceThreshold) {
    
    pca <- prcomp(trainDF, center = TRUE, scale. = TRUE)
    cum_var <- cumsum(pca$sdev^2) / sum(pca$sdev^2)
    num_components <- which(cum_var >= varianceThreshold)[1]
    train_pca_data <- pca$x[, 1:num_components]
    test_pca_data  <- predict(pca, newdata = testDF)[, 1:num_components]
    list(
      pca = pca,
      num_components = num_components,
      trainPC = train_pca_data,
      testPC  = test_pca_data
    )
  }
  
  ###### 4. Training Functions (No PCA) ######
  train_rf <- function(data, ntree, trainPercent, res_var) {
    data <- data[, -1]
    
    # Check for NA Values
    data <- data[!is.na(data[[res_var]]), ]
    
    split <- sample.split(data[[res_var]], SplitRatio = (trainPercent))
    train_data <- subset(data, split == TRUE)
    test_data  <- subset(data, split == FALSE)
    
    fitControl = if (cv_type == "cv") {
      trainControl(
        method = "repeatedcv", 
        number = kfold,
        repeats = repeats)
    } else {
      trainControl(method = "LOOCV")
    }
    
    rf_model <- train(x = train_data[, !(names(train_data) %in% res_var)],
                      y = train_data[[res_var]],
                      method = "rf",
                      trControl = fitControl,
                      metric = "RMSE")
    
    rf_pred <- predict(rf_model, newdata = test_data)
    obs_val <- test_data[[res_var]]
    
    rf_model$pred_obs <- data.frame(
      observed  = obs_val,
      predicted = rf_pred
    )
    
    if (is.factor(train_data[[res_var]])) {
      print(confusionMatrix(rf_pred, test_data[[res_var]]))
    } else {
      print(postResample(rf_pred, test_data[[res_var]]))
    }
    
    rf_model$errorMetrics <- computeErrorMetrics(rf_model, train_data, test_data, res_var)
    rf_model
  }
  
  train_pls <- function(data, ncomp, trainPercent, res_var) {
    data <- data[, -1]
    
    # Check for NA Values
    data <- data[!is.na(data[[res_var]]), ]
    
    split <- sample.split(data[[res_var]], SplitRatio = trainPercent)
    train_data <- subset(data, split == TRUE)
    test_data  <- subset(data, split == FALSE)
    
    fitControl = if (cv_type == "cv") {
      trainControl(
        method = "repeatedcv", 
        number = kfold,
        repeats = repeats)
    } else {
      trainControl(method = "LOOCV")
    }
    
    pls_model <- train(
      x = train_data[, !(names(train_data) %in% res_var)],
      y = train_data[[res_var]],
      na.action = na.omit,
      trControl = fitControl,
      method = "pls",
      tuneLength = 30,
      metric = "RMSE")
    
    pls_pred <- predict(pls_model, newdata = test_data)
    obs_val <- test_data[[res_var]]
    
    pls_model$pred_obs <- data.frame(
      observed  = obs_val,
      predicted = pls_pred
    )
    
    if (is.factor(train_data[[res_var]])) {
      print(confusionMatrix(pls_pred, test_data[[res_var]]))
    } else {
      print(postResample(pls_pred, test_data[[res_var]]))
    }
    
    pls_model$errorMetrics <- computeErrorMetrics(pls_model, train_data, test_data, res_var)
    pls_model
  }
  
  # Computing CNN Error Metrics
  computeErrorMetrics_CNN <- function(pred_train, y_train, pred_test, y_test) {
    RMSE_train <- sqrt(mean((pred_train - y_train)^2))
    R2_train   <- cor(pred_train, y_train)^2
    RMSE_test  <- sqrt(mean((pred_test - y_test)^2))
    R2_test    <- cor(pred_test, y_test)^2
    RPD_train  <- sd(y_train) / RMSE_train
    RPD_test   <- sd(y_test) / RMSE_test
    RPIQ_train <- (quantile(y_train, 0.75) - quantile(y_train, 0.25)) / RMSE_train
    RPIQ_test  <- (quantile(y_test, 0.75) - quantile(y_test, 0.25)) / RMSE_test
    ME_test    <- mean(pred_test - y_test)
    MEC_test   <- 1 - sum((y_test - pred_test)^2) / sum((y_test - mean(y_test))^2)
    
    # You can also define a helper for CCC if needed
    CCC_f <- function(predicted, observed) {
      cov_xy <- cov(predicted, observed)
      var_x  <- var(predicted)
      var_y  <- var(observed)
      mean_x <- mean(predicted)
      mean_y <- mean(observed)
      2 * cov_xy / (var_x + var_y + (mean_x - mean_y)^2)
    }
    CCC_test <- CCC_f(pred_test, y_test)
    
    list(
      R2.cal    = R2_train,
      RMSE.cal  = RMSE_train,
      RPD.cal   = RPD_train,
      RPIQ.cal  = RPIQ_train,
      R2.val    = R2_test,
      RMSE.val  = RMSE_test,
      RPD.val   = RPD_test,
      RPIQ.val  = RPIQ_test,
      ME.val    = ME_test,
      MEC.val   = MEC_test,
      CCC.val   = CCC_test
    )
  }
  
  #CNN Model training, should probably be 1d but do more research
  
  # Keras 3 note: the R keras package installed (2.x) predates the Keras 3
  # Python library, and doesn't recognise Keras 3 model objects. So
  # layer_*(model), fit(model) and predict(model) fail ("Only input tensors
  # may be passed as positional arguments"). The network is now built,
  # trained and run through Keras's Python interface instead, with the same
  # layers and settings as before (old code kept in comments).
  build_cnn <- function(n_features) {

    # model <- keras_model_sequential()
    # model %>% layer_conv_1d(filters = 32, kernel_size = 3,
    #                         activation = "relu",
    #                         input_shape = c(n_features, 1))
    # model %>% layer_batch_normalization()
    # model %>% layer_max_pooling_1d(pool_size = 2)
    # model %>% layer_conv_1d(filters = 64, kernel_size = 5,
    #                         activation = "relu")
    # model %>% layer_batch_normalization()
    # model %>% layer_max_pooling_1d(pool_size = 2)
    # model %>% layer_flatten()
    # model %>% layer_dense(units = 128, activation = "relu")
    # model %>% layer_dropout(rate = 0.2)
    # model %>% layer_dense(units = 1, activation = "linear")
    #
    # compile(model,
    #         loss      = "mse",
    #         optimizer = "adam",
    #         metrics   = "mean_absolute_error")

    k <- reticulate::import("keras")
    model <- k$Sequential(list(
      k$Input(shape = reticulate::tuple(as.integer(n_features), 1L)),
      k$layers$Conv1D(filters = 32L, kernel_size = 3L, activation = "relu"),
      k$layers$BatchNormalization(),
      k$layers$MaxPooling1D(pool_size = 2L),
      k$layers$Conv1D(filters = 64L, kernel_size = 5L, activation = "relu"),
      k$layers$BatchNormalization(),
      k$layers$MaxPooling1D(pool_size = 2L),
      k$layers$Flatten(),
      k$layers$Dense(units = 128L, activation = "relu"),
      k$layers$Dropout(rate = 0.2),
      k$layers$Dense(units = 1L, activation = "linear")
    ))
    model$compile(loss      = "mse",
                  optimizer = "adam",
                  metrics   = list("mean_absolute_error"))

    model
  }

  # Train with early stopping (same settings as callback_early_stopping()
  # before; it monitored "val_loss" by default)
  cnn_fit <- function(model, x, y, epochs, validation_data) {
    k <- reticulate::import("keras")
    model$fit(
      # as.array(): a plain R vector reaches Python as a list, which Keras 3
      # rejects ("Unrecognized data type"); a 1-d array becomes a NumPy array
      x, as.array(as.numeric(y)),
      epochs     = as.integer(epochs),
      batch_size = 32L,
      callbacks  = list(
        k$callbacks$EarlyStopping(monitor = "val_loss", patience = 15L, min_delta = 0.001,
                                  restore_best_weights = TRUE)
      ),
      validation_data = reticulate::tuple(validation_data[[1]],
                                          as.array(as.numeric(validation_data[[2]]))),
      verbose = 0L
    )
  }

  # Predict by calling the model directly in batches. Keras's predict()
  # starts an extra thread pool sized from the host's CPU count, which
  # crashed CNN predictions on Railway (see data_input_main.R).
  cnn_predict <- function(model, x_arr, batch_size = 1024L) {
    n <- dim(x_arr)[1]
    starts <- seq(1, n, by = batch_size)
    unlist(lapply(starts, function(s) {
      rows <- s:min(n, s + batch_size - 1)
      as.numeric(model(x_arr[rows, , , drop = FALSE], training = FALSE)$numpy())
    }))
  }
  
  
  
  train_cnn <- function(data, trainPercent, res_var,
                        cv_type = "cv", kfold, repeats) {
    
    ## ---- 0.  hold-out test split (unchanged) ----
    data <- data[, -1]
    data <- data[!is.na(data[[res_var]]), ]
    split <- sample.split(data[[res_var]], SplitRatio = trainPercent)
    train_data <- subset(data, split == TRUE)
    test_data  <- subset(data, split == FALSE)
    
    n_features <- ncol(train_data) - 1       # predictors only
    x_test <- as.matrix(test_data[, !(names(test_data) %in% res_var)])
    y_test <- test_data[[res_var]]
    x_test_arr <- array_reshape(x_test, c(nrow(x_test), n_features, 1))
    
    ## ---- 1.  generate resampling indices ----
    if (cv_type == "loo") {
      fold_indices <- caret::createFolds(train_data[[res_var]],
                                         k = nrow(train_data),
                                         returnTrain = TRUE)
    } else {
      fold_indices <- caret::createMultiFolds(train_data[[res_var]],
                                              k = kfold, times = repeats)
    }
    
    rmse_vec <- numeric(length(fold_indices))
    r2_vec   <- numeric(length(fold_indices))
    
    ## ---- 2.  run the folds ----
    pb <- txtProgressBar(max = length(fold_indices), style = 3)
    for (i in seq_along(fold_indices)) {
      idx <- fold_indices[[i]]
      tr  <- train_data[idx,  ]
      va  <- train_data[-idx, ]
      
      ## 2a. build + fit a fresh model on *this* fold
      model <- build_cnn(n_features)
      
      x_tr <- as.matrix(tr[,  !(names(tr) %in% res_var)])
      y_tr <- tr[[res_var]]
      x_va <- as.matrix(va[,  !(names(va) %in% res_var)])
      y_va <- va[[res_var]]
      
      x_tr_arr <- array_reshape(x_tr, c(nrow(x_tr), n_features, 1))
      x_va_arr <- array_reshape(x_va, c(nrow(x_va), n_features, 1))
      
      # history <- model %>% fit(
      #   x_tr_arr, y_tr,
      #   epochs = 5,
      #   batch_size = 32,
      #   callbacks = list(
      #     callback_early_stopping(patience = 15, min_delta = 0.001,
      #                             restore_best_weights = TRUE)
      #   ),
      #   validation_data = list(x_va_arr, y_va),
      #   verbose = 0
      # )
      history <- cnn_fit(model, x_tr_arr, y_tr, epochs = 5,
                         validation_data = list(x_va_arr, y_va))

      ## 2b. predict the validation fold
      # pred_va <- as.numeric(model %>% predict(x_va_arr))
      pred_va <- cnn_predict(model, x_va_arr)
      rmse_vec[i] <- sqrt(mean((pred_va - y_va)^2))
      r2_vec[i]   <- cor(pred_va, y_va)^2
      
      setTxtProgressBar(pb, i)
    }
    close(pb)
    
    cv_rmse <- mean(rmse_vec)
    cv_r2   <- mean(r2_vec)
    
    ## ---- 3.  refit on full training data ----
    final_model <- build_cnn(n_features)
    
    x_train_full <- as.matrix(train_data[, !(names(train_data) %in% res_var)])
    y_train_full <- train_data[[res_var]]
    x_train_full_arr <- array_reshape(x_train_full,
                                      c(nrow(x_train_full), n_features, 1))
    
    # final_history <- final_model %>% fit(
    #   x_train_full_arr, y_train_full,
    #   validation_data = list(x_test_arr, y_test),
    #   epochs = 100,
    #   batch_size = 32,
    #   callbacks = list(
    #     callback_early_stopping(patience = 15, min_delta = 0.001,
    #                             restore_best_weights = TRUE)
    #   ),
    #   verbose = 0
    # )
    final_history <- cnn_fit(final_model, x_train_full_arr, y_train_full, epochs = 100,
                             validation_data = list(x_test_arr, y_test))

    ## ---- 4.  usual hold-out metrics ----
    # pred_tr <- as.numeric(final_model %>% predict(x_train_full_arr))
    # pred_ts <- as.numeric(final_model %>% predict(x_test_arr))
    pred_tr <- cnn_predict(final_model, x_train_full_arr)
    pred_ts <- cnn_predict(final_model, x_test_arr)
    err <- computeErrorMetrics_CNN(pred_tr, y_train_full, pred_ts, y_test)
    
    ## ---- 5.  add CV summary to the metric list ----
    err$RMSE.cv <- cv_rmse
    err$R2.cv   <- cv_r2
    
    pred_df <- data.frame(
      observed = y_test,
      predicted = pred_ts
    )
    
    list(
      keras_model      = final_model,
      training_history = final_history,
      errorMetrics     = err,
      model_type       = "CNN",
      pred_obs         = pred_df
    )
  }
  
  
  
  train_svm <- function(data, cost, gamma, trainPercent, res_var) {
    data <- data[, -1]
    
    data <- data[!is.na(data[[res_var]]), ]
    
    split <- sample.split(data[[res_var]], SplitRatio = trainPercent)
    train_data <- subset(data, split == TRUE)
    test_data  <- subset(data, split == FALSE)
    
    fitControl = if (cv_type == "cv") {
      trainControl(
        method = "repeatedcv", 
        number = kfold,
        repeats = repeats)
    } else {
      trainControl(method = "LOOCV")
    }
    
    svm_model = train(x = train_data[, !(names(train_data) %in% res_var)],
                      y = train_data[[res_var]],
                      method = "svmRadial",
                      metric = "RMSE",
                      trControl = fitControl,
                      tuneLength = 10,
                      preProcess = c("center", "scale"))
    
    # svm_pred <- predict(svm_model, newdata = test_data)
    # Leave out the response column: with it, kernlab's prediction fails and
    # returns all NAs (empty 1-1 plot). RF/Cubist ignore the extra column.
    svm_pred <- predict(svm_model, newdata = test_data[, setdiff(names(test_data), res_var), drop = FALSE])
    obs_val <- test_data[[res_var]]
    
    svm_model$pred_obs <- data.frame(
      observed  = obs_val,
      predicted = svm_pred
    )
    if (is.factor(train_data[[res_var]])) {
      print(confusionMatrix(svm_pred, test_data[[res_var]]))
    } else {
      print(postResample(svm_pred, test_data[[res_var]]))
    }
    
    svm_model$errorMetrics <- computeErrorMetrics(svm_model, train_data, test_data, res_var)
    svm_model
  }
  
  train_cb <- function(data, committees, neighbors, trainPercent, res_var) {
    data <- data[, -1]
    
    data <- data[!is.na(data[[res_var]]), ]
    
    split <- sample.split(data[[res_var]], SplitRatio = trainPercent)
    train_data <- subset(data, split == TRUE)
    test_data  <- subset(data, split == FALSE)
    data[[res_var]] <- as.numeric(data[[res_var]])
    
    fitControl = if (cv_type == "cv") {
      trainControl(
        method = "repeatedcv", 
        number = kfold,
        repeats = repeats)
    } else {
      trainControl(method = "LOOCV")
    }
    
    cb_model <- train(
      x = train_data[, !(names(train_data) %in% res_var)],
      y = train_data[[res_var]],
      method = "cubist",
      tuneGrid = data.frame(committees = c(10, 20, 50),
                            neighbors = c(0, 5, 9)),
      trControl = fitControl,
      metric = "RMSE")
    cb_pred <- predict(cb_model, newdata = test_data)
    obs_val <- test_data[[res_var]]
    cb_model$pred_obs <- data.frame(
      observed  = obs_val,
      predicted = cb_pred
    )
    cb_model$errorMetrics <- computeErrorMetrics(cb_model, train_data, test_data, res_var)
    cb_model
  }
  
  ###### 5. Training Functions (With PCA) ######
  train_rf_pca <- function(data, ntree, trainPercent, res_var, varianceThreshold) {
    
    data <- data[, -1]
    
    # Check for NA Values
    data <- data[!is.na(data[[res_var]]), ]
    
    split <- sample.split(data[[res_var]], SplitRatio = trainPercent)
    train_data <- subset(data, split == TRUE)
    test_data  <- subset(data, split == FALSE)
    
    X_train <- train_data[, !(names(train_data) %in% res_var)]
    Y_train <- train_data[[res_var]]
    X_test  <- test_data[, !(names(test_data) %in% res_var)]
    Y_test  <- test_data[[res_var]]
    
    pca_res <- train_pca(X_train, X_test, varianceThreshold)
    X_train_pca <- pca_res$trainPC
    X_test_pca  <- pca_res$testPC
    
    fitControl = if (cv_type == "cv") {
      trainControl(
        method = "repeatedcv", 
        number = kfold,
        repeats = repeats)
    } else {
      trainControl(method = "LOOCV")
    }
    
    rf_model <- train(
      x = X_train_pca,
      y = Y_train,
      method = "rf",
      trControl = fitControl,
      metric = "RMSE")
    
    train_df_pca <- as.data.frame(X_train_pca)
    train_df_pca[[res_var]] <- Y_train
    test_df_pca <- as.data.frame(X_test_pca)
    test_df_pca[[res_var]] <- Y_test
    
    rf_pred <- predict(rf_model, newdata = test_df_pca)
    obs_val <- test_df_pca[[res_var]]
    rf_model$pred_obs <- data.frame(
      observed  = obs_val,
      predicted = rf_pred
    )
    
    rf_model$errorMetrics <- computeErrorMetrics(rf_model, train_df_pca, test_df_pca, res_var)
    list(
      model = rf_model,
      pca   = pca_res$pca,
      num_components = pca_res$num_components
    )
  }
  
  train_svm_pca <- function(data, cost, gamma, trainPercent, res_var, varianceThreshold) {
    data <- data[, -1]
    
    # Check for NA Values
    data <- data[!is.na(data[[res_var]]), ]
    
    split <- sample.split(data[[res_var]], SplitRatio = trainPercent)
    train_data <- subset(data, split == TRUE)
    test_data  <- subset(data, split == FALSE)
    
    X_train <- train_data[, !(names(train_data) %in% res_var)]
    Y_train <- train_data[[res_var]]
    X_test  <- test_data[, !(names(test_data) %in% res_var)]
    Y_test  <- test_data[[res_var]]
    
    pca_res <- train_pca(X_train, X_test, varianceThreshold)
    X_train_pca <- pca_res$trainPC
    X_test_pca  <- pca_res$testPC
    
    fitControl = if (cv_type == "cv") {
      trainControl(
        method = "repeatedcv", 
        number = kfold,
        repeats = repeats)
    } else {
      trainControl(method = "LOOCV")
    }
    
    svm_model <- caret::train(
      x = X_train_pca,
      y = Y_train,
      method = "svmRadial",
      metric = "RMSE",
      trControl = fitControl,
      tuneLength = 10,
      preProcess = c("center", "scale"))
    
    train_df_pca <- as.data.frame(X_train_pca)
    train_df_pca[[res_var]] <- Y_train
    test_df_pca <- as.data.frame(X_test_pca)
    test_df_pca[[res_var]] <- Y_test
    
    # svm_pred <- predict(svm_model, newdata = test_df_pca)
    # Leave out the response column (see train_svm)
    svm_pred <- predict(svm_model, newdata = test_df_pca[, setdiff(names(test_df_pca), res_var), drop = FALSE])
    obs_val <- test_df_pca[[res_var]]
    svm_model$pred_obs <- data.frame(
      observed  = obs_val,
      predicted = svm_pred
    )
    
    svm_model$errorMetrics <- computeErrorMetrics(svm_model, train_df_pca, test_df_pca, res_var)
    
    list(
      model = svm_model,
      pca   = pca_res$pca,
      num_components = pca_res$num_components
    )
  }
  
  train_cb_pca <- function(data, committees, neighbors, trainPercent, res_var, varianceThreshold) {
    data <- data[, -1]
    # Check for NA Values
    data <- data[!is.na(data[[res_var]]), ]
    
    split <- sample.split(data[[res_var]], SplitRatio = trainPercent)
    train_data <- subset(data, split == TRUE)
    test_data  <- subset(data, split == FALSE)
    
    X_train <- train_data[, !(names(train_data) %in% res_var)]
    Y_train <- train_data[[res_var]]
    X_test  <- test_data[, !(names(test_data) %in% res_var)]
    Y_test  <- test_data[[res_var]]
    
    pca_res <- train_pca(X_train, X_test, varianceThreshold)
    X_train_pca <- pca_res$trainPC
    X_test_pca  <- pca_res$testPC
    
    fitControl = if (cv_type == "cv") {
      trainControl(
        method = "repeatedcv", 
        number = kfold,
        repeats = repeats)
    } else {
      trainControl(method = "LOOCV")
    }
    
    cb_model <- caret::train(
      x = X_train_pca,
      y = Y_train,
      method = "cubist",
      na.action = na.omit,
      metric = "RMSE",
      trControl = fitControl)
    
    train_df_pca <- as.data.frame(X_train_pca)
    train_df_pca[[res_var]] <- Y_train
    test_df_pca <- as.data.frame(X_test_pca)
    test_df_pca[[res_var]] <- Y_test
    
    cb_pred <- predict(cb_model, newdata = test_df_pca)
    obs_val <- test_df_pca[[res_var]]
    cb_model$pred_obs <- data.frame(
      observed  = obs_val,
      predicted = cb_pred
    )
    
    cb_model$errorMetrics <- computeErrorMetrics(cb_model, train_df_pca, test_df_pca, res_var)
    list(
      model = cb_model,
      pca   = pca_res$pca,
      num_components = pca_res$num_components
    )
  }

  result <- tryCatch({
    model_obj <- NULL
    pca_obj   <- NULL
    if (!do_pca) {
      if (train_type == "Random Forest") {
        model_obj <- train_rf(data, params$ntree, train_percent, res_var)
      } else if (train_type == "Partial Least Squares") {
        model_obj <- train_pls(data, params$components, train_percent, res_var)
      } else if (train_type == "Support Vector Machine") {
        model_obj <- train_svm(data, params$cost, params$gamma, train_percent, res_var)
      } else if (train_type == "Cubist") {
        model_obj <- train_cb(data, params$committees, params$neighbors, train_percent, res_var)
      } else if (train_type == "CNN") {
        model_obj <- train_cnn(data, train_percent, res_var, cv_type = cv_type, kfold = kfold, repeats = repeats)
      }
    } else {
      if (train_type == "Random Forest") {
        pcaRes <- train_rf_pca(data, params$ntree, train_percent, res_var, var_thresh)
      } else if (train_type == "Support Vector Machine") {
        pcaRes <- train_svm_pca(data, params$cost, params$gamma, train_percent, res_var, var_thresh)
      } else if (train_type == "Cubist") {
        pcaRes <- train_cb_pca(data, params$committees, params$neighbors, train_percent, res_var, var_thresh)
      }
      model_obj <- pcaRes
      pca_obj   <- pcaRes$pca
    }

    # Keras models can't be sent back to the app process; save to disk instead
    if (train_type == "CNN" && !is.null(model_obj$keras_model)) {
      # save_model_tf(model_obj$keras_model, cnn_model_file)
      # Keras 3 native format (a single .keras file)
      model_obj$keras_model$save(cnn_model_file)
      model_obj$keras_model      <- NULL
      model_obj$keras_model_file <- cnn_model_file
    }
    list(ok = TRUE, model = model_obj, pca = pca_obj)
  }, error = function(e) e)

  if (inherits(result, "error")) {
    return(list(ok = FALSE, error = paste("Error training", train_type, "model:",
                                         conditionMessage(result))))
  }
  result
}

# Starts byo_train_model() in a background training slot and returns a
# promise, for shiny::ExtendedTask. If background training isn't available
# (see background_tasks.R), it trains here in the main process instead.
start_byo_training <- function(args) {
  if (isTRUE(background_training_available)) {
    # mirai::mirai(do.call(f, args), f = byo_train_model, args = args)
    # Cancellable, so the job stops if the user leaves (background_tasks.R)
    start_training_job(byo_train_model, args)
  } else {
    promises::promise_resolve(do.call(byo_train_model, args))
  }
}

modelTrainUI <- function(id) {
  ns <- NS(id)
  
  fluidPage(
    useShinyjs(),
    
    # ---- HEAD: slider CSS + tab‑fix JS ----
    tags$head(
      # slider colours
      tags$style(HTML(sprintf("
        /* slider track & filled handle */
        #%1$s .irs-bar,
        #%1$s .irs-bar-edge {
          background: #0713f5 !important;
          border-color: #080808 !important;
        }
        /* bubble background & border */
        #%1$s .irs-single {
          background: #0713f5 !important;
          border-color: #080808 !important;
        }
        /* from/to labels */
        #%1$s .irs-from,
        #%1$s .irs-to {
          color: #ffffff !important;
        }
      ", ns("variance")))),
      
      # ARIA‑correct the tabs
      tags$script(HTML("
        function fixTabs(){
          $('ul.nav.nav-tabs').children('li')
            .attr('role','presentation')
            .removeAttr('tabindex');
          $('ul.nav.nav-tabs').find('a')
            .attr('role','tab')
            .each(function(){
              var isActive = $(this).parent().hasClass('active');
              $(this)
                .attr('tabindex',     isActive ? '0' : '-1')
                .attr('aria-selected', isActive ? 'true' : 'false');
            });
        }
        $(document).ready(fixTabs);
        $(document).on('shown.bs.tab', fixTabs);
      "))
    ),
    
    # ---- Top Card: training controls ----
    layout_column_wrap(
      width = 1/2,
      card(
        title = "Model Training UI",
        card_header("Train a Model", icon = icon("cogs")),
        
        layout_column_wrap(
          verticalLayout(
            fileInput(ns("data"), "Upload Data", accept = ".csv"),
            textInput(ns("res_var"), "Response Variable Column Name", value = "calc_value"),
            
            br(),
            
            # model type + PCA switch
            
            selectizeInput(
              ns("trainType"), "Select Model Type",
              choices = c(
                "Random Forest",
                "Partial Least Squares",
                "Support Vector Machine",
                "Cubist",
                "CNN"
              ),
              selected = "Random Forest"
            )),
          verticalLayout(
            sliderInput(ns("trainPercent"), "Training Data Percentage",
                        min = 50, max = 90, value = 70, step = 1,
                        post = "%", width = "100%"
            ),
            radioButtons(ns("cvtype"), "Calibration model tuning - Cross Validation Type",
                         inline = TRUE,
                         choices = c("K-fold" = "cv", "Leave-One-Out" = "loo"),
                         selected = "cv"
            ),
            uiOutput(ns("cvk")),
            checkboxInput(ns("trainPCA"), "Train with PCA", value = FALSE),
            conditionalPanel(
              condition = "input.trainPCA == true", ns = ns,
              sliderInput(
                ns("variance"), "Variance Explained Threshold",
                min = 0.80, max = 0.99, value = 0.99, step = 0.01
              )
            )
          )
        ) 
      ),
      # ---- Results Tabs ----
      navset_card_tab(
        id   = ns("page_nav"),
        
        nav_panel(
          "1-1 Plot",
          tags$div(
            style = "display:flex; justify-content:center;",  # keeps it centered
            plotOutput(
              ns("trainedModelPlot"),
              height = "450px",   # same number → square
              width  = "450px"
            )
          )
        ),
        nav_panel("PCA Plot",      plotOutput(ns("trainedModelPCA"),    height = "400px")),
        nav_panel("Error Metrics", uiOutput(ns("model_error_ui")))
      )
    ),
    
    # ---- Buttons ----
    layout_column_wrap(
      width = 1/2,
      # Disables itself and shows the busy label while the model trains in
      # the background (bound to the task in modelTrainingServer).
      bslib::input_task_button(ns("trainModel"), "Train Model",
                               label_busy = "Training in the background...",
                               type = "default"),
      downloadButton(ns("downloadModel"), "Download Model")
      
    )
    
  )
}



modelTrainingServer <- function(id, shared, load_spectral_data_memo) {
  moduleServer(
    id,
    function(input, output, session) {
      ns <- session$ns
      
      observeEvent(input$kfold, {
        req(input$kfold)
        if (input$kfold < 2) {
          updateNumericInput(session, "kfold", value = 2)
        } else if (input$kfold > 20) {
          updateNumericInput(session, "kfold", value = 20)
        }
      })
      
      observeEvent(input$kfold, {
        if (is.na(input$kfold) || input$kfold == "") {
          shinyjs::disable("trainModel")
          showNotification("Please enter a valid number of folds", type = "error")
        } else if (!is.na(input$kfold) || input$kfold > 1) {
          if (!is.na(input$shuffle)) {
            shinyjs::enable("trainModel")
          }
        }
      })
      
      
      observeEvent(input$shuffle, {
        req(input$shuffle)
        if (input$shuffle < 1) {
          updateNumericInput(session, "shuffle", value = 1)
        } else if (input$shuffle > 20) {
          updateNumericInput(session, "shuffle", value = 20)
        }
      })
      
      observeEvent(input$shuffle, {
        if (is.na(input$shuffle) || input$shuffle == "") {
          shinyjs::disable("trainModel")
          showNotification("Please enter a valid number of repetitions", type = "error")
        } else if (!is.na(input$shuffle) || input$shuffle > 0) {
          if (!is.na(input$kfold)) {
            shinyjs::enable("trainModel")
          }
        }
      })
      
      metaRV <- reactiveValues(
        model_type      = NA,        # “Random Forest” …
        used_pca        = FALSE,
        n_components    = NA,        # if PCA
        var_threshold   = NA,        # if PCA
        split_percent   = NA,
        n_train         = NA,
        n_test          = NA,
        err_metrics     = NULL       # list returned by computeErrorMetrics(_CNN)
      )
      
      output$cvk <- renderUI({
        req(input$cvtype)
        if (input$cvtype == "cv") {
          layout_column_wrap(       
            numericInput(ns("kfold"), "Number of Folds",
                         min = 2, max = 20, value = 10),
            numericInput(ns("shuffle"), "Repetitions",
                         min = 1, max = 20, value = 10)
          )
        } else {
          NULL
        }
      })
      
      
      splitrat <- reactive({
        input$trainPercent / 100
      })
      
      observeEvent(input$trainModel, {
        shared$trainModel <- TRUE
      })
      
      observeEvent(input$trainType, {
        shared$trainType <- input$trainType
      })
      
      # computeErrorMetrics() and the training functions now live in
      # byo_train_model() (top of this file), which runs in a background process.
      
      ###### 1. Disable PCA if PLS selected ######
      observeEvent(input$trainType, {
        if (input$trainType == "Partial Least Squares" || input$trainType == "CNN") {
          shinyjs::disable("trainPCA")
          shinyjs::disable("variance")
          shinyjs::disable("useKNN")
        } else {
          shinyjs::enable("trainPCA")
          shinyjs::enable("variance")
          shinyjs::enable("useKNN")
        }
      })
      
      observeEvent(input$trainPCA, {
        if (input$trainPCA) {
          shinyjs::enable("useKNN")
        } else {
          shinyjs::disable("useKNN")
        }
      })
      
      observeEvent(input$useModel, {
        shared$cust_pca_model <- trainedPCA()
        shared$cust_main_model <- trainedModel()
        nav_select(id = "page_navbar",
                   selected = "custom_model",
                   session = session)
      })
      
      ###### 2. Reactive variable for uploaded data ######
      data_reactive <- reactiveVal(NULL)
      
      observeEvent(input$data, {
        req(input$data)
        df <- read.csv(input$data$datapath, header = TRUE, stringsAsFactors = FALSE, check.names = FALSE)
        data_reactive(df)
        if (input$res_var %in% names(df)) {
          shinyjs::enable("trainModel")
        } else {
          showNotification("Response variable not found in uploaded data", type = "error")
          shinyjs::disable("trainModel")
          return(NULL)
        }
      })
      
      observeEvent(input$trainType, {
        req(input$trainType)
        shared$trainType <- input$trainType
      })
      
      ###### 6. Reactives: store trained model & PCA ######
      trainedModel <- reactiveVal(NULL)
      trainedPCA   <- reactiveVal(NULL)
      
      ###### 7. Plot Outputs ######
      # The plot used to be set up inside this observer, which only ran when
      # shared$trainModel switched to 1. Since training moved to the
      # background, the Train Model handler resets that flag in the same
      # update, so the observer never ran and the plot stayed blank. The plot
      # now always exists and draws once trainedModel() is set.
      # observeEvent(isTRUE(shared$trainModel == 1), {
      #   req(isTRUE(shared$trainModel == 1))   # bail unless the flag is really set
      #   req(shared$trainType)                 # bail unless a model type is chosen
      #   doPCA <- if (shared$trainType %in% c("Partial Least Squares", "CNN")) {
      #     FALSE
      #   } else {
      #     isTRUE(input$trainPCA)
      #   }
        output$trainedModelPlot <- renderPlot({
          mod <- trainedModel()
          req(mod)
          df  <- if (is.data.frame(mod$pred_obs)) {
            mod$pred_obs                     # no-PCA case
          } else if (is.list(mod$model) &&
                     is.data.frame(mod$model$pred_obs)) {
            mod$model$pred_obs               # PCA case
          } else {
            return(NULL)                     # nothing to plot
          }
          
          ggplot(df, aes(observed, predicted)) +
            geom_point(color = "red", alpha = 0.7, size = 2) +
            geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
            coord_equal() +
            labs(
              title = "Predicted vs Observed",
              x     = "Observed",
              y     = "Predicted"
            ) +
            theme_minimal(base_size = 14) +
            theme(
              aspect.ratio = 1,
              panel.border = element_rect(        # ← the border itself
                colour = "black",                 #   any hex/colour name
                fill   = NA,                      #   keep panel transparent
                linewidth = 0.8                   #   adjust thickness as desired
              ),
              panel.background = element_blank(), # keep it clean
              panel.grid.major = element_line(colour = "#eaeaea"), # optional grid
              panel.grid.minor = element_blank()
            )
        })


      # })

      output$trainedModelPCA <- renderPlot({
        req(trainedModel())
        mod <- trainedModel()
        if (!is.list(mod) || is.null(mod$pca)) {
          return(NULL)
        }
        
        req(trainedPCA())
        pca_obj <- trainedPCA()
        pca_df <- as.data.frame(pca_obj$x)
        if (ncol(pca_df) < 2) return(NULL)
        cum_var <- cumsum(pca_obj$sdev^2) / sum(pca_obj$sdev^2)
        xlab_str <- paste0("PC1 (", round(cum_var[1]*100, 2), "%)")
        ylab_str <- paste0("PC2 (", round(cum_var[2]*100, 2), "%)")
        ggplot(pca_df, aes(x = PC1, y = PC2)) +
          # theme_dsh() + 
          # scale_color_dsh() +
          geom_point(alpha = 1, color = "red", size = 4) +
          theme_minimal() +
          labs(x = xlab_str, y = ylab_str, title = "PCA Plot of Training Data")
      })
      
      ###### 8. Train: prepare here, train in the background ######
      # The background job (byo_train_model via start_byo_training). Bound to
      # the Train Model button, which stays disabled while it runs.
      # train_task <- ExtendedTask$new(start_byo_training)
      # Drop the result quietly if the user has left by the time it finishes
      # (background_tasks.R)
      train_task <- ExtendedTask$new(drop_result_if_session_ended(start_byo_training, session))
      bslib::bind_task_button(train_task, "trainModel")
      # Don't disconnect this session for inactivity while it trains (load_balancer.R)
      if (exists("lb_register_task")) lb_register_task(session, train_task)
      
      # Settings the running job was started with, so the plots, metadata
      # and download match what was trained even if inputs change meanwhile.
      job_info <- reactiveVal(NULL)
      
      observeEvent(input$trainModel, {
        shared$trainModel <- 0
        req(shared$trainType)
        df <- data_reactive()
        if (is.null(df)) {
          showNotification("Please upload data before training", type = "error")
          return()
        }
        if (!input$res_var %in% names(df)) {
          showNotification("Response variable not found in uploaded data", type = "error")
          return()
        }
        
        train_type <- shared$trainType
        doPCA <- if (train_type %in% c("Partial Least Squares", "CNN")) FALSE else isTRUE(input$trainPCA)
        
        # A CNN is saved to this file by the background process (see byo_train_model)
        cnn_file <- if (train_type == "CNN") {
          job_dir <- tempfile("byo_cnn_")
          dir.create(job_dir)
          file.path(job_dir, "cnn_model.keras")
        } else NULL
        
        job_info(list(
          train_type    = train_type,
          do_pca        = doPCA,
          var_threshold = input$variance,
          split_percent = input$trainPercent,
          split_ratio   = splitrat(),
          res_var       = input$res_var,
          data          = df
        ))
        train_task$invoke(list(
          data           = df,
          train_type     = train_type,
          do_pca         = doPCA,
          var_thresh     = input$variance,
          train_percent  = splitrat(),
          res_var        = input$res_var,
          cv_type        = input$cvtype,
          kfold          = input$kfold,
          repeats        = input$shuffle,
          params         = list(ntree = shared$ntree, components = shared$components,
                                cost = shared$cost, gamma = shared$gamma,
                                committees = shared$committees, neighbors = shared$neighbors),
          cnn_model_file = cnn_file
        ))
      })
      
      # Show the results when the background job finishes.
      observeEvent(train_task$status(), {
        status <- train_task$status()
        if (status == "error") {
          # The background process itself failed (e.g. it was stopped or ran
          # out of memory); errors during training come back as ok = FALSE.
          msg <- tryCatch({ train_task$result(); "unknown error" },
                          error = function(e) conditionMessage(e))
          showNotification(paste("Error during model training:", msg), type = "error")
          return()
        }
        if (status != "success") return()
        
        res  <- train_task$result()
        info <- job_info()
        if (!isTRUE(res$ok)) {
          showNotification(res$error, type = "error")
          return()
        }
        trainedModel(res$model)
        trainedPCA(res$pca)
        
        ## --------------------------------------------------------------
        ## Save facts for the metadata file
        ## --------------------------------------------------------------
        doPCA <- info$do_pca
        metaRV$model_type    <- info$train_type
        metaRV$used_pca      <- doPCA
        metaRV$n_components  <- if (doPCA) trainedModel()$num_components else NA
        metaRV$var_threshold <- if (doPCA) info$var_threshold else NA
        metaRV$split_percent <- info$split_percent
        metaRV$n_train       <- sum(sample.split(info$data[[info$res_var]],
                                                 SplitRatio = info$split_ratio))
        metaRV$n_test        <- nrow(info$data) - metaRV$n_train
        if (identical(info$train_type, "CNN")) {
          metaRV$err_metrics <- trainedModel()$errorMetrics
        } 
        else if (is.list(trainedModel()) && !is.null(trainedModel()$model)) {
          metaRV$err_metrics <- trainedModel()$model$errorMetrics
        } else {
          metaRV$err_metrics <- trainedModel()$errorMetrics
        }
        
        showNotification(
          ui = paste(info$train_type, "model training complete!"),
          duration = 5,
          type = "message"
        )
      })
      
      ###### 9. Download Handler ######
      output$downloadModel <- downloadHandler(
        filename = function() sprintf("%s_%s.zip",
                                      gsub(' ', '_', metaRV$model_type),
                                      Sys.Date()),
        
        content = function(file) {
          req(trainedModel())
          
          tmpdir <- tempdir()
          
          ## ---- 1.  save model(s) ------------------------------------------------
          if (metaRV$model_type == "CNN") {
            # The background process already saved the CNN (save_model_tf)
            # as cnn_model.keras in its own folder; copy it in for zipping.
            unlink(file.path(tmpdir, "cnn_model.keras"), recursive = TRUE)
            file.copy(trainedModel()$keras_model_file, tmpdir, recursive = TRUE)
            model_files <- "cnn_model.keras"
          } else if (!metaRV$used_pca || metaRV$model_type == "Partial Least Squares") {
            saveRDS(trainedModel(), file.path(tmpdir, "model.rds"))
            model_files <- "model.rds"
          } else {                              # main + PCA
            saveRDS(trainedModel(), file.path(tmpdir, "main_model.rds"))
            saveRDS(trainedPCA(),   file.path(tmpdir, "pca_model.rds"))
            model_files <- c("main_model.rds", "pca_model.rds")
          }
          
          ## ---- 2.  write metadata.txt ------------------------------------------
          em <- metaRV$err_metrics
          mtxt <- paste(
            "Project      : Custom MIR model training",
            "\nDate         :", format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
            "\nModel type   :", metaRV$model_type,
            if (metaRV$used_pca)
              sprintf("\n  ├─ PCA components : %d (≥ %.2f variance)",
                      metaRV$n_components, metaRV$var_threshold),
            sprintf("\nData split   : %d%% train / %d%% test  (%d / %d samples)",
                    metaRV$split_percent,
                    100 - metaRV$split_percent,
                    metaRV$n_train, metaRV$n_test),
            "\n\nError metrics:",
            sprintf("\n  • R² (cal / val)        : %.3f / %.3f", em$R2.cal,   em$R2.val),
            sprintf("\n  • RMSE (cal / val)      : %.3f / %.3f", em$RMSE.cal, em$RMSE.val),
            sprintf("\n  • RPD  (cal / val)      : %.3f / %.3f", em$RPD.cal,  em$RPD.val),
            sprintf("\n  • RPIQ (cal / val)      : %.3f / %.3f", em$RPIQ.cal, em$RPIQ.val),
            sprintf("\n  • ME / MEC / CCC (val)  : %.3f / %.3f / %.3f",
                    em$ME.val, em$MEC.val, em$CCC.val),
            "\n\nSoftware     : R", getRversion(), "(caret, randomForest, keras, etc.)"
          )
          writeLines(mtxt, file.path(tmpdir, "metadata.txt"))
          
          ## ---- 3.  zip & stream -------------------------------------------------
          old <- setwd(tmpdir); on.exit(setwd(old), add = TRUE)
          zip(zipfile = file,
              files   = c(model_files, "metadata.txt"))
        },
        
        contentType = "application/zip"
      )
      
      
      output$model_error_ui <- renderUI({
        req(trainedModel())
        if (is.list(trainedModel()) &&
            "model" %in% names(trainedModel()) && 
            !inherits(trainedModel(), "train")) {
          em <- trainedModel()$model$errorMetrics
        } else {
          em <- trainedModel()$errorMetrics
        }
        
        validate(need(!is.null(em), "No error metrics found."))
        
        tags$div(
          class = "card",
          style = "margin: 15px; box-shadow: 2px 2px 6px #ccc;",
          tags$div(
            class = "card-header",
            tags$h4("Model Error Metrics", style = "margin: 0;")
          ),
          tags$div(
            class = "card-body",
            tags$table(
              class = "table table-striped table-bordered",
              tags$thead(
                tags$tr(
                  tags$th("Metric"),
                  tags$th("Calibration"),
                  tags$th("Validation")
                )
              ),
              tags$tbody(
                tags$tr(
                  tags$td("R2"),
                  tags$td(round(em$R2.cal, 2)),
                  tags$td(round(em$R2.val, 2))
                ),
                tags$tr(
                  tags$td("RMSE"),
                  tags$td(round(em$RMSE.cal, 2)),
                  tags$td(round(em$RMSE.val, 2))
                ),
                tags$tr(
                  tags$td("RPD"),
                  tags$td(round(em$RPD.cal, 2)),
                  tags$td(round(em$RPD.val, 2))
                ),
                tags$tr(
                  tags$td("RPIQ"),
                  tags$td(round(em$RPIQ.cal, 2)),
                  tags$td(round(em$RPIQ.val, 2))
                ),
                tags$tr(
                  tags$td("ME"),
                  tags$td("-"),
                  tags$td(round(em$ME.val, 2))
                ),
                tags$tr(
                  tags$td("MEC"),
                  tags$td("-"),
                  tags$td(round(em$MEC.val, 2))
                ),
                tags$tr(
                  tags$td("CCC"),
                  tags$td("-"),
                  tags$td(round(em$CCC.val, 2))
                )
              )
            )
          )
        )
      })
    }
  )
}
