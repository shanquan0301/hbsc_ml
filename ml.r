#dat_ml-------------------
dat_ml <- dat_use2 %>% filter(gender_girl == as.logical(gender) , grade_cat == grade)
cat("dat_ml...done\n")
res_final[[gender]][[grade]] <- list()
#set the train and test data sets-----------------
set.seed(1234)
sample <- createDataPartition(dat_ml$outc, p=0.80, list = TRUE)
sample <- sample$Resample1
sample_left <- setdiff(1:nrow(dat_ml), sample)
train_all <- dat_ml[sample, ] %>% select(any_of(str_variables), outc) #just the samples
test_all  <- dat_ml[-sample, ] %>% select(any_of(str_variables), outc) #everything but the samples

cat("train and test datasets...done\n")
#res_rfe, selectedVars_all----------------
if(exists("cl") && inherits(cl, "cluster")) {
  try(stopCluster(cl), silent = TRUE)
}

#Recursive Feature Elimination (RFE) to select the most relevant predictors---------------
n_cores <- 15 #detectCores() - 1
cl <- makeCluster(n_cores)
registerDoParallel(cl)
clusterEvalQ(cl, {
  library(caret)
  library(randomForest)
  library(ranger)
  library(pROC)
  library(dplyr)
})
# Customize caretFuncs to use ROC AUC
customCaretFuncs <- caretFuncs
customCaretFuncs$summary <- twoClassSummary # Add summary function for ROC

trainControlROC <- trainControl(
  method = "cv",               # Cross-validation
  number = 5,                 # 10-fold CV
  classProbs = TRUE,           # Enable class probabilities
  allowParallel = TRUE,
  #sampling = "smote",
  summaryFunction = twoClassSummary # Use twoClassSummary for ROC, Sens, Spec
)

# Modify the train function to include trainControlROC
customCaretFuncs$fit <- function(x, y, first, last, ...) {
  train(x = x, y = y, method = "ranger", metric = "ROC", trControl = trainControlROC,
        importance = "impurity",
        #probability = TRUE,
        num.threads = 1)
}

# Define RFE control with custom caretFuncs
rfeControl <- rfeControl(
  functions = customCaretFuncs,  # Use custom functions
  method = "cv",                 # Cross-validation
  number = 5,                    # Number of folds
  allowParallel = TRUE,
  verbose = TRUE                 # Show progress
)

# Perform RFE
# Export necessary objects to all cluster workers
clusterExport(cl, c("trainControlROC", "customCaretFuncs", "rfeControl", "train_all"))
set.seed(123)
res_rfe <- rfe(
  x = train_all %>% select(-outc), # Predictor variables, but not inlcuding umap
  train_all$outc,                # Target variable
  sizes = c(15:25),                       # Number of predictors to test
  rfeControl = rfeControl
)
cat("rfe...done\n")

stopCluster(cl)
registerDoSEQ()  # Reset to sequential processing
# View selected variables
print(res_rfe$optVariables)

# View performance metrics
print(res_rfe$results)
#get the selected variables----------
selectedVars_all <- res_rfe$optVariables

print(str_glue("Total {length(selectedVars_all)} varilabes were selected: {str_c(selectedVars_all, collapse = ', ')}"))

#res_prepare, put all reuslts in to list----------------
res_prepare <- list(
  #data used---------
  train_all = train_all,
  test_all = test_all,

  #selected variables-------
  ref_results = res_rfe,
  selectedVars = selectedVars_all
)

res_final[[gender]][[grade]][["prepare"]] <- res_prepare

cat("store the rfe results...done\n")
#all variables<<<<<<<<<------------------
selectedVars <- selectedVars_all
if(exists("cl") && inherits(cl, "cluster")) {
  try(stopCluster(cl), silent = TRUE)
}

#ml<<<<<<<<<<<<<<<<<<<<<<<<<<---------------
#update the train and test dateset-----------
train <- train_all[, c(selectedVars, "outc")]
test  <- test_all[, c(selectedVars, "outc")]


#new formulat based on selected varialbes
str_formula <- str_glue("outc ~ {str_c(selectedVars, collapse = ' + ')}")
#Paramateris for ML, Run algorithms using 5-fold cross validation-------
MySummary  <- function(data, lev = NULL, model = NULL){
  a1 <- defaultSummary(data, lev, model)
  b1 <- twoClassSummary(data, lev, model)
  c1 <- prSummary(data, lev, model)
  out <- c(a1, b1, c1)
  out}

control <- trainControl(method="cv", 
                        savePredictions = TRUE,
                        summaryFunction = MySummary,
                        classProbs = TRUE,
                        allowParallel = TRUE, 
                        sampling = "smote",
                        verbose = FALSE,
                        number = 5)
#metric <- c("Accuracy", "logLoss", "ROC")
# Set up parallel processing
n_cores <- 15 # detectCores() - 1
cl <- makeCluster(n_cores)
registerDoParallel(cl)
# Export necessary objects to all cluster workers
clusterExport(cl, c("MySummary", "control", "rfeControl"))
#start train--------
# a) linear algorithms------
set.seed(7)
print("lda") #shrinkage-based LDA (from packages like sda)
fit.lda <- train(as.formula(str_formula), 
                 data = train, method = "sda", trControl = control)

set.seed(7)
print("glm")
fit.glm <- train(as.formula(str_formula), 
                 data = train, method = "glm", family="binomial", trControl = control)

# b) nonlinear algorithms-------
# CART, decision tree-----------
set.seed(7)
print("cart")
fit.cart <- train(as.formula(str_formula),
                  data=train, method="xgbTree",
                  #tuneGrid = data.frame(cp = c(0.03)),
                  tuneLength = 5,         # Number of hyperparameter combinations to try
                  verbosity = 0,
                  trControl=control)

# kNN---------------
print("knn")
set.seed(7)
fit.knn <- train(as.formula(str_formula),
                 data=train,
                 method="knn",
                 trControl=control)

# nn----------------
set.seed(7)
print("nn")
# Define a bagged neural network model
fit.nn <- train(
  as.formula(str_formula),
  data = trainNorm,
  method = "bag",
  bagControl = bagControl(
    fit = train,
    predict = predict,
    aggregate = function(x) {   # Aggregation function for classification
      apply(x, 1, function(row) names(which.max(table(row))))
    }
  ),
  trControl = control
)

# naive bayes---------------
set.seed(7)
print("nb")
fit.nb <- train(as.formula(str_formula),
                data=train,
                method = "naive_bayes",
                tuneGrid = expand.grid(usekernel = c(TRUE, FALSE),
                                       laplace = c(0, 0.5, 1),
                                       adjust = c(0.75, 1, 1.25, 1.5)),
                trControl=control)

# c) advanced algorithms-----------------
# SVM----------
set.seed(7)
print("svm")
# Define custom grid for hyperparameter tuning
grid <- expand.grid(
  C = c(0.1, 1, 10),         # Regularization parameter
  sigma = c(0.01, 0.05, 0.1) # RBF kernel width
)
fit.svm <- train(as.formula(str_formula),
                 data=train, method="svmRadial", #preProcess = c('center','scale'),
                 tuneGrid = grid,
                 trControl=control)

# Random Forest-------------------
set.seed(7)
print("rf")
# Grid search for hyperparameter tuning
grid <- expand.grid(mtry = c(2, 4, 6, 8))
fit.rf <- train(as.formula(str_formula),
                data=train, method="rf",
                tuneGrid = grid,
                trControl=control)

# Stop cluster
stopCluster(cl)
registerDoSEQ()
#results of train-----------
results <- resamples(list(lda = fit.lda, 
                          glm = fit.glm,
                          cart = fit.cart, 
                          knn = fit.knn, 
                          nn = fit.nn,
                          nb = fit.nb,
                          svm = fit.svm, 
                          rf = fit.rf))

#test--------------------------
cat("begin test...\n")
# evaluate the performance of machine learning models-------
for (i in c("fit.lda", "fit.glm", 
            "fit.cart", 
            "fit.knn", 
            "fit.nn", "fit.nb", 
            "fit.svm", "fit.rf")){
  print(i)
  test_use <- test
  
  eval(parse(text = str_glue("predictions <- predict({i}, test_use)")))
  eval(parse(text = str_glue("prob <- predict({i}, test_use, type = 'prob')")))
  mdat <- cbind(data.frame(obs = test_use$outc, pred = predictions),
                prob)
  
  res <- c(twoClassSummary(mdat, lev = levels(test_use$outc)),
           prSummary(mdat, lev = levels(test_use$outc)),
           confusionMatrix(predictions, test_use$outc)$overall)
  res <- as.data.frame(t(res))
  res$model <- i
  res_try <- try(roc(predictor = prob$Yes,
                     response = test_use$outc,
                     smooth = TRUE,
                     direction = ">",
                     smooth.method="binormal",
                     levels=levels(test_use$outc)), silent = TRUE)
  
  if("try-error" %in% class(res_try)){
    mdat <- roc(predictor = prob$Yes,
                response = test_use$outc,
                smooth = TRUE,
                direction = ">",
                smooth.method="density",
                levels=levels(test_use$outc))
  }
  
  if(!"try-error" %in% class(res_try)){
    mdat <- roc(predictor = prob$Yes,
                response = test_use$outc,
                smooth = TRUE,
                direction = ">",
                smooth.method="binormal",
                levels=levels(test_use$outc))
  }
  
  res_roc <- data.frame(sen = mdat$sensitivities,
                        spe = mdat$specificities,
                        model = i)
  
  if(i == "fit.lda") {
    res_mid <- res; 
    dat_roc_mid <- res_roc}
  if(i != "fit.lda") {
    res_mid <- bind_rows(res_mid, res)
    dat_roc_mid <- bind_rows(dat_roc_mid, res_roc)}
}

dat_roc <- dat_roc_mid

cat("test...done\n")
#get probability-------------
cat("get probability...\n")
for (i in c("fit.lda", "fit.glm",
            "fit.cart", "fit.knn", "fit.nn", "fit.nb",
            "fit.svm", "fit.rf")){
  
  if(i %in% c("fit.lda", "fit.glm", "fit.knn", "fit.nn", "fit.svm")){
    dat_prob <- bind_rows(train %>% mutate(id = sample), 
                          test %>% mutate(id = sample_left))
    dat_prob <- dat_prob %>% arrange(id)
  } else {
    dat_prob <- bind_rows(train %>% mutate(id = sample), 
                          test %>% mutate(id = sample_left))
  }
  dat_prob <- dat_prob %>% arrange(id)
  eval(parse(text = str_glue("res <- predict({i}, dat_prob, type = 'prob')")))
  res$rid <- dat_prob$rid
  res$model <- i
  if(i == "fit.lda") {res_mid <- res}
  if(i != "fit.lda") {res_mid <- bind_rows(res_mid, res)}
}
res_prop <- res_mid

cat("probability...done\n")
#restore the ml results------
#put all reuslts in to list----------------
res_results <- list(
  #used variables------
  used_vars = selectedVars,
  #results from training-----
  trained_models = list(
    lda = fit.lda, 
    glm = fit.glm,
    cart = fit.cart, 
    knn = fit.knn, 
    nn = fit.nn,
    nb = fit.nb,
    svm = fit.svm, 
    rf = fit.rf
  ),
  trained_summary = results,
  
  #results from test-----
  test_results = list(
    test_results = res_test,
    test_prop = res_prop,
    test_roc = dat_roc
  )
)
res_final[[gender]][[grade]][["result"]] <- res_results

cat("store the train and test results...done\n")
#get the shape value-----------------------
cat("get the shap value...\n")
# #find the best model-----
res <- res_final[[gender]][[grade]][["result"]]$test_results$test_results
best_model <- res$model[res$ROC == max(res$ROC)]

print(str_glue("the best model is {best_model}"))
best_model <- eval(parse(text = str_glue("{best_model}")))
# Prepare data (remove outcome variable)
X_train <- train %>% select(-outc)
X_explain <- test %>% select(-outc)

# Function to calculate permutation-based feature importance (SHAP-like)
calculate_permutation_importance_fast <- function(model, X_test, y_test, n_samples = 100) {
  n_samples <- min(n_samples, nrow(X_test))
  X_subset <- X_test[1:n_samples, ]
  
  baseline_pred <- predict(model, X_subset, type = "prob")[, "Yes"]
  
  results <- vector("list", ncol(X_subset))
  
  for (i in seq_along(X_subset)) {
    feature_name <- colnames(X_subset)[i]
    X_perturbed <- X_subset
    
    if (is.numeric(X_subset[[i]])) {
      X_perturbed[, i] <- mean(X_subset[[i]], na.rm = TRUE)
    } else {
      mode_val <- names(sort(table(X_subset[[i]]), decreasing = TRUE))[1]
      X_perturbed[, i] <- mode_val
    }
    
    perturbed_pred <- predict(model, X_perturbed, type = "prob")[, "Yes"]
    shap_values <- baseline_pred - perturbed_pred
    
    results[[i]] <- data.frame(
      feature = feature_name,
      sample_id = seq_len(n_samples),
      shap_value = shap_values,
      feature_value = as.numeric(X_subset[[i]])
    )
  }
  
  do.call(rbind, results)
}

# Calculate SHAP-like values-----------
cat("Starting SHAP-like calculation...\n")
shap_data <- calculate_permutation_importance(
  model = best_model, 
  X_test = X_explain, 
  y_test = test$outc,
  n_samples = 400
)

res_final[[gender]][[grade]][["shap"]] <- shap_data

cat("get the shap value...done\n")
