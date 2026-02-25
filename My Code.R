#----------------------------------- Library -----------------------------------

library(dplyr)
library(forcats)
library(caret)
library(nnet)
library(forcats)
library(pROC)
library(PRROC)
library(recipes)
library(dplyr)
library(caret)
library(ranger) 
library(pmsampsize)
library(VIM)  
library(mice)
#-----------------------------------Data Source --------------------------------

setwd("/Users/mohammad/Desktop/Thesis/Thesis/SPARCS/Data/")

hospdata_2019<- read.csv("Hospital_Inpatient_Discharges__SPARCS_De-Identified___2019.csv",
                   stringsAsFactors = F,header=T,sep=",")
hospdata_2019 <- hospdata_2019[hospdata_2019$CCSR.Diagnosis.Description == 
                             "ACUTE HEMORRHAGIC CEREBROVASCULAR DISEASE", ]

hospdata_2020<- read.csv("Hospital_Inpatient_Discharges__SPARCS_De-Identified___2020.csv",
                         stringsAsFactors = F,header=T,sep=",")
hospdata_2020 <- hospdata_2020[hospdata_2020$CCSR.Diagnosis.Description == 
                               "ACUTE HEMORRHAGIC CEREBROVASCULAR DISEASE", ]

hospdata_2021<- read.csv("Hospital_Inpatient_Discharges__SPARCS_De-Identified___2021.csv",
                         stringsAsFactors = F,header=T,sep=",")
hospdata_2021 <- hospdata_2021[hospdata_2021$CCSR.Diagnosis.Description == 
                               "Acute hemorrhagic cerebrovascular disease", ]

hospdata_2022<- read.csv("Hospital_Inpatient_Discharges__SPARCS_De-Identified___2022.csv",
                         stringsAsFactors = F,header=T,sep=",")
hospdata_2022 <- hospdata_2022[hospdata_2022$CCSR.Diagnosis.Description == 
                               "Acute hemorrhagic cerebrovascular disease", ]

hospdata_2023<- read.csv("Hospital_Inpatient_Discharges__SPARCS_De-Identified___2023.csv",
                         stringsAsFactors = F,header=T,sep=",")
hospdata_2023 <- hospdata_2023[hospdata_2023$CCSR.Diagnosis.Description == 
                               "Acute hemorrhagic cerebrovascular disease", ]

ny_hospdata <- rbind(hospdata_2019,hospdata_2020,hospdata_2021,hospdata_2022,hospdata_2023)
ny_hospdata <- ny_hospdata[!duplicated(ny_hospdata), ]

write.csv(ny_hospdata,"ny_hospdata.csv")
ny_hospdata <- read.csv("ny_hospdata.csv",
                        stringsAsFactors = F,header=T,sep=",")

#-----------------------------------Data Clean ---------------------------------

ny_hospdata$Dead <- ifelse(ny_hospdata$Patient.Disposition =="Expired" ,1,0)
ny_hospdata$Length.of.Stay <- trimws(ny_hospdata$Length.of.Stay)
ny_hospdata$Length.of.Stay[ny_hospdata$Length.of.Stay == "120 +"] <- "120"
ny_hospdata$Length.of.Stay <- as.numeric(ny_hospdata$Length.of.Stay)
ny_hospdata <- subset(ny_hospdata, !is.na(Length.of.Stay))
ny_hospdata <- ny_hospdata[ny_hospdata$Type.of.Admission != "Newborn", ]
ny_hospdata <- ny_hospdata[ny_hospdata$Type.of.Admission != "Not Available", ]

#--------------------   Check Data Clean Based PROBAST + AI  -------------------
# Sample Size 
prop.table(table(ny_hospdata$Dead))
nrow(ny_hospdata)
table(ny_hospdata$Dead)  
n_total <- nrow(ny_hospdata)
events <- sum(ny_hospdata$Dead == 1)
n_predictors_small <- 14  
epv_small <- events / n_predictors_small
cat("Total n:", n_total, "\nEvents:", events, "\nEPV small model:", round(epv_small,1), "\n")

# Missing Data
missing_summary <- function(df) {
  sapply(df, function(x) mean(is.na(x)) * 100)
}

selected_vars <- c("Hospital.Service.Area", "Age.Group", "Gender", "Race", "Ethnicity", 
                   "Type.of.Admission", "CCSR.Procedure.Description", "APR.Severity.of.Illness.Description",
                   "APR.Risk.of.Mortality", "APR.Medical.Surgical.Description",
                   "Emergency.Department.Indicator", "Length.of.Stay", "Dead")
print("Missing % per predictor:")
round(missing_summary(ny_hospdata[, selected_vars]), 2)
unique(ny_hospdata$Type.of.Admission)

#-----------------------------------Data Procedure -----------------------------

# Hospital.Service.Area
ny_hospdata$Hospital.Service.Area[ny_hospdata$Hospital.Service.Area == ""] <- NA
ny_hospdata <- ny_hospdata[!is.na(ny_hospdata$Hospital.Service.Area), ]
ny_hospdata$Hospital.Service.Area <- as.factor(ny_hospdata$Hospital.Service.Area)

# Age.Group
ny_hospdata$Age.Group <- factor(ny_hospdata$Age.Group,
                                levels = c("0 to 17", "18 to 29", "30 to 49", 
                                           "50 to 69", "70 or Older"), ordered = TRUE)
# Gender
ny_hospdata <- ny_hospdata %>% filter(Gender != "U")  
ny_hospdata$Gender <- as.factor(ny_hospdata$Gender)

# Race
ny_hospdata$Race <- as.factor(ny_hospdata$Race)

# Ethnicity
ny_hospdata$Ethnicity <- as.factor(ny_hospdata$Ethnicity)

# Admission
ny_hospdata$Type.of.Admission <- as.factor(ny_hospdata$Type.of.Admission)

# Procedure
ny_hospdata$Procedure <- ny_hospdata$CCSR.Procedure.Description
ny_hospdata$Procedure <- ifelse(is.na(ny_hospdata$Procedure) | trimws(ny_hospdata$Procedure)=="",
                                "Missing", trimws(ny_hospdata$Procedure))
ny_hospdata$Procedure <- fct_lump_n(factor(ny_hospdata$Procedure), n = 30, other_level = "Other")

# DRG
ny_hospdata$APR.DRG.Description <- factor(ny_hospdata$APR.DRG.Description)

# MDC
ny_hospdata$APR.MDC.Code <- NULL
ny_hospdata$APR.MDC.Description <- as.factor(ny_hospdata$APR.MDC.Description)

# Severity
ny_hospdata$APR.Severity.of.Illness.Description <- as.factor(ny_hospdata$APR.Severity.of.Illness.Description)

# Risky
ny_hospdata$APR.Risk.of.Mortality <- factor(
  ny_hospdata$APR.Risk.of.Mortality,
  levels = c("Minor", "Moderate", "Major", "Extreme"),
  ordered = TRUE
)

# Surgical
ny_hospdata$APR.Medical.Surgical.Description <- as.factor(ny_hospdata$APR.Medical.Surgical.Description)

#Emergency Department Indicator
ny_hospdata$Emergency.Department.Indicator <- as.factor(ny_hospdata$Emergency.Department.Indicator)

#Length.of.Stay
ny_hospdata$Length.of.Stay_Class <- cut(
  ny_hospdata$Length.of.Stay,
  breaks = c(-Inf, 2, 5, 10, 20, Inf),
  labels = c("0-2", "3-5", "6-10", "11-20", "21+"),
  right = TRUE,
  ordered_result = TRUE
)

#-----------------------------------Select Columns -----------------------------
selected_columns <- c(
  "Hospital.Service.Area", "Age.Group", "Gender",
  "Race", "Ethnicity", "Type.of.Admission",
  "Procedure",
  "APR.Severity.of.Illness.Description",
  "APR.Risk.of.Mortality",
  "APR.Medical.Surgical.Description",
  "Emergency.Department.Indicator",
  "Length.of.Stay_Class",
  "Dead"
)

#----------------------------------- Modeling ----------------------------------

model_df <- ny_hospdata[, selected_columns]
model_df$Dead <- factor(ifelse(model_df$Dead == 1, "Dead", "Alive"),
                        levels = c("Dead","Alive"))

set.seed(2026)
idx <- createDataPartition(model_df$Dead, p = 0.8, list = FALSE)
train_data <- model_df[idx, ]
test_data  <- model_df[-idx, ]

#----------------------------------- Formula ---------------------------------

model_formula <- Dead ~ .

model_formula_small_int <- Dead ~
  Age.Group + Gender + Type.of.Admission + Procedure +
  APR.Severity.of.Illness.Description + APR.Risk.of.Mortality +
  APR.Medical.Surgical.Description + Emergency.Department.Indicator +
  Length.of.Stay_Class +
  Age.Group:APR.Severity.of.Illness.Description +
  Age.Group:APR.Risk.of.Mortality +
  Emergency.Department.Indicator:Type.of.Admission +
  APR.Medical.Surgical.Description:Procedure


#----------------------------------- GLM Model ---------------------------------
ny_hospdata$Year <- as.factor(ny_hospdata$Discharge.Year)

model_df$Year <- ny_hospdata$Year[match(rownames(model_df), rownames(ny_hospdata))]
train_data <- model_df[model_df$Year %in% c("2019", "2020", "2021", "2022"), ]
test_external <- model_df[model_df$Year == "2023", ]

ctrl <- trainControl(
  method = "repeatedcv",
  number = 5,
  repeats = 3,
  classProbs = TRUE,
  summaryFunction = twoClassSummary,
  savePredictions = "final"
  ,sampling = "smote"
)

 
logit_cv_model <- train(
  form = model_formula_small_int,
  data = train_data,
  method = "glm",
  family = binomial(),
  metric = "ROC",
  trControl = ctrl
)

cv <- logit_cv_model$pred

thresholds <- seq(0.05, 0.6, by = 0.01)

score_tbl <- lapply(thresholds, function(t){
  pred <- factor(ifelse(cv$Dead >= t, "Dead", "Alive"), levels=c("Dead","Alive"))
  cm <- confusionMatrix(pred, cv$obs, positive="Dead")
  data.frame(
    threshold = t,
    BalAcc = as.numeric(cm$byClass["Balanced Accuracy"])
  )
})

score_tbl <- do.call(rbind, score_tbl)
best_t <- score_tbl$threshold[which.max(score_tbl$BalAcc)]

p_dead <- predict(logit_cv_model, newdata = test_data, type = "prob")[, "Dead"]
pred_class <- factor(ifelse(p_dead >= best_t, "Dead", "Alive"), levels=c("Dead","Alive"))

p_dead_ext <- predict(logit_cv_model, test_external, type="prob")[, "Dead"]
pred_ext <- factor(ifelse(p_dead_ext >= best_t, "Dead", "Alive"), levels=c("Dead", "Alive"))

# Results
cm <- confusionMatrix(pred_class, test_data$Dead, positive="Dead")
cm_ext <- confusionMatrix(pred_ext, test_external$Dead, positive="Dead")

roc_obj <- roc(response = test_data$Dead,
               predictor = p_dead,
               levels = c("Alive","Dead"),
               direction = "<")
roc_ext <- roc(test_external$Dead, p_dead_ext)

pr <- pr.curve(scores.class0 = p_dead[test_data$Dead=="Dead"],
               scores.class1 = p_dead[test_data$Dead=="Alive"],
               curve = FALSE)

pr_ext <- pr.curve(p_dead_ext[test_external$Dead=="Dead"], 
                   p_dead_ext[test_external$Dead=="Alive"], curve=FALSE)

y_test <- ifelse(test_data$Dead == "Dead", 1, 0)
brier_glm <- mean((p_dead - y_test)^2)

y_test_ext <- ifelse(test_external$Dead == "Dead", 1, 0)
brier_glm_ext <- mean((p_dead_ext - y_test_ext)^2)

best_t
print(cm)
print(cm_ext)
auc(roc_obj)
auc(roc_ext)
pr$auc.integral
pr_ext$auc.integral
brier_glm
brier_glm_ext

# RQ3
obs <- test_data %>%
  group_by(Hospital.Service.Area) %>%
  summarise(O = sum(Dead == "Dead"))

test_data$Expected <- p_dead

exp <- test_data %>%
  group_by(Hospital.Service.Area) %>%
  summarise(E = sum(Expected))

smr <- left_join(obs, exp, by="Hospital.Service.Area") %>%
  mutate(SMR = O / E)

rank_raw <- obs %>%
  mutate(rank_raw = rank(-O))

rank_adj <- smr %>%
  mutate(rank_adj = rank(-SMR))

rank_compare <- left_join(rank_raw, rank_adj, by="Hospital.Service.Area") %>%
  mutate(rank_shift = rank_raw - rank_adj)

cor(rank_compare$rank_raw,
    rank_compare$rank_adj,
    method="spearman")


#--------------------   Check Data Clean Based PROBAST + AI  -------------------
fairness_analysis <- test_data %>%
  mutate(
    pred_prob = p_dead,
    pred_class = pred_class,
    Gender = factor(Gender),
    Race = factor(Race, levels=c("White", "Black/African American", "Other")),  
    Age_Group = ifelse(Age.Group %in% c("70 or Older", "50 to 69"), "Old", "Young")
  ) %>%
  filter(!is.na(Gender), !is.na(Race)) %>%  
  group_by(Gender, Race, Age_Group) %>%
  summarise(
    n = n(),
    Dead_rate = mean(Dead=="Dead"),
    Sensitivity = mean(pred_class=="Dead" & Dead=="Dead") / mean(Dead=="Dead"),
    Specificity = mean(pred_class=="Alive" & Dead=="Alive") / mean(Dead=="Alive"),
    PPV = mean(pred_class=="Dead" & Dead=="Dead") / mean(pred_class=="Dead"),
    .groups = "drop"
  ) %>%
  mutate(
    Sens_diff = Sensitivity - mean(Sensitivity, na.rm=T),
    Spec_diff = Specificity - mean(Specificity, na.rm=T)
  )

print("Fairness by subgroup:")
print(fairness_analysis)
cat("Max Sens difference (fairness gap):", max(abs(fairness_analysis$Sens_diff), na.rm=T), "\n")





#----------------------------------- GLMNET Model ------------------------------

ctrl <- trainControl(
  method = "repeatedcv",
  number = 5,
  repeats = 3,
  classProbs = TRUE,
  summaryFunction = twoClassSummary,
  savePredictions = "final"
)

grid <- expand.grid(
  alpha = c(0, 0.5, 1),          # ridge, elastic net, lasso
  lambda = 10^seq(-4, 1, length = 30)
)

set.seed(2026)
glmnet_model <- train(
  model_formula,
  data = train_data,
  method = "glmnet",
  metric = "ROC",
  trControl = ctrl,
  preProcess = c("center", "scale"),
  tuneGrid = grid
)

glmnet_model$bestTune
max(glmnet_model$results$ROC)

cv <- glmnet_model$pred

thresholds <- seq(0.05, 0.6, by = 0.01)
score_tbl <- lapply(thresholds, function(t){
  pred <- factor(ifelse(cv$Dead >= t, "Dead", "Alive"), levels=c("Dead","Alive"))
  cm <- confusionMatrix(pred, cv$obs, positive="Dead")
  data.frame(threshold=t, BalAcc=as.numeric(cm$byClass["Balanced Accuracy"]))
})
score_tbl <- do.call(rbind, score_tbl)
best_t_glmnet <- score_tbl$threshold[which.max(score_tbl$BalAcc)]

p_dead_glmnet <- predict(glmnet_model, newdata = test_data, type="prob")[,"Dead"]
pred_glmnet <- factor(ifelse(p_dead_glmnet >= best_t_glmnet, "Dead", "Alive"), levels=c("Dead","Alive"))
cm_glmnet <- confusionMatrix(pred_glmnet, test_data$Dead, positive="Dead")

roc_obj2 <- roc(test_data$Dead, p_dead_glmnet, levels=c("Alive","Dead"), direction="<")

pr2 <- pr.curve(scores.class0 = p_dead_glmnet[test_data$Dead=="Dead"],
                scores.class1 = p_dead_glmnet[test_data$Dead=="Alive"])


y_test <- ifelse(test_data$Dead == "Dead", 1, 0)
brier_glmnet <- mean((p_dead_glmnet - y_test)^2)


best_t_glmnet
print(cm_glmnet)
auc(roc_obj2)
pr2$auc.integral
brier_glmnet


# RQ3
obs <- test_data %>%
  group_by(Hospital.Service.Area) %>%
  summarise(O = sum(Dead == "Dead"))

test_data$Expected <- p_dead

exp <- test_data %>%
  group_by(Hospital.Service.Area) %>%
  summarise(E = sum(Expected))

smr <- left_join(obs, exp, by="Hospital.Service.Area") %>%
  mutate(SMR = O / E)

rank_raw <- obs %>%
  mutate(rank_raw = rank(-O))

rank_adj <- smr %>%
  mutate(rank_adj = rank(-SMR))

rank_compare <- left_join(rank_raw, rank_adj, by="Hospital.Service.Area") %>%
  mutate(rank_shift = rank_raw - rank_adj)

cor(rank_compare$rank_raw,
    rank_compare$rank_adj,
    method="spearman")


#------------------------------------ XGB Model --------------------------------

rec <- recipe(Dead ~ ., data = train_data) %>%
  step_dummy(all_nominal_predictors(), one_hot = TRUE) %>%
  step_zv(all_predictors())

ctrl <- trainControl(
  method = "repeatedcv",
  number = 5,
  repeats = 3,
  classProbs = TRUE,
  summaryFunction = twoClassSummary,
  savePredictions = "final",
  verboseIter = FALSE
)


xgb_grid <- expand.grid(
  nrounds = c(200, 500),
  max_depth = c(2, 4, 6),
  eta = c(0.03, 0.1),
  gamma = c(0, 1),
  colsample_bytree = c(0.7, 1.0),
  min_child_weight = c(1, 5),
  subsample = c(0.7, 1.0)
)

set.seed(2026)
xgb_model <- train(
  rec,
  data = train_data,
  method = "xgbTree",
  #metric = "ROC",
  metric = "BalAcc",
  trControl = ctrl,
  tuneGrid = xgb_grid
)

xgb_model$bestTune
max(xgb_model$results$ROC)

cv <- xgb_model$pred

thresholds <- seq(0.05, 0.6, by = 0.01)

score_tbl <- lapply(thresholds, function(t){
  pred <- factor(ifelse(cv$Dead >= t, "Dead", "Alive"), levels=c("Dead","Alive"))
  cm <- confusionMatrix(pred, cv$obs, positive="Dead")
  data.frame(
    threshold = t,
    BalAcc = as.numeric(cm$byClass["Balanced Accuracy"]),
    Sens = as.numeric(cm$byClass["Sensitivity"]),
    Spec = as.numeric(cm$byClass["Specificity"]),
    PPV  = as.numeric(cm$byClass["Pos Pred Value"])
  )
})

score_tbl <- do.call(rbind, score_tbl)
best_t_xgb <- score_tbl$threshold[which.max(score_tbl$BalAcc)]

p_dead_xgb <- predict(xgb_model, newdata = test_data, type = "prob")[, "Dead"]

pred_xgb <- factor(ifelse(p_dead_xgb >= best_t_xgb, "Dead", "Alive"),
                   levels = c("Dead","Alive"))

cm_xgb <- confusionMatrix(pred_xgb, test_data$Dead, positive="Dead")

roc_xgb <- roc(test_data$Dead, p_dead_xgb, levels=c("Alive","Dead"), direction="<")


pr_xgb <- pr.curve(scores.class0 = p_dead_xgb[test_data$Dead=="Dead"],
                   scores.class1 = p_dead_xgb[test_data$Dead=="Alive"],
                   curve = FALSE)

best_t_xgb
print(cm_xgb)
auc(roc_xgb)
pr_xgb$auc.integral



#---------------------------------- Improve XGB

# Create class weights (4x weight for Dead minority class)
table(train_data$Dead)  # Check prevalence first
train_weights <- ifelse(train_data$Dead == "Dead", 4.0, 1.0)  # Adjust 4.0 if needed

# Standard control (no SMOTE)
ctrl_weights <- trainControl(
  method = "repeatedcv",
  number = 5,
  repeats = 3,
  classProbs = TRUE,
  summaryFunction = twoClassSummary,
  savePredictions = "final",
  verboseIter = FALSE
)

# Small grid
xgb_grid_small <- expand.grid(
  nrounds = 200,
  max_depth = c(3, 5),
  eta = 0.1,
  gamma = 0,
  colsample_bytree = 0.8,
  min_child_weight = 1,
  subsample = 0.8
)

# YOUR ORIGINAL RECIPE
rec <- recipe(Dead ~ ., data = train_data) %>%
  step_dummy(all_nominal_predictors(), one_hot = TRUE) %>%
  step_zv(all_predictors())

set.seed(2026)
xgb_weights_model <- train(
  rec,
  data = train_data,
  weights = train_weights,  # <-- WEIGHTS BOOST MINORITY CLASS
  method = "xgbTree",
  #metric = "ROC",
  metric="BalAcc",
  trControl = ctrl_weights,
  tuneGrid = xgb_grid_small
)

# SAME EVALUATION CODE
cv <- xgb_weights_model$pred
thresholds <- seq(0.05, 0.6, by = 0.01)
score_tbl <- lapply(thresholds, function(t){
  pred <- factor(ifelse(cv$Dead >= t, "Dead", "Alive"), levels=c("Dead","Alive"))
  cm <- confusionMatrix(pred, cv$obs, positive="Dead")
  data.frame(threshold=t, BalAcc=as.numeric(cm$byClass["Balanced Accuracy"]))
})
score_tbl <- do.call(rbind, score_tbl)
best_t_weights <- score_tbl$threshold[which.max(score_tbl$BalAcc)]

p_dead_weights <- predict(xgb_weights_model, newdata=test_data, type="prob")[,"Dead"]
pred_weights <- factor(ifelse(p_dead_weights >= best_t_weights, "Dead", "Alive"), levels=c("Dead","Alive"))
cm_weights <- confusionMatrix(pred_weights, test_data$Dead, positive="Dead")

roc_weights <- roc(test_data$Dead, p_dead_weights, levels=c("Alive","Dead"), direction="<")
pr_weights <- pr.curve(scores.class0=p_dead_weights[test_data$Dead=="Dead"],
                       scores.class1=p_dead_weights[test_data$Dead=="Alive"])

y_test <- ifelse(test_data$Dead == "Dead", 1, 0)
brier_xgb_w <- round(mean((p_dead_weights - y_test)^2), 4)

best_t_weights
print(cm_weights)
auc(roc_weights)
pr_weights$auc.integral
brier_xgb_w

# RQ3
obs <- test_data %>%
  group_by(Hospital.Service.Area) %>%
  summarise(O = sum(Dead == "Dead"))

test_data$Expected <- p_dead

exp <- test_data %>%
  group_by(Hospital.Service.Area) %>%
  summarise(E = sum(Expected))

smr <- left_join(obs, exp, by="Hospital.Service.Area") %>%
  mutate(SMR = O / E)

rank_raw <- obs %>%
  mutate(rank_raw = rank(-O))

rank_adj <- smr %>%
  mutate(rank_adj = rank(-SMR))

rank_compare <- left_join(rank_raw, rank_adj, by="Hospital.Service.Area") %>%
  mutate(rank_shift = rank_raw - rank_adj)

cor(rank_compare$rank_raw,
    rank_compare$rank_adj,
    method="spearman")

#------------------------------- Decision Tree Model ---------------------------

ctrl <- trainControl(
  method="repeatedcv", number=5, repeats=3,
  classProbs=TRUE, summaryFunction=twoClassSummary,
  savePredictions="final"
)

set.seed(2026)
dt_model <- train(
  #Dead ~ .,
  model_formula_small_int,
  data = train_data,
  method = "rpart",
  metric = "ROC",
  trControl = ctrl,
  tuneLength = 20
)

dt_model$bestTune
max(dt_model$results$ROC)

cv <- dt_model$pred
bt <- dt_model$bestTune
cv_best <- cv %>% filter(cp == bt$cp)

thresholds <- seq(0.05, 0.6, by=0.01)
score_list <- lapply(thresholds, function(t){
  pred <- factor(ifelse(cv_best$Dead >= t, "Dead","Alive"), levels=c("Dead","Alive"))
  cm <- confusionMatrix(pred, cv_best$obs, positive="Dead")
  data.frame(threshold=t, BalAcc=as.numeric(cm$byClass["Balanced Accuracy"]))
})

score_tbl <- do.call(rbind, score_list)
best_t_dt <- score_tbl$threshold[which.max(score_tbl$BalAcc)]

p_dead_dt <- predict(dt_model, newdata=test_data, type="prob")[,"Dead"]
pred_dt <- factor(ifelse(p_dead_dt >= best_t_dt, "Dead","Alive"), levels=c("Dead","Alive"))
cm_dt <- confusionMatrix(pred_dt, test_data$Dead, positive="Dead")

best_t_dt
print(cm_dt)
auc(roc(test_data$Dead, p_dead_dt, levels=c("Alive","Dead"), direction="<"))
pr.curve(p_dead_dt[test_data$Dead=="Dead"], p_dead_dt[test_data$Dead=="Alive"])$auc.integral


# RQ3
obs <- test_data %>%
  group_by(Hospital.Service.Area) %>%
  summarise(O = sum(Dead == "Dead"))

test_data$Expected <- p_dead

exp <- test_data %>%
  group_by(Hospital.Service.Area) %>%
  summarise(E = sum(Expected))

smr <- left_join(obs, exp, by="Hospital.Service.Area") %>%
  mutate(SMR = O / E)

rank_raw <- obs %>%
  mutate(rank_raw = rank(-O))

rank_adj <- smr %>%
  mutate(rank_adj = rank(-SMR))

rank_compare <- left_join(rank_raw, rank_adj, by="Hospital.Service.Area") %>%
  mutate(rank_shift = rank_raw - rank_adj)

cor(rank_compare$rank_raw,
    rank_compare$rank_adj,
    method="spearman")


#-------------------------- Random Forest -----------------------------------
ctrl <- trainControl(
  method = "repeatedcv",
  number = 5,
  repeats = 3,
  classProbs = TRUE,
  summaryFunction = twoClassSummary,
  savePredictions = "final"
)

rf_grid <- expand.grid(
  mtry = c(2, 4, 6, 8),           # number of variables sampled
  splitrule = c("gini", "extratrees"),
  min.node.size = c(5, 10)
)

set.seed(2026)
rf_model <- train(
  model_formula_small_int,  # <-- Interactions work perfectly here
  data = train_data,
  method = "ranger",        # <-- FASTER and BETTER than rpart
  metric = "ROC",
  trControl = ctrl,
  tuneGrid = rf_grid
)

# Results
rf_model$bestTune
max(rf_model$results$ROC)

# Threshold optimization (your original logic)
cv <- rf_model$pred
thresholds <- seq(0.05, 0.6, by = 0.01)
score_tbl_rf <- lapply(thresholds, function(t){
  pred <- factor(ifelse(cv$Dead >= t, "Dead", "Alive"), levels=c("Dead","Alive"))
  cm <- confusionMatrix(pred, cv$obs, positive="Dead")
  data.frame(
    threshold = t,
    BalAcc = as.numeric(cm$byClass["Balanced Accuracy"]),
    Sens = as.numeric(cm$byClass["Sensitivity"]),
    Spec = as.numeric(cm$byClass["Specificity"]),
    PPV = as.numeric(cm$byClass["Pos Pred Value"])
  )
})
score_tbl_rf <- do.call(rbind, score_tbl_rf)
best_t_rf <- score_tbl_rf$threshold[which.max(score_tbl_rf$BalAcc)]

# Test predictions
p_dead_rf <- predict(rf_model, newdata = test_data, type = "prob")[, "Dead"]
pred_rf <- factor(ifelse(p_dead_rf >= best_t_rf, "Dead", "Alive"), levels = c("Dead", "Alive"))
cm_rf <- confusionMatrix(pred_rf, test_data$Dead, positive = "Dead")

# Final metrics
roc_rf <- roc(test_data$Dead, p_dead_rf, levels = c("Alive", "Dead"), direction = "<")
pr_rf <- pr.curve(scores.class0 = p_dead_rf[test_data$Dead == "Dead"],
                  scores.class1 = p_dead_rf[test_data$Dead == "Alive"],
                  curve = FALSE)

# PRINT RESULTS
best_t_rf
print(cm_rf)
auc(roc_rf)
pr_rf$auc.integral


# RQ3
obs <- test_data %>%
  group_by(Hospital.Service.Area) %>%
  summarise(O = sum(Dead == "Dead"))

test_data$Expected <- p_dead

exp <- test_data %>%
  group_by(Hospital.Service.Area) %>%
  summarise(E = sum(Expected))

smr <- left_join(obs, exp, by="Hospital.Service.Area") %>%
  mutate(SMR = O / E)

rank_raw <- obs %>%
  mutate(rank_raw = rank(-O))

rank_adj <- smr %>%
  mutate(rank_adj = rank(-SMR))

rank_compare <- left_join(rank_raw, rank_adj, by="Hospital.Service.Area") %>%
  mutate(rank_shift = rank_raw - rank_adj)

cor(rank_compare$rank_raw,
    rank_compare$rank_adj,
    method="spearman")



#-------------------------- Support vector Machine Model -----------------------
rec_svm <- recipe(Dead ~ ., data=train_data) %>%
  step_dummy(all_nominal_predictors(), one_hot=TRUE) %>%
  step_zv(all_predictors()) %>%
  step_normalize(all_predictors())

ctrl <- trainControl(
  method="repeatedcv", number=3, repeats=1,
  classProbs=TRUE, summaryFunction=twoClassSummary,
  savePredictions="final"
)



set.seed(2026)
svm_model <- train(
  rec_svm,
  data=train_data,
  method="svmRadial",
  metric="ROC",
  trControl=ctrl,
  tuneLength=15
)

svm_model$bestTune
max(svm_model$results$ROC)

cv <- svm_model$pred
bt <- svm_model$bestTune
cv_best <- subset(cv, C == bt$C & sigma == bt$sigma)

thresholds <- seq(0.05, 0.6, by=0.01)
score_list <- lapply(thresholds, function(t){
  pred <- factor(ifelse(cv_best$Dead >= t, "Dead","Alive"), levels=c("Dead","Alive"))
  cm <- confusionMatrix(pred, cv_best$obs, positive="Dead")
  data.frame(threshold=t, BalAcc=as.numeric(cm$byClass["Balanced Accuracy"]))
})
score_tbl <- do.call(rbind, score_list)

best_t_svm <- score_tbl$threshold[which.max(score_tbl$BalAcc)]

p_dead_svm <- predict(svm_model, newdata=test_data, type="prob")[,"Dead"]
pred_svm <- factor(ifelse(p_dead_svm >= best_t_svm, "Dead","Alive"), levels=c("Dead","Alive"))
cm_svm <- confusionMatrix(pred_svm, test_data$Dead, positive="Dead")

best_t_svm
print(cm_svm)
auc(roc(test_data$Dead, p_dead_svm, levels=c("Alive","Dead"), direction="<"))
pr.curve(p_dead_svm[test_data$Dead=="Dead"], p_dead_svm[test_data$Dead=="Alive"])$auc.integral


# RQ3
obs <- test_data %>%
  group_by(Hospital.Service.Area) %>%
  summarise(O = sum(Dead == "Dead"))

test_data$Expected <- p_dead

exp <- test_data %>%
  group_by(Hospital.Service.Area) %>%
  summarise(E = sum(Expected))

smr <- left_join(obs, exp, by="Hospital.Service.Area") %>%
  mutate(SMR = O / E)

rank_raw <- obs %>%
  mutate(rank_raw = rank(-O))

rank_adj <- smr %>%
  mutate(rank_adj = rank(-SMR))

rank_compare <- left_join(rank_raw, rank_adj, by="Hospital.Service.Area") %>%
  mutate(rank_shift = rank_raw - rank_adj)

cor(rank_compare$rank_raw,
    rank_compare$rank_adj,
    method="spearman")


#------------------------------- Nurual Network  -------------------------------

rec_nn <- recipe(Dead ~ ., data = train_data) %>%
  step_dummy(all_nominal_predictors(), one_hot = TRUE) %>%
  step_zv(all_predictors()) %>%
  step_normalize(all_predictors())

ctrl <- trainControl(
  method = "repeatedcv",
  number = 5,
  repeats = 3,
  classProbs = TRUE,
  summaryFunction = twoClassSummary,
  savePredictions = "final"
)

set.seed(2026)
nn_grid <- expand.grid(
  size = c(3, 5, 7, 10),
  decay = c(0, 1e-4, 1e-3, 1e-2)
)

nn_model <- train(
  rec_nn,
  data = train_data,
  method = "nnet",
  metric = "ROC",
  trControl = ctrl,
  tuneGrid = nn_grid,
  trace = FALSE,
  maxit = 500
)

nn_model$bestTune
max(nn_model$results$ROC)

cv <- nn_model$pred
bt <- nn_model$bestTune
cv_best <- subset(cv, size == bt$size & decay == bt$decay)

thresholds <- seq(0.05, 0.6, by = 0.01)

score_list <- lapply(thresholds, function(t){
  pred <- factor(ifelse(cv_best$Dead >= t, "Dead", "Alive"), levels=c("Dead","Alive"))
  cm <- confusionMatrix(pred, cv_best$obs, positive="Dead")
  data.frame(
    threshold = t,
    BalAcc = as.numeric(cm$byClass["Balanced Accuracy"]),
    Sens = as.numeric(cm$byClass["Sensitivity"]),
    Spec = as.numeric(cm$byClass["Specificity"]),
    PPV  = as.numeric(cm$byClass["Pos Pred Value"])
  )
})

score_tbl <- do.call(rbind, score_list)
best_t_nn <- score_tbl$threshold[which.max(score_tbl$BalAcc)]

p_dead_nn <- predict(nn_model, newdata = test_data, type = "prob")[, "Dead"]

pred_nn <- factor(ifelse(p_dead_nn >= best_t_nn, "Dead", "Alive"),
                  levels = c("Dead","Alive"))

cm_nn <- confusionMatrix(pred_nn, test_data$Dead, positive="Dead")

roc_nn <- roc(test_data$Dead, p_dead_nn, levels=c("Alive","Dead"), direction="<")

pr_nn <- pr.curve(scores.class0 = p_dead_nn[test_data$Dead=="Dead"],
                  scores.class1 = p_dead_nn[test_data$Dead=="Alive"],
                  curve = FALSE)

best_t_nn
print(cm_nn)
auc(roc_nn)
pr_nn$auc.integral


# RQ3
obs <- test_data %>%
  group_by(Hospital.Service.Area) %>%
  summarise(O = sum(Dead == "Dead"))

test_data$Expected <- p_dead

exp <- test_data %>%
  group_by(Hospital.Service.Area) %>%
  summarise(E = sum(Expected))

smr <- left_join(obs, exp, by="Hospital.Service.Area") %>%
  mutate(SMR = O / E)

rank_raw <- obs %>%
  mutate(rank_raw = rank(-O))

rank_adj <- smr %>%
  mutate(rank_adj = rank(-SMR))

rank_compare <- left_join(rank_raw, rank_adj, by="Hospital.Service.Area") %>%
  mutate(rank_shift = rank_raw - rank_adj)

cor(rank_compare$rank_raw,
    rank_compare$rank_adj,
    method="spearman")





#-------------------------------------------------------------------------------
# 1) Total records after all filtering/cleaning
n_total <- nrow(model_df)

# 2) Train / test sizes
n_train <- nrow(train_data)
n_test  <- nrow(test_data)

# 3) Outcome counts and prevalence (overall)
tab_all <- table(model_df$Dead)
prev_all <- prop.table(tab_all)

# 4) Outcome prevalence in train and test
tab_train <- table(train_data$Dead); prev_train <- prop.table(tab_train)
tab_test  <- table(test_data$Dead);  prev_test  <- prop.table(tab_test)

# 5) How many predictors (after selection, before dummy encoding)
p_raw <- ncol(model_df) - 1

list(n_total=n_total, n_train=n_train, n_test=n_test,
     tab_all=tab_all, prev_all=prev_all,
     tab_train=tab_train, prev_train=prev_train,
     tab_test=tab_test, prev_test=prev_test,
     p_raw=p_raw)


