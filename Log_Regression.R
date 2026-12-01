suppressPackageStartupMessages(library(tidyverse))
suppressPackageStartupMessages(library(pROC))
train_data <- read.csv("train.csv")
test_data <- read.csv("test.csv")
#move original set into a subset for manipulation
set <- train_data |> select(Environmental_Concern_Level, Will_Buy_EV, Annual_Income_USD, Daily_Commute_km, Age, Range_Anxiety_Level, Home_Charging_Possible, Subsidy_Available)

#Turn Subsidy_Available into a factor
set$Subsidy_Available <- ifelse(train_data$Subsidy_Available == "Yes", 1, 0)
set$Subsidy_Available <- as.factor(set$Subsidy_Available)

#Turn Range_Anxiety_Level into a factor
set$Range_Anxiety_Level <- ifelse(train_data$Range_Anxiety_Level == "Low", 0, ifelse(train_data$Range_Anxiety_Level == "Medium", 1, 2))
set$Range_Anxiety_Level <- as.factor(set$Range_Anxiety_Level)

#Turn Will_Buy_EV into a factor
set$Will_Buy_EV <- ifelse(train_data$Will_Buy_EV == "Yes", 1, 0)
set$Will_Buy_EV <- as.factor(set$Will_Buy_EV)

start_time <- Sys.time() #Tracks how fast the model is made
model <- glm(set$Will_Buy_EV ~ set$Environmental_Concern_Level + set$Subsidy_Available + set$Range_Anxiety_Level + set$Annual_Income_USD, data = train_data, family = "binomial")

set$pred <- predict(model, newdata = train_data, type = "response")
end_time <- Sys.time() #Tracks the time needed to make the model
paste0(end_time - start_time)

ctab <- table(pred = set$pred > .175, Will_Buy_EV = set$Will_Buy_EV) #confusion matrix
exp(coef(model))
accuracy <- ctab[1,1]/ nrow(set)
pre <- ctab[2, 2]/ sum(ctab[2, ]) #precision
re <- ctab[2, 2]/ sum(ctab[, 2]) #recall
enrich <- pre / mean(as.numeric(as.character(set$Will_Buy_EV))) #enrichment
summary(model)

PRSquared <- 1 - model$deviance / model$null.deviance #psudeo r^2
roc_obj <- roc(train_data$Will_Buy_EV, set$pred)
auc(roc_obj)
