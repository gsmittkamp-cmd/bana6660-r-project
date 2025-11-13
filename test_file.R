library(ggrepel)
library(caret)
library(recipes)
library(tidyverse)
bank.df <- mlba::UniversalBank
bank.df <- bank.df %>%
  select(-ID, -ZIP.Code)
bank.df$Personal.Loan <- factor(bank.df$Personal.Loan, levels = c(0,1), labels = c("No","Yes"))

set.seed(1)
idx <- sample(nrow(bank.df), 0.6*nrow(bank.df))
train.df <- bank.df[idx, ]
holdout.df <- bank.df[-idx, ]
new.df <- data.frame(Age = 40, Experience = 10, Income = 84, Family = 2, CCAvg = 2, Education = 2, Mortgage = 0, Securities.Account = 0, CD.Account = 0, Online = 1, CreditCard = 1)

set.seed(1)
model <- train(
  Personal.Loan ~ .,
  data = train.df,
  method = "knn",
  preProcess = c("center", "scale"),   # no need for "dummy"
  tuneGrid = data.frame(k = seq(1, 13, 2)),
  trControl = trainControl(method = "cv", number = 5)
)
model


set.seed(1)
model <- train(
  Personal.Loan ~ .,
  data = train.df,
  method = "knn",
  preProcess = c("center", "scale"),   # no need for "dummy"
  tuneGrid = data.frame(k = seq(1, 13, 2)),
  trControl = trainControl(method = "cv", number = 5)
)

model$bestTune
#this output tells me k = 3 is a good option, while k=1 had the highest accuracy it hinted at overfitting
model_k3 <- train(
  Personal.Loan ~ .,
  data = bank.df,
  method = "knn",
  preProcess = c("center","scale"),
  tuneGrid = data.frame(k = 3),
  trControl = trainControl(method = "none", classProbs = TRUE)
)

predict(model, new.df, type = "prob")
#predict new data point

predict(model_k3, new.df, type = "prob")
# Optional: evaluate on holdout
#This shows that the 3 nearest neighbors are all 3, meaning the prediction is 3 with a 100% probability based on k=3

#2

set.seed(123)
model_acc <- train(
  Personal.Loan ~ .,
  data = train.df,
  method = "knn",
  preProcess = c("center","scale"),
  tuneGrid  = data.frame(k = seq(1, 14, 2)),
  trControl = trainControl(method = "cv", number = 5),
  metric = "Accuracy"
)
model_acc$bestTune


#After using 5 fold cross-validation the optimal K revealed with a seed of 123 was actually a staggering 31, leading to an accuracy of 96.43%
# ggplot(model)         # optional: visualize CV curve

# --- Evaluate the chosen k on the holdout set ---
hold_pred_class <- predict(model_k3, holdout.df)
hold_pred_prob  <- predict(model_k3, holdout.df, type = "prob")[, "Yes"]


cm_train <- confusionMatrix(predict(model_k3, train.df),train.df$Personal.Loan,positive = "Yes")
cm_train

cm_holdout <- confusionMatrix(predict(model_k3, holdout.df),holdout.df$Personal.Loan,positive = "Yes")
cm_holdout

newest.df <- data.frame(Age = 40, Experience = 10, Income = 84, Family = 2, CCAvg = 2, Education = 2, Mortgage = 0, Securities.Account = 0, CD.Account = 0, Online = 1, CreditCard = 1)
predict(model_k3, newest.df, type = "prob")
