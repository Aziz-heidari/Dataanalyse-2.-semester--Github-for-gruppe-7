pacman::p_load("tidyverse", "magrittr", "nycflights13", "gapminder",
               "Lahman", "maps", "lubridate", "pryr", "hms", "hexbin",
               "feather", "htmlwidgets", "broom", "pander", "modelr",
               "XML", "httr", "jsonlite", "lubridate", "microbenchmark",
               "splines", "ISLR2", "MASS", "testthat",  "caret", "corrplot",
               "RSQLite", "class", "babynames", "nasaweather", "pls",
               "fueleconomy", "viridis", "boot", "devtools", "tree", "leaps",
               "glmnet", "gam", "akima", "factoextra", "randomForest", "gbm", 
               "ggrepel", "GGally", "fmsb", "sjPlot", "rcompanion", "readxl",   
               "e1071", "pROC", "predtools", "skimr", "flextable", "gtsummary",
               "stargazer", "webshot2", "RColorBrewer", "PerformanceAnalytics", 
               "vcd", "forcats","MASS", "pROC", "vcd", "rcompanion", "shiny", 
               "thematic", "shinythemes", "DT", "plotly")

jp_data1 <- "data_og_analyse_opgave1.xlsx" |> 
  read_xlsx(sheet = "datasæt1") 

# Undersøger datastrukturen

jp_data1 |>
  skim() |>
  print()

jp_data1_01 <- jp_data1 |>
  dplyr::select(startdato, konto_id, everything()) |>
  dplyr::select(-købsdato, -ordre_id) |>
  group_by(konto_id) |>
  mutate(antal_købte_ordrer = n()) |>
  distinct(konto_id, .keep_all = TRUE) |>
  mutate(across(c('kontakt'), 
                ~ifelse(is.na(.), 2, .))) |>
  mutate(across(c('abonnent_tidligere', 
                  'abonnent_nu', 
                  'kontakt', 
                  'succesfuldt_køb'), 
                ~factor(ifelse(is.na(.), 0, .))
  )) |>
  filter(startdato > '2022-03-04') |>
  mutate(startdato = ymd(startdato)) 


start <- jp_data1_01 |> 
  group_by(konto_id, startdato) |> 
  dplyr::slice(1) |> 
  select(1, 2)

df <- tibble(Konto = 1:14451)

tal <- tibble(Tal = 0:29)

df_expanded <- df  |>  
  crossing(tal) |> 
  left_join(start, by=c("Konto" = "konto_id")) |> 
  mutate(ddt = startdato + Tal) |> 
  dplyr::select(-2, -3) |> 
  left_join(jp_data1_01, by=c("ddt" = "startdato", "Konto" = "konto_id")) |> 
  filter(!is.na(ddt))



jp_data2_01 <- "data_og_analyse_opgave1.xlsx" |>
  read_xlsx(sheet = "datasæt2") |>
  mutate(dt = ymd(dt)) 


df_expanded01 <- df_expanded |>
  left_join(jp_data2_01, by = c("Konto" = "konto_id", "ddt" = "dt")) |> 
  mutate(antalsidevisninger = if_else(is.na(sidevisninger), 0, sidevisninger)) |> 
  dplyr::select(-sidevisninger) |> 
  group_by(Konto) |> 
  mutate(tredjedele = rep(1:3, each = 10)) |> 
  group_by(Konto, tredjedele) |>
  mutate(antalsidevisninger_sum = sum(antalsidevisninger)) |> 
  group_by(Konto) |> 
  mutate(førsteuge = if_else(tredjedele == 1, antalsidevisninger_sum, NA),
         andenuge = if_else(tredjedele == 2, antalsidevisninger_sum, NA),
         tredjeeuge = if_else(tredjedele == 3, antalsidevisninger_sum, NA), 
         antalsidevisninger_ialt = sum(antalsidevisninger)
  )|> 
  fill(andenuge, .direction = "up") |> 
  fill(tredjeeuge, .direction = "up") |> 
  mutate(antal_uden_vis = sum(antalsidevisninger==0),
         max_vis = max(antalsidevisninger),
         median_vis = median(antalsidevisninger),
         quar1_vis = quantile(antalsidevisninger, probs = 0.25, na.rm = TRUE),
         qurt3_vis = quantile(antalsidevisninger, probs = 0.75, na.rm = TRUE)
  ) |> 
  dplyr::slice(1) |>
  dplyr::select(-c(antalsidevisninger, antalsidevisninger_sum, 
                   tredjedele, ddt, antalsidevisninger_ialt)) |> 
  dplyr::ungroup() |> 
  na.omit()

## Logistic Regression

set.seed(7)
train <- createDataPartition(y=df_expanded01$abonnent_nu, p=0.70, list = FALSE)
table(df_expanded01[train, "abonnent_nu"])

train_default <- df_expanded01[train, ]
test_default <- df_expanded01[-train, ]
output_train <- df_expanded01[train, "abonnent_nu"]
output_test <- df_expanded01[-train, "abonnent_nu"] 

glm.fits <- glm(as.factor(abonnent_nu) ~ .,
  data = df_expanded01, 
  family = binomial, 
  subset = train
)

glm.probs <- predict(glm.fits, df_expanded01[-train,],
                     type = "response")
glm.pred <- factor(
  ifelse(glm.probs > 0.5, "Yes", "No"),
  levels = c("No", "Yes")
)

output_test <- factor(
  ifelse(output_test == 1, "Yes", "No"),
  levels = c("No", "Yes")
)

confusionMatrix(glm.pred, output_test, positive = "Yes")


## Discriminant Analysis (LDA, QDA) and Naïve Bayes, and KNN


#LDA
lda.fit <- lda(
  abonnent_nu ~ .,
  data = df_expanded01,
  subset = train)

lda.pred <- predict(lda.fit, test_default)

pred_lda <- rep("No", length(output_test))
pred_lda[lda.pred$posterior[, 1] < .5] <- "Yes"

lda_cm <- confusionMatrix(as.factor(pred_lda), output_test, mode = "everything", positive = "Yes")

view(lda.pred$posterior)


# QDA


qda.fit <- qda(abonnent_nu ~ .,
               data = df_expanded01,
               subset = train)
qda.fit

qda_pred <- predict(qda.fit, test_default)

pred_qda <- rep("No", length(output_test))
pred_qda[qda_pred$posterior[,1] < .5] <- "Yes"

qda_cm <- confusionMatrix(as.factor(pred_qda), output_test, mode = "everything", positive = "Yes")

# Naïve Bayes

nb.fit <- naiveBayes(abonnent_nu ~ .,
                     data = df_expanded01,
                     subset = train)
nb.fit

nb.pred <- predict(nb.fit, test_default, type = "raw")

pred_nb <- rep("No", length(output_test))
pred_nb[nb.pred[,1] < .5] <- "Yes"

nb_cm <- confusionMatrix(as.factor(pred_nb), output_test, mode = "everything", positive = "Yes")



#ROC-KURVE PLOT

par(pty = "s")
result <- tryCatch({
  roc(output_test, nb.pred[,2], 
      plot = TRUE, legacy.axes = TRUE, percent = TRUE,
      xlab = "False Positive Percentage - 1-Specificity",
      ylab = "True Positive Percentage - Sensitivity",
      col = "#377eb8", lwd = 2, print.auc = TRUE)
}, error = function(e) {
  message("Fejl blev fanget og ignoreret: ", e$message)
  NULL
})

plot.roc(output_test, qda_pred$posterior[,2], col = "#CCCCCC", lwd = 2,
         print.auc = TRUE, add = TRUE, print.auc.y = 45, percent = TRUE)

plot.roc(output_test, lda.pred$posterior[,2], col = "#B2182B", lwd = 2,
         print.auc = TRUE, add = TRUE, print.auc.y = 40, percent = TRUE)

plot.roc(output_test, glm.probs, col = "#1B9E77", lwd = 2,
         print.auc = TRUE, add = TRUE, print.auc.y = 35, percent = TRUE)

legend("bottomright", legend = c("Naîve Bayes", "QDA", "LDA", "Logistic Regression"),
       col = c("#377eb8", "#CCCCCC", "#B2182B", "#1B9E77"), lwd = 4)
par(pty = "m")



## Fitting Classification Trees

High <- factor(
  abonnent_nu,
  levels = c(0, 1),
  labels = c("No", "Yes")
)

tree.jp <- tree(High ~ . - abonnent_nu, df_expanded01)


summary(tree.jp)

plot(tree.jp)
text(tree.jp, pretty=0)

tree.jp


set.seed(7)

train <- sample(1:nrow(df_expanded01), 200)
df_expanded01.test <- df_expanded01[-train, ]
High.test <- High[-train]
tree.jp <- tree(High ~ . - abonnent_nu, df_expanded01, subset = train)

tree.pred <- predict(tree.jp, df_expanded01.test, type = "class")


table(tree.pred, High.test)
(104 + 50) / 200



#?cv.tree 
set.seed(7)

cv.df_expanded01 <- cv.tree(tree.jp, FUN = prune.misclass)
names(cv.df_expanded01)
cv.df_expanded01

#### plot the error rate as a function of both size and k:
par(mfrow = c(1, 2))
# Despite its name, dev corresponds to the number of cross-validation errors
plot(cv.df_expanded01$size, cv.df_expanded01$dev, type = "b")
plot(cv.df_expanded01$k, cv.df_expanded01$dev, type = "b")
###
par(mfrow = c(1, 1))
prune.jp <- prune.misclass(tree.jp, best = 9)
plot(prune.jp)
text(prune.jp, pretty = 0)
###
tree.pred <- predict(prune.jp, df_expanded01.test,
                     type = "class")
table(tree.pred, High.test)
(97 + 58) / 200
###
prune.jp <- prune.misclass(tree.jp, best = 14)
plot(prune.jp)
text(prune.jp, pretty = 0)
tree.pred <- predict(prune.jp, df_expanded01.test,
                     type = "class")
table(tree.pred, High.test)
(102 + 52) / 200






## Fitting Regression Trees


set.seed(7)
train <- sample(1:nrow(Boston), nrow(Boston) / 2)
tree.boston <- tree(medv ~ ., Boston, subset = train)
summary(tree.boston)
# The deviance is simply the sum of squared errors for the tree
dim(Boston)

###
plot(tree.boston)
text(tree.boston, pretty = 0)
###
cv.boston <- cv.tree(tree.boston)
plot(cv.boston$size, cv.boston$dev, type = "b")
###
# In this case, the most complex tree under consideration 
# is selected by crossvalidation. However, if we wish to 
# prune the tree, we could do so as follows:
prune.boston <- prune.tree(tree.boston, best = 5)
plot (prune.boston)
text(prune.boston, pretty = 0)

### Igen best=7
yhat <- predict(tree.boston, newdata = Boston[-train, ])
boston.test <- Boston[-train, "medv"]
plot(yhat, boston.test)
abline(0, 1)
mean((yhat - boston.test)^2)


## Bagging and Random Forests

###

# Recall that bagging is simply a special case of a random forest 
# with m = p. Therefore, the randomForest() function can be used 
# to perform both random forests and bagging. 
# We perform bagging as follows:

set.seed(1)
bag.boston <- randomForest(medv ~ ., data = Boston, #ntress=1000,
                           subset = train, mtry = 13, importance = TRUE)
bag.boston

?randomForest
###
yhat.bag <- predict(bag.boston, newdata = Boston[-train, ])
plot(yhat.bag, boston.test)
abline(0, 1)
mean((yhat.bag - boston.test)^2)
###
bag.boston <- randomForest(medv ~ ., data = Boston,
                           subset = train, mtry = 13, ntree = 25)
yhat.bag <- predict(bag.boston, newdata = Boston[-train, ])
mean((yhat.bag - boston.test)^2)
###
set.seed(1)
rf.boston <- randomForest(medv ~ ., data = Boston,
                          subset = train, mtry = 6, importance = TRUE)
yhat.rf <- predict(rf.boston, newdata = Boston[-train, ])   #mtry gøre mindre vinder på variance med bias stiger.
mean((yhat.rf - boston.test)^2)
###
importance(rf.boston)
###
varImpPlot(rf.boston)

## Boosting

###
set.seed(1)
boost.boston <- gbm(medv ~ ., data = Boston[train, ],
                    distribution = "gaussian", n.trees = 5000,  #gaussiansk fordeling er normal fordeling
                    interaction.depth = 4)
###
summary(boost.boston)
###
plot(boost.boston, i = "rm")
plot(boost.boston, i = "lstat")
?Boston

###
yhat.boost <- predict(boost.boston,
                      newdata = Boston[-train, ], n.trees = 5000)
mean((yhat.boost - boston.test)^2)
###
boost.boston <- gbm(medv ~ ., data = Boston[train, ],
                    distribution = "gaussian", n.trees = 5000,
                    interaction.depth = 4, shrinkage = 0.2, verbose = F)
yhat.boost <- predict(boost.boston,
                      newdata = Boston[-train, ], n.trees = 5000)
mean((yhat.boost - boston.test)^2)






############################################################
# AUC – ALLE MODELLER
############################################################

# Lineære modeller
roc_glm  <- roc(output_test, glm.probs)
roc_lda  <- roc(output_test, lda.pred$posterior[,2])
roc_qda  <- roc(output_test, qda.pred$posterior[,2])
roc_nb   <- roc(output_test, nb.pred[,2])

# Træmodeller
roc_tree  <- roc(output_test, predict(tree.jp, test)[,2])
roc_prune <- roc(output_test, predict(prune.jp, test)[,2])
roc_rf    <- roc(output_test, predict(rf.jp, test, type="prob")[,2])

# Samlet tabel
auc_results <- tibble(
  Model = c("Logistic Regression",
            "LDA",
            "QDA",
            "Naive Bayes",
            "Decision Tree",
            "Pruned Tree",
            "Random Forest"),
  AUC = c(
    auc(roc_glm),
    auc(roc_lda),
    auc(roc_qda),
    auc(roc_nb),
    auc(roc_tree),
    auc(roc_prune),
    auc(roc_rf)
  )
)

auc_results |> arrange(desc(AUC))
