regression_round_levels = function(data) {
  return (
    data |>
      mutate(Anxiety = round(Anxiety)) |>
      mutate(Depression = round(Depression)) |>
      mutate(Insomnia = round(Insomnia)) |>
      mutate(OCD = round(OCD))
  )
}

regression_count_levels = function(data) {
  return (
    list(
      data |> group_by(Anxiety) |> count(),
      data |> group_by(Depression) |> count(),
      data |> group_by(Insomnia) |> count(),
      data |> group_by(OCD) |> count()
    )
  )
}

regression_get_cor = function(data, threshold = 0.25) {
  targets = c("Anxiety", "Depression", "Insomnia", "OCD")
  return (
    lapply(targets, function(target) {
      cors = as.data.frame(cor(data, data[[target]], use = "pairwise.complete.obs"))
      cors |> filter(rownames(cors) != target & abs(V1) > threshold)
    }) |> setNames(targets)
  )
}

regression_train_models = function(anxiety_data, depression_data, ocd_data, insomnia_data, num_folds) {
  train_control = trainControl(
    method = "cv",
    number = num_folds,
    summaryFunction = defaultSummary,
    savePredictions = TRUE
  )
  return (
    list(
      train(Anxiety~., data = anxiety_data, method = "lm", preProcess = c("medianImpute", "zv", "center", "scale"), na.action = na.pass, trControl = train_control),
      train(Depression~., data = depression_data, method = "lm", preProcess = c("medianImpute", "zv", "center", "scale"), na.action = na.pass, trControl = train_control),
      train(OCD~., data = ocd_data, method = "lm", preProcess = c("medianImpute", "zv", "center", "scale"), na.action = na.pass, trControl = train_control),
      train(Insomnia~., data = insomnia_data, method = "lm", preProcess = c("medianImpute", "zv", "center", "scale"), na.action = na.pass, trControl = train_control)
    )
  )
}

regression_train_knn = function(anxiety_data, depression_data, ocd_data, insomnia_data, num_folds, tune_grid) {
  train_control = trainControl(
    method = "cv",
    number = num_folds,
    summaryFunction = multiClassSummary,
    savePredictions = TRUE,
    classProbs = TRUE
  )
  return (
    list(
      train(Anxiety~., data = anxiety_data, method = "knn", preProcess = c("medianImpute", "zv", "center", "scale"), na.action = na.pass, trControl = train_control, tuneGrid = tune_grid),
      train(Depression~., data = depression_data, method = "knn", preProcess = c("medianImpute", "zv", "center", "scale"), na.action = na.pass, trControl = train_control, tuneGrid = tune_grid),
      train(OCD~., data = ocd_data, method = "knn", preProcess = c("medianImpute", "zv", "center", "scale"), na.action = na.pass, trControl = train_control, tuneGrid = tune_grid),
      train(Insomnia~., data = insomnia_data, method = "knn", preProcess = c("medianImpute", "zv", "center", "scale"), na.action = na.pass, trControl = train_control, tuneGrid = tune_grid)
    )
  )
}

regression_discretize_preds = function(data) {
  return (
    data |>
      mutate(pred = case_when(pred < 0 ~ 0, pred > 10 ~ 10, TRUE ~ round(pred))) |>
      mutate(pred = make.names(factor(pred))) |>
      mutate(obs = make.names(factor(obs)))
  )
}

regression_calc_accuracy = function(data) {
  return (
    as.double((data |> filter(pred == obs) |> count()) / (data |> count()))
  )
}

regression_calc_mae = function(data) {
  # Las clases tienen la forma "X3" (make.names), así que quitamos la "X" para recuperar el nivel numérico
  as_level = function(x) as.numeric(sub("X", "", as.character(x)))
  return (mean(abs(as_level(data$pred) - as_level(data$obs))))
}

regression_best_k_preds = function(model) {
  return (model$pred |> filter(k == model$bestTune$k))
}

regression_train_zeror = function(anxiety_data, depression_data, ocd_data, insomnia_data, num_folds) {
  train_control = trainControl(
    method = "cv",
    number = num_folds,
    savePredictions = TRUE
  )
  return (
    list(
      train(Anxiety~., data = anxiety_data, method = "null", na.action = na.pass, trControl = train_control),
      train(Depression~., data = depression_data, method = "null", na.action = na.pass, trControl = train_control),
      train(OCD~., data = ocd_data, method = "null", na.action = na.pass, trControl = train_control),
      train(Insomnia~., data = insomnia_data, method = "null", na.action = na.pass, trControl = train_control)
    )
  )
}

# MAE en validacion cruzada de predecir siempre la mediana del entrenamiento
regression_median_mae = function(y, num_folds, seed = 42) {
  set.seed(seed)
  folds = createFolds(y, k = num_folds)
  return (mean(sapply(folds, function(i) mean(abs(y[i] - median(y[-i]))))))
}
