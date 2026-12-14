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
  cor_anxiety = musicmh_regr |> cor(musicmh_regr$Anxiety)
  cor_depression = musicmh_regr |> cor(musicmh_regr$Depression)
  cor_insomnia = musicmh_regr |> cor(musicmh_regr$Insomnia)
  cor_ocd = musicmh_regr |> cor(musicmh_regr$OCD)
  
  return (
    list(
      as.data.frame(cor_anxiety) |> filter(abs(V1) > threshold),
      as.data.frame(cor_depression) |> filter(abs(V1) > threshold),
      as.data.frame(cor_insomnia) |> filter(abs(V1) > threshold),
      as.data.frame(cor_ocd) |> filter(abs(V1) > threshold)
    )
  )
}

regression_standardize = function(data) {
  standardized = preProcess(data, method = c("zv", "center", "scale"))
  return (predict(standardized, data))
}

regression_standardize_except = function(data, except) {
  standardized = preProcess(data, method = c("zv", "center", "scale"))
  out = (predict(standardized, data))
  out[[except]] <- data[[except]]
  return (out)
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
      train(Anxiety~., data = anxiety_data, method = "lm", trControl = train_control),
      train(Depression~., data = depression_data, method = "lm", trControl = train_control),
      train(OCD~., data = ocd_data, method = "lm", trControl = train_control),
      train(Insomnia~., data = insomnia_data, method = "lm", trControl = train_control)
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
      train(Anxiety~., data = anxiety_data, method = "knn", trControl = train_control, tuneGrid = tune_grid),
      train(Depression~., data = depression_data, method = "knn", trControl = train_control, tuneGrid = tune_grid),
      train(OCD~., data = ocd_data, method = "knn", trControl = train_control, tuneGrid = tune_grid),
      train(Insomnia~., data = insomnia_data, method = "knn", trControl = train_control, tuneGrid = tune_grid)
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

regression_train_zeror = function(anxiety_data, depression_data, ocd_data, insomnia_data) {
  return (
    list(
      train(Anxiety~., data = anxiety_data, method = "null"),
      train(Depression~., data = depression_data, method = "null"),
      train(OCD~., data = ocd_data, method = "null"),
      train(Insomnia~., data = insomnia_data, method = "null")
    )
  )
}