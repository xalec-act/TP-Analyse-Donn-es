###
### Fonction générale pour entraîner un modèle
###

library(tidymodels)
library(xgboost)
library(kknn)
library(ranger)
library(ordered)
library(rpartScore)
library(conflicted)
conflicts_prefer(dplyr::select(), dplyr::filter())

source("R/calculate_metrics.R")

train_model <- function(
    data_train,
    data_test,
    engine = c("kknn", "ranger", "xgboost", "rpartScore"),
    normalize = FALSE,
    model_name = NULL,
    selection_metric = NULL
  ) {
  
  engine <- match.arg(engine)
  
  ## Effectuer les plis de validation croisée, avec k = 5
  set.seed(0)
  data_folds <- vfold_cv(
    data_train,
    v = 5,
    strata = quality
  )
  
  ## Créer la recipe
  ##
  ## quality ~ . signifie que toutes les autres variables
  ## sont utilisées pour prédire la qualité.
  model_rec <- recipe(
    quality ~ .,
    data = data_train
  ) |>
    step_zv(all_predictors()) # Retrait des variables à variance nulle.
                              # Étape généralement incluse à un workflow
                              # mais pas utilisée dans notre contexte
  
  # Normalisation des variables prédictives
  if (normalize) {
    model_rec <- model_rec |>
      step_normalize(all_numeric_predictors())
  }
  
  # Définition des mesures de performance
  model_metrics <- metric_set(mae, rmse, rsq)
  
  # Définition du modèle en fonction de l'argument "engine"
  # l'objet "model_spec" définit le modèle lui même
  # l'objet "param_grid" définit l'ensemble des hyperparamètres à sélectionner
  # par validation croisée
  if (engine == "kknn") {
    
    # One-hot encoding
    model_rec <- model_rec |>
      step_dummy(all_nominal_predictors())
    
    model_spec <- nearest_neighbor(
      mode = "regression",
      neighbors = tune(),
      weight_func = tune(),
      dist_power = 2
    ) |>
      set_engine("kknn", scale = FALSE)
    
    param_grid <- crossing(
      neighbors = 1:50,
      weight_func = c("optimal", "triangular", "rectangular", "epanechnikov")
    )
    
  } else if (engine == "ranger") {
    
    model_spec <- rand_forest(
      mode = "regression",
      mtry = tune(),
      min_n = tune(),
      trees = 500
    ) |>
      set_engine(
        "ranger",
        importance = "permutation",
        num.threads = parallel::detectCores()
      )
    
    param_grid <- grid_regular(
      mtry(range = c(1L, ncol(data_train) - 1L)),
      min_n(range = c(2L, 30L)),
      levels = c(mtry = ncol(data_train) - 1L, min_n = 10L)
    )
    
  } else if (engine == "xgboost") {
    
    # Modèle envisagé, mais pas utilisé dans le cadre du projet
    model_rec <- model_rec |>
      step_dummy(all_nominal_predictors())
    
    model_spec <- boost_tree(
      mode = "regression",
      trees = tune(),
      tree_depth = tune(),
      learn_rate = tune(),
      min_n = tune(),
      loss_reduction = tune(),
      sample_size = tune(),
      mtry = tune()
    ) |>
      set_engine(
        "xgboost",
        objective = "reg:squarederror",
        nthread = max(1, parallel::detectCores() - 1),
        verbosity = 0
      )
    
    param_grid <- grid_space_filling(
      trees(range = c(300L, 1000L)),
      tree_depth(range = c(2L, 8L)),
      learn_rate(range = c(-3, -0.5)),
      min_n(range = c(2L, 30L)),
      loss_reduction(range = c(-5, 1)),
      sample_prop(range = c(0.60, 1.00)),
      mtry(range = c(2L, 12L)),
      size = 10
    )
  } else if (engine == "rpartScore") {
                                      
    # Modèle envisagé, mais pas utilisé dans le cadre du projet
    model_rec <- model_rec |>
      step_mutate(
        quality = ordered(
          quality,
          levels = min(.data$quality):max(.data$quality)
        )
      )
    
    model_spec <- decision_tree(
      engine = "rpartScore",
      mode = "classification",
      cost_complexity = tune(),
      tree_depth = tune(),
      min_n = tune()
    ) |>
      set_engine(
        "rpartScore",
        split = "abs",
        prune = "mc"
      )
    
    param_grid <- grid_space_filling(
      cost_complexity(c(-5, -1)),
      tree_depth(c(4, 10)),
      min_n(c(10, 40)),
      size = 2
    )
    
    model_metrics <- metric_set(kap, bal_accuracy, f_meas)
  }
  
  ## Créer le workflow
  model_workflow <- workflow() |>
    add_recipe(model_rec) |>
    add_model(model_spec)
  
  ## Ajuster les modèles par validation croisée
  model_tuning <- tune_grid(
    model_workflow,
    resamples = data_folds,
    grid = param_grid,
    metrics = model_metrics,
    control = control_grid(
      save_pred = TRUE,
      verbose = TRUE,
      parallel_over = "resamples"
    )
  )
  
  ## Finaliser le workflow
  # La mesure utilisée pour sélectionner les hyperparamètres est le MAE
  # par défaut, mais peut être spécifiée par l'argument "selection_metric"
  selection_metric <- selection_metric %||% 
    names(attr(model_metrics, "metrics"))[1]
  
  final_workflow <- finalize_workflow(
    model_workflow,
    select_best(model_tuning, metric = selection_metric)
  )
  
  ## Prédire sur les données d'entraînement
  training_fit <- fit(final_workflow, data = data_train)
  training_predictions <- augment(training_fit, new_data = data_train)
  
  ## Mesurer la performance sur les données d'entraînement --------------------
  training_performance <- calculate_metrics(
    training_predictions,
    model_name,
    is_ordinal = engine == "rpartScore"
  )
  
  ## Mesurer la performance sur les données de test ---------------------------
  test_predictions <- augment(training_fit, new_data = data_test)
  
  ## Performance du modèle final
  test_performance <- calculate_metrics(
    test_predictions,
    model_name,
    is_ordinal = engine == "rpartScore"
  )

  list(
    model_tuning = model_tuning,
    final_workflow = final_workflow,
    training_fit = training_fit,
    training_predictions = training_predictions,
    training_performance = training_performance,
    test_predictions = test_predictions,
    test_performance = test_performance
  )
}
