keras_ready = function(){
  requireNamespace('keras', quietly = TRUE) && requireNamespace('tensorflow', quietly = TRUE) &&
    isTRUE(try(keras::is_keras_available(), silent = TRUE))
}

test_that("REG.KERAS.DNN fits a nonlinear target on the original scale of y", {
  skip_if_not(keras_ready(), 'keras/tensorflow not available')
  d = make_regression_data(n = 800)
  y = d$y + 100   # far from zero: target standardization must be undone at prediction
  m = REG.KERAS.DNN(name = 'dnn', epochs = 30, learning_rate = 0.01, verbose = 0)
  m$fit(d$X, y)
  p = m$predict(d$X)[[1]]
  expect_equal(length(p), 800)
  expect_lt(abs(mean(p) - mean(y)), 0.5)
  expect_gt(rml:::r_squared(p, y), 0.9)
  expect_equal(length(m$objects$history$loss), 30)
})

test_that("REG.KERAS.DNN boosts a linear model by fitting its residual", {
  skip_if_not(keras_ready(), 'keras/tensorflow not available')
  d  = make_regression_data(n = 800)
  lm = REG.STATS.LNR(name = 'lm')
  m  = REG.KERAS.DNN(name = 'lm_dnn', epochs = 30, learning_rate = 0.01, verbose = 0, gradient_transformers = list(lm))
  m$fit(d$X, d$y)
  expect_true(lm$fitted)
  expect_false(m$uses_gradient_input())
  ve = m$info.variance_explained(d$X, d$y)
  expect_equal(ve$stage, c('lm', 'lm_dnn', 'unexplained'))
  expect_gt(ve$r_squared[2], ve$r_squared[1])
})

test_that("REG.KERAS.DNN feeds the gradient transformer output into the network for non-difference losses", {
  skip_if_not(keras_ready(), 'keras/tensorflow not available')
  d  = make_regression_data(n = 800)
  y  = d$y + 50
  m  = REG.KERAS.DNN(name = 'lm_dnn_mape', epochs = 20, learning_rate = 0.01, verbose = 0, loss = 'mean_absolute_percentage_error',
                     gradient_transformers = list(REG.STATS.LNR(name = 'lm')))
  m$fit(d$X, y)
  expect_true(m$uses_gradient_input())
  expect_false(m$config$scale_target)
  p = m$predict(d$X)[[1]]
  expect_lt(mean(abs(p - y)/y), 0.05)
})

test_that("REG.KERAS.DNN learning curve scores every epoch and keeps the final weights", {
  skip_if_not(keras_ready(), 'keras/tensorflow not available')
  d = make_regression_data(n = 600)
  m = REG.KERAS.DNN(name = 'dnn_lc', epochs = 8, learning_rate = 0.01, verbose = 0)
  m$fit(d$X, d$y)
  before = m$predict(d$X)[[1]]
  lc = m$plot.learning_curve(d$X, d$y, metric = 'rmse', X_train = d$X, y_train = d$y, plotter = 'base')
  expect_equal(nrow(lc), 16)
  expect_equal(sort(unique(lc$x)), 1:8)
  expect_equal(m$predict(d$X)[[1]], before)
  # the last epoch of the curve is the fitted model
  expect_equal(lc$y[lc$group == 'test' & lc$x == 8], rml:::correlation(before, d$y, metrics = 'rmse')[[1]], tolerance = 1e-5)
  expect_equal(levels(m$plot.history(plotter = 'base')$group), c('training', 'validation'))
})

test_that("REG.KERAS.DNN early stopping and save/load", {
  skip_if_not(keras_ready(), 'keras/tensorflow not available')
  d = make_regression_data(n = 600)
  m = REG.KERAS.DNN(name = 'dnn_es', epochs = 300, learning_rate = 0.01, early_stopping_patience = 3, verbose = 0)
  m$fit(d$X, d$y)
  expect_lt(length(m$objects$history$loss), 300)
  p = m$predict(d$X)[[1]]
  path = tempfile()
  model_save(m, path)
  m2 = model_load('dnn_es', path)
  expect_equal(m2$predict(d$X)[[1]], p, tolerance = 1e-5)
})
