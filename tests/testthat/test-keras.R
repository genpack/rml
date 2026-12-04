has_keras = function(){
  requireNamespace('keras', quietly = TRUE) && requireNamespace('tensorflow', quietly = TRUE) &&
    isTRUE(try(keras::is_keras_available(), silent = TRUE))
}

test_that("CLS.KERAS.DNN trains on scaled inputs and predicts probabilities", {
  skip_if_not(has_keras(), 'keras/tensorflow not available')
  d = make_binary_data(n = 800)
  m = CLS.KERAS.DNN(name = 'dnn', num_layers = 2, first_layer_nodes = 16, epochs = 10, learning_rate = 0.01,
                    verbose = 0, transformers = list(MAP.RML.ZFS(name = 'z')))
  m$fit(d$X, d$y)
  p = m$predict(d$X)[[1]]
  expect_true(all(p > 0 & p < 1))
  expect_gt(gini(p, d$y), 0.3)
})

test_that("CLS.KERAS.DNN accepts custom layers without dropout", {
  skip_if_not(has_keras(), 'keras/tensorflow not available')
  d = make_binary_data(n = 400)
  m = CLS.KERAS.DNN(name = 'dnn_custom', epochs = 2, verbose = 0,
                    layers = list(list(units = 8, activation = 'tanh'), list(units = 4, dropout = 0.1)))
  m$fit(d$X, d$y)
  expect_equal(nrow(m$predict(d$X)), 400)
})

test_that("CLS.KERAS.DNN boosts an xgboost model (gradient transformer)", {
  skip_if_not(has_keras(), 'keras/tensorflow not available')
  skip_if_not_installed('xgboost')
  d = make_binary_data(n = 800)
  xgb = CLS.XGBOOST(name = 'xgb', nrounds = 20, max_depth = 2, eta = 0.1, verbose = 0)
  m = CLS.KERAS.DNN(name = 'dnn_gt', num_layers = 1, first_layer_nodes = 8, epochs = 3, verbose = 0,
                    transformers = list(MAP.RML.ZFS(name = 'z')), gradient_transformers = list(xgb))
  m$fit(d$X, d$y)
  expect_true(xgb$fitted)
  p = m$predict(d$X)[[1]]
  expect_true(all(p > 0 & p < 1))
  expect_gt(gini(p, d$y), 0.3)
})

test_that("CLS.KERAS.DNN trains a softmax network on a multi-class target", {
  skip_if_not(has_keras(), 'keras/tensorflow not available')
  d = make_multiclass_data()
  m = CLS.KERAS.DNN(name = 'dnn_mc', num_layers = 1, first_layer_nodes = 16, epochs = 10, learning_rate = 0.01,
                    verbose = 0, transformers = list(MAP.RML.ZFS(name = 'z')))
  m$fit(d$X, d$y)
  p = m$predict(d$X)
  expect_equal(colnames(p), paste0('dnn_mc_probs_', c('a', 'b', 'c')))
  expect_equal(unname(rowSums(p)), rep(1, nrow(p)), tolerance = 1e-5)
  expect_gt(m$performance(d$X, d$y, metrics = 'accuracy'), 0.5)
})

test_that("CLS.KERAS.DNN boosts a multinomial regression in softmax space", {
  skip_if_not(has_keras(), 'keras/tensorflow not available')
  skip_if_not_installed('nnet')
  d = make_multiclass_data()
  lr = CLS.STATS.LR(name = 'lr', verbose = 0)
  m = CLS.KERAS.DNN(name = 'dnn_mc_gt', num_layers = 1, first_layer_nodes = 8, epochs = 5, learning_rate = 0.01, verbose = 0,
                    transformers = list(MAP.RML.ZFS(name = 'z')), gradient_transformers = list(lr))
  m$fit(d$X, d$y)
  p = m$predict(d$X)
  expect_equal(ncol(p), 3)
  expect_equal(unname(rowSums(p)), rep(1, nrow(p)), tolerance = 1e-5)
  # starts from the regression, so it is about as good as the regression or better
  expect_lt(m$performance(d$X, d$y, 'log_loss'), lr$performance(d$X, d$y, 'log_loss') + 0.05)
})
