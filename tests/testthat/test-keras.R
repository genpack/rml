has_keras = function(){
  requireNamespace('keras', quietly = TRUE) && requireNamespace('tensorflow', quietly = TRUE) &&
    isTRUE(try(reticulate::py_module_available("tensorflow"), silent = TRUE))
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
