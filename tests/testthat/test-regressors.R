# Regressors from several packages, target transformations and regression metrics

new_regressors = list(
  REG.RPART.DT    = list(pkg = 'rpart',  make = function(...) REG.RPART.DT(max_depth = 4, ...)),
  REG.E1071.SVM   = list(pkg = 'e1071',  make = function(...) REG.E1071.SVM(cost = 2, ...)),
  REG.GLMNET.ENET = list(pkg = 'glmnet', make = function(...) REG.GLMNET.ENET(alpha = 0.5, ...)),
  REG.RANGER.RF   = list(pkg = 'ranger', make = function(...) REG.RANGER.RF(num.trees = 50, ...)))

for(cls in names(new_regressors)){
  local({
    spec = new_regressors[[cls]]
    test_that(paste(cls, "fits, predicts one column and beats the mean"), {
      skip_if_not_installed(spec$pkg)
      d = make_regression_data()
      m = spec$make(name = 'm')
      m$fit(d$X, d$y)
      p = m$predict(d$X)
      expect_equal(ncol(p), 1)
      expect_equal(nrow(p), nrow(d$X))
      expect_lt(m$performance(d$X, d$y, metrics = 'mae'), mean(abs(d$y - mean(d$y))))
      expect_equal(nrow(m$objects$features), ncol(d$X))
      expect_true(all(is.finite(m$objects$features$importance)))
    })

    test_that(paste(cls, "learns the residual of a gradient transformer"), {
      skip_if_not_installed(spec$pkg)
      d = make_regression_data()
      base = REG.STATS.LNR(name = 'base')
      m = spec$make(name = 'booster', gradient_transformers = list(base))
      m$fit(d$X, d$y)
      expect_equal(m$predict(d$X)[[1]], base$predict(d$X)[[1]] + m$model.predict(d$X)[[1]], tolerance = 1e-6)
    })
  })
}

test_that("REG.GLMNET.ENET falls back to lm with a single feature", {
  skip_if_not_installed('glmnet')
  d = make_regression_data()
  m = REG.GLMNET.ENET(features.include = 'x1')
  m$fit(d$X, d$y)
  expect_equal(nrow(m$predict(d$X)), nrow(d$X))
})

test_that("a chain of three regressors adds up the stages", {
  skip_if_not_installed('xgboost'); skip_if_not_installed('rpart')
  d = make_regression_data()
  a = REG.STATS.LNR(name = 'a')
  b = REG.XGBOOST(name = 'b', nrounds = 20, max_depth = 2, gradient_transformers = list(a))
  c3 = REG.RPART.DT(name = 'c', max_depth = 3, gradient_transformers = list(b))
  c3$fit(d$X, d$y)
  expect_true(a$fitted && b$fitted)
  expected = a$predict(d$X)[[1]] + b$model.predict(d$X)[[1]] + c3$model.predict(d$X)[[1]]
  expect_equal(c3$predict(d$X)[[1]], expected, tolerance = 1e-6)
})

test_that("gradient transformers of a regressor are combined by the aggregator", {
  d = make_regression_data()
  g1 = REG.STATS.LNR(name = 'g1', features.include = 'x1')
  g2 = REG.STATS.LNR(name = 'g2', features.include = 'x2')
  m = REG.STATS.LNR(name = 'm', gradient_transformers = list(g1, g2), gradient_transformers_aggregator = max)
  m$fit(d$X, d$y)
  g = pmax(g1$predict(d$X)[[1]], g2$predict(d$X)[[1]])
  expect_equal(m$predict(d$X)[[1]], g + m$model.predict(d$X)[[1]], tolerance = 1e-6)
})

test_that("yin and yout transformer functions work with and without arguments", {
  set.seed(5)
  X = data.frame(x1 = rnorm(400), x2 = rnorm(400))
  y = exp(1 + 0.5*X$x1 - 0.3*X$x2 + rnorm(400, sd = 0.1))
  m = REG.STATS.LNR(yin_transformer_function = 'log', yout_transformer_function = 'exp')
  m$fit(X, y)
  expect_equal(unname(m$predict(X)[[1]]), unname(exp(stats::predict(lm(log(y) ~ ., data = cbind(X, y = y))))), tolerance = 1e-6)
  m10 = REG.STATS.LNR(yin_transformer_function = 'log', yin_transformer_arguments = list(base = 10))
  m10$fit(X, y)
  expect_equal(unname(m10$predict(X)[[1]]), unname(stats::predict(lm(log10(y) ~ ., data = cbind(X, y = y)))), tolerance = 1e-6)
  # with only a yin function, performance compares with the transformed y
  expect_lt(m10$performance(X, y, metrics = 'mae'), 0.1)
})

test_that("mape is relative to the actual value", {
  expect_equal(correlation(c(2, 2), c(1, 4), metrics = 'mape'), mean(c(1, 0.5)))
  expect_equal(correlation(c(2, 2), c(1, 4), metrics = 'r_squared'), 1 - (1 + 4)/4.5)
})
