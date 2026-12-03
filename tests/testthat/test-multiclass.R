native = list(
  CLS.XGBOOST     = list(pkg = 'xgboost', make = function(...) CLS.XGBOOST(nrounds = 30, max_depth = 3, ...)),
  CLS.STATS.LR    = list(pkg = 'nnet',    make = function(...) CLS.STATS.LR(...)),
  CLS.GLMNET.ENET = list(pkg = 'glmnet',  make = function(...) CLS.GLMNET.ENET(...)),
  CLS.RANGER.RF   = list(pkg = 'ranger',  make = function(...) CLS.RANGER.RF(num.trees = 100, min.node.size = 10, ...)),
  CLS.RPART.DT    = list(pkg = 'rpart',   make = function(...) CLS.RPART.DT(max_depth = 4, ...)),
  CLS.E1071.NB    = list(pkg = 'e1071',   make = function(...) CLS.E1071.NB(...))
)

for(cls in names(native)){
  test_that(paste(cls, "is trained once on all classes of a multi-class target"), {
    skip_if_not_installed(native[[cls]]$pkg)
    d = make_multiclass_data()
    m = native[[cls]]$make(name = 'm', verbose = 0)
    m$fit(d$X, d$y)
    expect_true(m$is_multiclass())
    expect_equal(m$type, 'Multi-class Classifier')
    expect_null(m$objects$one_vs_rest)
    p = m$predict(d$X)
    expect_equal(colnames(p), paste0('m_probs_', c('a', 'b', 'c')))
    expect_equal(unname(rowSums(p)), rep(1, nrow(p)), tolerance = 1e-6)
    expect_gt(m$performance(d$X, d$y, metrics = 'accuracy'), 0.6)
    expect_equal(nrow(m$objects$features), 4)
  })
}

test_that("return types of a multi-class classifier are consistent", {
  skip_if_not_installed('xgboost')
  d = make_multiclass_data()
  m = CLS.XGBOOST(name = 'x', nrounds = 20, max_depth = 3, verbose = 0)
  m$fit(d$X, d$y)
  pr = m$predict(d$X)
  m$config$return = 'logit'
  lg = m$predict(d$X)
  expect_equal(colnames(lg), paste0('x_logit_', c('a', 'b', 'c')))
  expect_equal(unname(rowSums(lg)), rep(0, nrow(lg)), tolerance = 1e-8)
  expect_equal(mat(rml:::softmax_rows(lg)), mat(pr), tolerance = 1e-8)
  m$config$return = 'class'
  cl = m$predict(d$X)
  expect_equal(colnames(cl), 'x_class')
  expect_equal(cl[[1]], c('a', 'b', 'c')[max.col(as.matrix(pr), ties.method = 'first')])
  expect_equal(colnames(m$predict_probs(d$X)), c('a', 'b', 'c'))
})

test_that("numeric multi-class labels come back as numbers", {
  skip_if_not_installed('rpart')
  d = make_multiclass_data()
  y = c(a = 10, b = 20, c = 30)[as.character(d$y)]
  m = CLS.RPART.DT(name = 'r', return = 'class', verbose = 0)
  m$fit(d$X, unname(y))
  out = m$predict(d$X)[[1]]
  expect_true(is.numeric(out))
  expect_true(all(out %in% c(10, 20, 30)))
  m$config$return = 'probs'
  expect_equal(colnames(m$predict(d$X)), paste0('r_probs_', c(10, 20, 30)))
})

test_that("a binary classifier is trained one-vs-rest on a multi-class target", {
  d = make_multiclass_data()
  MY.LOGIT = setRefClass('MY.LOGIT', contains = 'CLASSIFIER', methods = list(
    model.fit = function(X, y){objects$model <<- stats::glm(y ~ ., data = cbind(X, y = y), family = stats::binomial)},
    model.predict = function(X){data.frame(p = stats::predict(objects$model, X, type = 'response'))}
  ))
  m = MY.LOGIT(name = 'ovr', verbose = 0)
  m$fit(d$X, d$y)
  expect_length(m$objects$model, 3)
  expect_length(m$objects$one_vs_rest, 3)
  p = m$predict(d$X)
  expect_equal(unname(rowSums(p)), rep(1, nrow(p)), tolerance = 1e-8)
  # the column of class 'b' is the normalised probability of the 'b'-vs-rest model
  ref = sapply(c('a', 'b', 'c'), function(k) stats::predict(stats::glm(y ~ ., data = cbind(d$X, y = as.numeric(d$y == k)), family = stats::binomial), type = 'response'))
  expect_equal(mat(p), mat(ref/rowSums(ref)), tolerance = 1e-6)
  expect_gt(m$performance(d$X, d$y, metrics = 'accuracy'), 0.6)
})

test_that("multi-class xgboost boosts a multinomial logistic regression (softmax margins)", {
  skip_if_not_installed('xgboost'); skip_if_not_installed('nnet')
  d = make_multiclass_data()
  lr = CLS.STATS.LR(name = 'lr', verbose = 0)
  # with no correction (eta = 0) the output equals the gradient transformer's output
  x0 = CLS.XGBOOST(name = 'x0', nrounds = 1, eta = 0, gradient_transformers = list(lr), verbose = 0)
  x0$fit(d$X, d$y)
  expect_equal(mat(x0$predict(d$X)), mat(lr$predict(d$X)), tolerance = 1e-6)
  # with correction it fits the training data better than the base model
  x1 = CLS.XGBOOST(name = 'x1', nrounds = 30, max_depth = 2, eta = 0.1, gradient_transformers = list(lr$deep_copy()), verbose = 0)
  x1$fit(d$X, d$y)
  expect_lt(x1$performance(d$X, d$y, 'log_loss'), lr$performance(d$X, d$y, 'log_loss'))
  # the trees alone are only the correction
  expect_false(isTRUE(all.equal(mat(x1$predict(d$X)), mat(x1$model.predict(d$X)))))
})

test_that("multinomial logistic regression learns a correction on top of its gradient transformer (offset)", {
  skip_if_not_installed('xgboost'); skip_if_not_installed('nnet')
  d = make_multiclass_data()
  g = CLS.XGBOOST(name = 'g', nrounds = 10, max_depth = 2, verbose = 0)
  m = CLS.STATS.LR(name = 'lr_on_xgb', gradient_transformers = list(g), verbose = 0)
  m$fit(d$X, d$y)
  G = rml:::softmax_margins(g$predict_probs(d$X))
  ref = nnet::multinom(y ~ x1 + x2 + x3 + x4 + offset(G), data = cbind(d$X, y = d$y), trace = FALSE, maxit = 1000)
  expect_equal(mat(m$predict(d$X)), mat(stats::fitted(ref)), tolerance = 1e-3)
})

test_that("glmnet classifier supports gradient transformers for binary and multi-class targets", {
  skip_if_not_installed('glmnet'); skip_if_not_installed('xgboost')
  d = make_multiclass_data()
  m = CLS.GLMNET.ENET(name = 'e', gradient_transformers = list(CLS.XGBOOST(name = 'g', nrounds = 10, max_depth = 2)), verbose = 0)
  m$fit(d$X, d$y)
  p = m$predict(d$X)
  expect_equal(unname(rowSums(p)), rep(1, nrow(p)), tolerance = 1e-6)
  expect_gt(m$performance(d$X, d$y, 'accuracy'), 0.6)
  b = make_binary_data()
  m2 = CLS.GLMNET.ENET(name = 'e2', gradient_transformers = list(CLS.XGBOOST(name = 'g2', nrounds = 10, max_depth = 2)), verbose = 0)
  m2$fit(b$X, b$y)
  expect_gt(gini(m2$predict(b$X)[[1]], b$y), 0.6)
})

test_that("several multi-class gradient transformers are averaged in softmax space", {
  skip_if_not_installed('xgboost'); skip_if_not_installed('nnet'); skip_if_not_installed('rpart')
  d = make_multiclass_data()
  g1 = CLS.STATS.LR(name = 'g1'); g2 = CLS.RPART.DT(name = 'g2', max_depth = 3)
  m = CLS.XGBOOST(name = 'm', nrounds = 1, eta = 0, gradient_transformers = list(g1, g2), verbose = 0)
  m$fit(d$X, d$y)
  G = (rml:::softmax_margins(g1$predict_probs(d$X)) + rml:::softmax_margins(g2$predict_probs(d$X)))/2
  expect_equal(mat(m$predict(d$X)), mat(rml:::softmax_rows(G)), tolerance = 1e-6)
})

test_that("a multi-class gradient transformer can be a set of margin columns", {
  skip_if_not_installed('xgboost')
  d = make_multiclass_data()
  X = d$X; X$ma = 0; X$mb = 1; X$mc = 0
  m = CLS.XGBOOST(name = 'o', nrounds = 1, eta = 0, gradient_transformers = list(c('ma', 'mb', 'mc')), features.exclude = c('ma', 'mb', 'mc'), verbose = 0)
  m$fit(X, d$y)
  expect_equal(mat(m$predict(X))[1, ], as.numeric(rml:::softmax_rows(matrix(c(0, 1, 0), 1))), tolerance = 1e-6)
})

test_that("classifiers without multi-class gradient support refuse gradient transformers on a multi-class target", {
  skip_if_not_installed('ranger'); skip_if_not_installed('nnet')
  d = make_multiclass_data()
  m = CLS.RANGER.RF(name = 'rf', gradient_transformers = list(CLS.STATS.LR()), verbose = 0)
  expect_error(m$fit(d$X, d$y), 'does not support gradient transformers on a multi-class target')
  # a binary gradient transformer cannot boost a multi-class model
  b = CLS.XGBOOST(name = 'b', nrounds = 2, gradient_transformers = list(REG.STATS.LNR(name = 'reg')), verbose = 0)
  expect_error(b$fit(d$X, d$y), 'must be a multi-class classifier')
  # ensemblers combine binary pupils
  expect_error(ENS.RML.AGGR(name = 'ag', verbose = 0)$fit(d$X, d$y), 'cannot be trained on a multi-class target')
})

test_that("a multi-class classifier feeds one column per class to the model using it as transformer", {
  skip_if_not_installed('ranger'); skip_if_not_installed('nnet')
  d = make_multiclass_data()
  m = CLS.STATS.LR(name = 'top', transformers = list(CLS.RANGER.RF(name = 'rf', num.trees = 50)), features.include.at = NULL, verbose = 0)
  m$fit(d$X, d$y)
  expect_setequal(m$objects$features$fname, paste0('rf_probs_', c('a', 'b', 'c')))
  expect_equal(ncol(m$predict(d$X)), 3)
})

test_that("a binary target given as labels is coded 0/1 and labels come back as classes", {
  d = make_binary_data()
  y = ifelse(d$y == 1, 'yes', 'no')
  m = CLS.STATS.LR(name = 'lr', return = 'class', verbose = 0)
  m$fit(d$X, y)
  expect_false(m$is_multiclass())
  expect_equal(m$objects$classes, c('no', 'yes'))
  expect_setequal(unique(m$predict(d$X)[[1]]), c('no', 'yes'))
  ref = CLS.STATS.LR(name = 'ref', verbose = 0); ref$fit(d$X, d$y)
  m$config$return = 'probs'
  expect_equal(m$predict(d$X)[[1]], ref$predict(d$X)[[1]])
  expect_equal(m$performance(d$X, y, metrics = 'gini'), ref$performance(d$X, d$y, metrics = 'gini'))
})

test_that("config 'classes' keeps a class missing from the training data", {
  skip_if_not_installed('xgboost')
  d = make_multiclass_data()
  keep = d$y != 'c'
  m = CLS.XGBOOST(name = 'x', nrounds = 5, classes = c('a', 'b', 'c'), verbose = 0)
  m$fit(d$X[keep, ], d$y[keep])
  expect_equal(ncol(m$predict(d$X)), 3)
})

test_that("cross-validation of a multi-class classifier scores log loss by default", {
  skip_if_not_installed('glmnet')
  d = make_multiclass_data()
  m = CLS.GLMNET.ENET(name = 'cv', cv.ntest = 2, verbose = 0)
  scores = unlist(m$performance.cv(d$X, d$y))
  expect_length(scores, 2)
  expect_true(all(scores > 0 & scores < log(3)))
  expect_false(m$fitted)
})

test_that("class-ratio sampling is refused and row sampling works for multi-class targets", {
  skip_if_not_installed('xgboost'); skip_if_not_installed('nnet')
  d = make_multiclass_data()
  m = CLS.XGBOOST(name = 's', nrounds = 3, smp.enabled = TRUE, smp.class_ratio = 0.5, verbose = 0)
  expect_error(m$fit(d$X, d$y), 'binary')
  m2 = CLS.XGBOOST(name = 's2', nrounds = 3, smp.enabled = TRUE, smp.sample_ratio = 0.5, gradient_transformers = list(CLS.STATS.LR(name = 'g')), verbose = 0)
  m2$fit(d$X, d$y)
  expect_true(m2$fitted)
})

test_that("multiclass_performance computes the usual metrics", {
  P = data.frame(a = c(0.7, 0.2, 0.1, 0.5), b = c(0.2, 0.5, 0.3, 0.3), c = c(0.1, 0.3, 0.6, 0.2))
  y = c('a', 'b', 'c', 'b')
  s = multiclass_performance(P, y, metrics = c('accuracy', 'log_loss', 'brier', 'f1', 'auc', 'gini'))
  expect_equal(s$accuracy, 0.75)
  expect_equal(s$log_loss, - mean(log(c(0.7, 0.5, 0.6, 0.3))))
  expect_equal(s$gini, 2*s$auc - 1)
  expect_error(multiclass_performance(P, y, 'pearson'), 'not available')
})
