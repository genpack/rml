#' @include transformers.R

#' @title Abstract base class of classifiers
#' @name CLASSIFIER-class
#' @aliases CLASSIFIER
#' @description
#' Base class of all rml classifiers, binary and multi-class. The number of classes is found from the target \code{y}
#' when the model is fitted:
#' \itemize{
#'   \item \strong{Binary} (0/1, logical, or any target with two labels): \code{model.predict()} returns the probability of class 1
#'     (the second label), and the \code{return} setting converts it to log-odds or 0/1 classes. Gradient transformer output
#'     (log-odds) is added before that conversion.
#'   \item \strong{Multi-class} (three labels or more, given as a factor, character or numeric vector): the model returns one
#'     column per class, \code{<name>_probs_<class>}. With \code{return = 'logit'} the columns are softmax margins (log-probabilities
#'     centred to mean zero per row); with \code{return = 'class'} there is one column holding the most likely label.
#'     Gradient transformers must be multi-class classifiers with the same classes (or a set of margin columns, one per class):
#'     their margins are added in softmax space, so the model learns a correction on top of them, as with multi-class gradient boosting.
#' }
#' Algorithms that support multi-class targets themselves (see \code{\link{mc_supporting_classifiers}}) are trained once on all classes.
#' Any other classifier is trained one-vs-rest: one binary model per class, whose probabilities are normalised to sum to 1.
#'
#' Inherit from this class to write your own classifier: implement \code{model.fit(X, y)} and \code{model.predict(X)}.
#' For a multi-class target \code{model.fit()} receives \code{y} coded as \code{0, 1, ..., K-1} (the position of the label in
#' \code{objects$classes}, minus one). If your algorithm handles that natively, override \code{supports_multiclass()} to return TRUE and
#' return a K-column probability matrix from \code{model.predict()}; otherwise do nothing and one-vs-rest is used.
#' @section Configuration:
#' Arguments specific to this class (see \code{\link{MODEL-class}} for arguments shared by all models):
#' \describe{
#'   \item{\code{return}}{\code{'probs'} (default), \code{'logit'} or \code{'class'}.}
#'   \item{\code{return_type_in_output}}{Add the return type to the output column name. Default TRUE.}
#'   \item{\code{classes}}{Optional vector of class labels, in the order of the output columns. By default the levels of a factor target,
#'     or the sorted unique values of any other target. Set it when a training sample may miss a class.}
#'   \item{\code{threshold}}{Probability threshold for \code{return = 'class'} (binary only). Default 0.5.}
#'   \item{\code{threshold_determination}}{\code{'set_as_config'} (default), \code{'maximum_f1'}, \code{'maximum_chi'} or \code{'label_rate_quantile'}: how the threshold is chosen on the training data (binary only).}
#'   \item{\code{metric}}{Main metric, default \code{'gini'} (\code{'f1'} for class output).}
#'   \item{\code{metrics}}{Default metrics of \code{performance()}: \code{'pearson'} for binary models, \code{'log_loss'} for multi-class models (see \code{\link{multiclass_performance}}).}
#'   \item{\code{sig_level}}{Significance level used by some subclasses. Default 0.1.}
#' }
#' @section Methods:
#' \describe{
#'   \item{\code{predict_probs(X)}}{Class probabilities whatever \code{return} is set to: a vector (probability of class 1) for binary models,
#'     a \code{data.frame} with one column per class for multi-class models.}
#'   \item{\code{is_multiclass()}}{TRUE once the model is fitted on a target with more than two classes.}
#'   \item{\code{supports_multiclass()}, \code{supports_multiclass_gradient_transformers()}, \code{supports_one_vs_rest()}}{What the algorithm can do with a multi-class target.}
#'   \item{\code{set_threshold(X, y)}}{Chooses \code{threshold} according to \code{threshold_determination}.}
#' }
#' @examples
#' X = iris[1:4]
#' m = CLS.RPART.DT(name = 'tree', verbose = 0)
#' m$fit(X, iris$Species)
#' head(m$predict(X))
#' m$performance(X, iris$Species, metrics = c('accuracy', 'log_loss'))
#' @seealso \code{\link{MODEL-class}}, \code{\link{classifier_transform_yout}}, \code{\link{multiclass_performance}}
#' @export CLASSIFIER
#' @exportClass CLASSIFIER
CLASSIFIER = setRefClass('CLASSIFIER', contains = "MODEL",
  methods = list(
    initialize = function(...){
      callSuper(...)
      initialize_classifier()
    },
    
    # Since this class is being used as a second parent class, it requires another initialize_classifier method.
    initialize_classifier = function(){
      type             <<- 'Binary Classifier'
      config[['sig_level']] <<- verify(config[['sig_level']], 'numeric', domain = c(0,1), default = 0.1)
      config[['return']]    <<- verify(config[['return']], 'character', domain = c('probs', 'logit', 'class'), default = 'probs')
      config[['return_type_in_output']] <<- verify(config[['return_type_in_output']], 'logical', lengths = 1, domain = c(T,F), default = T)
      config[['threshold']] <<- verify(config[['threshold']], 'numeric', lengths = 1, domain = c(0,1), default = 0.5)
      config[['threshold_determination']] <<- verify(config[['threshold_determination']], 'character', lengths = 1,
                                                domain = c('set_as_config', 'maximum_f1', 'maximum_chi', 'label_rate_quantile'), default = 'set_as_config')
      # todo: add 'target_precision', 'target_recall', 'ratio_quantile'
      reserved_words <<- c(reserved_words, 'sig_level', 'return', 'return_type_in_output', 'threshold', 'threshold_determination', 'classes')
      packages_required <<- c(packages_required, 'stats')
      if(is.null(config[['metric']])){
        config[['metric']] <<- chif(config[['return']] == 'class', 'f1', 'gini')
      }
      if(is.null(config$metrics)){config$metrics <<- 'pearson'}
    },

    fit = function(X, y){
      if(!fitted){
        y = classifier_prepare_fit(.self, y)
        callSuper(X, y)
        classifier_finish_fit(.self, X, y)
      }
    },

    fit_model = function(X, y){
      classifier_fit_model(.self, X, y)
    },

    predict_model = function(X){
      classifier_predict_model(.self, X)
    },

    is_multiclass = function(){
      length(objects$classes) > 2
    },

    # TRUE if model.fit() can be trained on a multi-class target coded 0, ..., K-1 and model.predict() then returns K probability columns.
    # Override in your own class once supported.
    supports_multiclass = function(){
      inherits(.self, mc_supporting_classifiers)
    },

    # TRUE if a multi-class model can learn a correction on top of the softmax margins of its gradient transformers.
    supports_multiclass_gradient_transformers = function(){
      inherits(.self, mc_gb_supporting_classifiers)
    },

    # FALSE for classifiers that cannot be trained one-vs-rest (for example ensemblers combining binary pupils)
    supports_one_vs_rest = function(){
      TRUE
    },

    supports_gradient_transformers = function(){
      chif(is_multiclass(), supports_multiclass_gradient_transformers(), inherits(.self, gb_supporting_classifiers))
    },

    transform_yout = function(X, Y = NULL){
      classifier_transform_yout(.self, X, Y)
    },

    # Returns predicted probabilities whatever the configured 'return' type:
    # a numeric vector (probability of class 1) for binary models, a data.frame with one column per class for multi-class models.
    predict_probs = function(X){
      keep = list(return = config$return, name_in_output = config$name_in_output, keep_columns = config$keep_columns, keep_features = config$keep_features,
                  return_type_in_output = config$return_type_in_output)
      config$return <<- 'probs'; config$name_in_output <<- FALSE; config$keep_columns <<- FALSE; config$keep_features <<- FALSE
      config$return_type_in_output <<- FALSE
      on.exit({for(cn in names(keep)){config[[cn]] <<- keep[[cn]]}})
      out = predict(X)
      if(is_multiclass()){
        colnames(out) <- objects$classes
        return(out)
      }
      out[[1]]
    },

    set_threshold = function(X, y){
      if(fitted & (config$threshold_determination != 'set_as_config') & !is_multiclass()){
        y_prob = predict_probs(X)
        if(config$threshold_determination == 'maximum_f1'){
          res = data.frame(y_pred = y_prob, y_true = y) %>% optSplit.f1('y_pred', 'y_true')
          config$threshold <<- res$split
        }
        else if(config$threshold_determination == 'maximum_chi'){
          res = data.frame(y_pred = y_prob, y_true = y) %>% optSplit.chi('y_pred', 'y_true')
          config$threshold <<- res$split
        }
        else if(config$threshold_determination == 'label_rate_quantile'){
          config$threshold <<- quantile(y_prob, probs = 1 - mean(y, na.rm = T), names = F)
        }
      }
    },

    performance = function(X, y, metrics = config$metrics, ...){
      if(is_multiclass()){
        # 'pearson' is the default metric of binary classifiers
        if(identical(metrics, 'pearson')){metrics = 'log_loss'}
        return(multiclass_performance(predict_probs(X), y, metrics = metrics))
      }
      # binary targets given as labels (e.g. 'no'/'yes') are compared as 0/1
      if(!identical(objects$classes, c('0', '1')) & !is.null(objects$classes)){y = classifier_encode(.self, y)}
      yp = predict(X) %>% {.[[ncol(.)]]}
      # we transform y only if yin has a transformer function and yout has not. This means the y in training set has been transformed
      # so the input y needs to have the same transformation to be comparable to the original label.
      # if yout has transformer function as well, then yp is already transformed and should be compared to y directly not to the transformed y
      if(!is.null(config$yin_transformer_function) & is.null(config$yout_transformer_function)){
        y = apply_y_function(config$yin_transformer_function, y, config$yin_transformer_arguments)
      }
      correlation(yp, y, metrics = metrics, ...)
    }
  )
)

#' @title Classifiers by multi-class capability
#' @name mc_supporting_classifiers
#' @description
#' \code{mc_supporting_classifiers}: classifier classes trained once on all classes of a multi-class target. Other classifiers are trained one-vs-rest.
#' \code{mc_gb_supporting_classifiers}: classifier classes that support gradient transformers on a multi-class target (boosting in softmax space).
#' Subclasses of these classes inherit the capability.
#' @seealso \code{\link{CLASSIFIER-class}}
#' @export
mc_supporting_classifiers = c('CLS.XGBOOST', 'CLS.STATS.LR', 'CLS.GLMNET.ENET', 'CLS.RANGER.RF', 'CLS.RPART.DT', 'CLS.E1071.NB',
                              'CLS.SKLEARN', 'CLS.SKLEARN.XGB', 'CLS.KERAS.DNN')

#' @rdname mc_supporting_classifiers
#' @export
mc_gb_supporting_classifiers = c('CLS.XGBOOST', 'CLS.STATS.LR', 'CLS.GLMNET.ENET', 'CLS.KERAS.DNN')

# ---- Shared classifier helpers ----
# They are functions rather than methods because CLS.SKLEARN inherits from two parents (TRM.SKLEARN first),
# so methods that MODEL also defines are hidden from it and must be repeated there.
# They are exported because methods inherited by classes defined outside rml run in the user's environment.

#' @title Helpers shared by all classifiers
#' @description
#' Steps of fitting and prediction shared by binary and multi-class classifiers. Methods of \code{\link{CLASSIFIER-class}} call them;
#' a class with several parents (like \code{\link{CLS.SKLEARN-class}}) calls them in its own methods.
#' \itemize{
#'   \item \code{classifier_setup_classes(model, y)} stores the class labels in \code{model$objects$classes}.
#'   \item \code{classifier_prepare_fit(model, y)} and \code{classifier_finish_fit(model, X, y)} run before and after \code{\link{MODEL-class}}'s \code{fit()}.
#'   \item \code{classifier_fit_model(model, X, y)} and \code{classifier_predict_model(model, X)} train and run the algorithm, one-vs-rest when needed.
#'   \item \code{multiclass_gradient(model, X, y)} is the aggregated softmax margin matrix of the gradient transformers.
#'   \item \code{softmax_rows(Z)} turns margins into probabilities; \code{softmax_margins(P)} turns probabilities into margins.
#' }
#' @param model A \code{\link{CLASSIFIER-class}} object.
#' @param X Input data.
#' @param y Target vector.
#' @param Z,P Matrices of margins or probabilities, one column per class.
#' @param eps Smallest probability before taking logs.
#' @name classifier_helpers
#' @keywords internal
NULL

# Finds the class labels of the target and stores them in objects$classes (character) and objects$class_labels (original type).
# A numeric or logical 0/1 target always has classes c('0', '1').
#' @rdname classifier_helpers
#' @export
classifier_setup_classes = function(model, y){
  labels = model$config[['classes']]
  if(is.null(labels)){
    if(is.factor(y)){
      labels = levels(droplevels(y))
    } else {
      if(is.logical(y)){y = as.numeric(y)}
      labels = sort(unique(y[!is.na(y)]))
      if(is.numeric(labels) && all(labels %in% c(0, 1))){labels = c(0, 1)}
    }
  }
  if(is.logical(labels)){labels = as.numeric(labels)}
  if(is.factor(labels)){labels = as.character(labels)}
  assert(length(labels) >= 1, sprintf("Model %s: the target has no labels!", model$name))
  if(length(labels) == 1){labels = chif(is.numeric(labels) && labels %in% c(0, 1), c(0, 1), c(labels, paste0('not_', labels)))}
  model$objects$class_labels <- labels
  model$objects$classes      <- as.character(labels)
}

#' @title Codes of class labels
#' @description Codes a classifier's target as \code{0, 1, ..., K-1}: the position of each label in \code{model$objects$classes}, minus one.
#'   Attributes of \code{y} (such as the output of gradient transformers) are kept.
#' @param model A fitted \code{\link{CLASSIFIER-class}} object (or one whose classes are set).
#' @param y Target vector.
#' @return \code{numeric} vector.
#' @keywords internal
#' @export
classifier_encode = function(model, y){
  yv = y
  if(is.logical(yv)){yv = as.numeric(yv)}
  codes = match(as.character(yv), model$objects$classes) - 1
  unknown = which(is.na(codes) & !is.na(yv))
  assert(length(unknown) == 0, sprintf("Model %s: labels %s are not among the classes %s!", model$name,
         paste(utils::head(unique(as.character(yv[unknown])), 5), collapse = ', '), paste(model$objects$classes, collapse = ', ')))
  codes = as.numeric(codes)
  if(!is.null(attr(y, 'gradient'))){attr(codes, 'gradient') <- attr(y, 'gradient')}
  return(codes)
}

#' @rdname classifier_helpers
#' @export
classifier_prepare_fit = function(model, y){
  if(inherits(model, 'MODEL') && !is.null(model$config$yin_transformer_function)){
    yt = apply_y_function(model$config$yin_transformer_function, y, model$config$yin_transformer_arguments)
  } else {yt = y}
  classifier_setup_classes(model, yt)
  if(model$is_multiclass()){
    model$type <- 'Multi-class Classifier'
    assert(model$supports_multiclass() || model$supports_one_vs_rest(),
           sprintf("Model %s of class %s cannot be trained on a multi-class target.", model$name, class(model)[1]))
    if(length(model$gradient_transformers) > 0){
      assert(model$supports_multiclass_gradient_transformers(),
             sprintf("Model %s of class %s does not support gradient transformers on a multi-class target. Supported classifiers: %s",
                     model$name, class(model)[1], paste(mc_gb_supporting_classifiers, collapse = ', ')))
    }
    if(identical(model$config$metrics, 'pearson')){model$config$metrics <- 'log_loss'}
    # labels are coded 0, ..., K-1 just before the algorithm is trained (fit_model), so transformers and gradient transformers see the original labels
    return(y)
  }
  model$type <- 'Binary Classifier'
  if(!identical(model$objects$classes, c('0', '1')) && is.null(model$config$yin_transformer_function)){y = classifier_encode(model, y)}
  return(y)
}

#' @rdname classifier_helpers
#' @export
classifier_finish_fit = function(model, X, y){
  if(is.null(model$objects$features$importance)){
    model$objects$features$importance <- 1.0/nrow(model$objects$features)
  }
  if(model$is_multiclass()){
    model$objects$n_output <- as.integer(chif(model$config[['return']] == 'class', 1, length(model$objects$classes)))
  } else {
    model$set_threshold(X, y)
    model$objects$n_output <- as.integer(1)
  }
}

# Trains the algorithm: once for binary targets and for algorithms supporting multi-class targets (with y coded 0, ..., K-1),
# otherwise one binary model per class (one-vs-rest). objects$model then holds the list of K models.
#' @rdname classifier_helpers
#' @export
classifier_fit_model = function(model, X, y){
  if(!model$is_multiclass()){return(model$model.fit(X, y))}
  yc = classifier_encode(model, y)
  model$objects$one_vs_rest <- NULL
  if(model$supports_multiclass()){return(model$model.fit(X, yc))}
  K = length(model$objects$classes)
  feats = model$objects$features
  models = list(); flist = list()
  for(k in sequence(K)){
    model$objects$features <- feats
    model$objects$model    <- NULL
    model$model.fit(X, as.numeric(yc == k - 1))
    models[[k]] <- model$objects$model
    fk = model$objects$features
    if(is.null(fk$importance)){fk$importance <- 1.0/nrow(fk)}
    flist[[k]] <- fk
  }
  # features used by any of the binary models; importance is the mean importance over the K models
  imp = vapply(feats$fname, function(f) mean(vapply(flist, function(fk) sum(fk$importance[fk$fname == f]), numeric(1))), numeric(1))
  feats$importance <- unname(imp)
  model$objects$features    <- feats[feats$fname %in% unique(unlist(lapply(flist, function(fk) fk$fname))), , drop = F]
  model$objects$model       <- models
  model$objects$one_vs_rest <- flist
}

# K-column probability matrix (data.frame) for multi-class models, model.predict() output for binary models
#' @rdname classifier_helpers
#' @export
classifier_predict_model = function(model, X){
  if(!model$is_multiclass()){return(model$model.predict(X))}
  classes = model$objects$classes; K = length(classes)
  if(is.null(model$objects$one_vs_rest)){
    out = as.data.frame(model$model.predict(X))
    assert(ncol(out) == K, sprintf("Model %s: model.predict() returned %s columns for %s classes!", model$name, ncol(out), K))
  } else {
    models = model$objects$model; feats = model$objects$features
    on.exit({model$objects$model <- models; model$objects$features <- feats})
    out = matrix(0, nrow = nrow(X), ncol = K)
    for(k in sequence(K)){
      model$objects$model    <- models[[k]]
      model$objects$features <- model$objects$one_vs_rest[[k]]
      out[, k] <- as.numeric(model$model.predict(X[model$objects$features$fname])[[1]])
    }
    out[!is.finite(out)] <- 0
    out = pmax(out, 0)
    tot = rowSums(out)
    out = out/ifelse(tot > 0, tot, 1)
    out[tot <= 0, ] <- 1.0/K
    out = as.data.frame(out)
  }
  colnames(out) <- classes
  return(out)
}

#' @rdname classifier_helpers
#' @export
softmax_rows = function(Z){
  Z = as.matrix(Z)
  Z = Z - apply(Z, 1, max)
  E = exp(Z)
  E/rowSums(E)
}

# Softmax margins of probabilities: log-probabilities centred to mean zero on each row
#' @rdname classifier_helpers
#' @export
softmax_margins = function(P, eps = 1e-15){
  L = log(pmin(pmax(as.matrix(P), eps), 1))
  L - rowMeans(L)
}

# Aggregated output of the gradient transformers of a multi-class classifier: a matrix of softmax margins with one column per class.
# A gradient transformer is a multi-class classifier with the same classes, or a character vector naming K margin columns of X (one per class, in the order of the classes).
#' @rdname classifier_helpers
#' @export
multiclass_gradient = function(model, X, y = NULL){
  classes = model$objects$classes; K = length(classes)
  GL = list()
  for(i in seq_along(model$gradient_transformers)){
    tr = model$gradient_transformers[[i]]
    if(inherits(tr, 'character')){
      assert(length(tr) == K, sprintf("Model %s: a gradient transformer given as columns must name %s margin columns, one per class.", model$name, K))
      assert(all(tr %in% wt_colnames(X)), sprintf("Gradient transformer columns %s not found in the data!", paste(tr %-% wt_colnames(X), collapse = ', ')))
      G = as.matrix(as.data.frame(X)[tr]); storage.mode(G) <- 'double'
    } else if(inherits(tr, 'CLASSIFIER')){
      if(!tr$fitted){tr$fit(X, y)}
      assert(tr$is_multiclass() && setequal(tr$objects$classes, classes),
             sprintf("Gradient transformer %s of multi-class model %s must be a multi-class classifier with classes %s.", tr$name, model$name, paste(classes, collapse = ', ')))
      G = softmax_margins(tr$predict_probs(X)[classes])
    } else {stop(sprintf("Gradient transformer %s of multi-class model %s must be a multi-class classifier or a set of %s margin columns!", i, model$name, K))}
    colnames(G) <- classes
    GL[[i]] <- G
  }
  if(length(GL) == 1){return(GL[[1]])}
  A = simplify2array(GL)
  G = apply(A, c(1, 2), model$config$gradient_transformers_aggregator)
  colnames(G) <- classes
  return(G)
}

#' @title Output transformation of classifiers
#' @description
#' Adds gradient transformer output (log-odds, or softmax margins for multi-class models) to the predicted probabilities,
#' applies the output function and converts to the configured \code{return} type. Used by all classifiers.
#' @param model A \code{\link{CLASSIFIER-class}} object.
#' @param X Input data.
#' @param Y \code{data.frame} of predicted probabilities (one column for binary models, one per class for multi-class models).
#' @return \code{data.frame}.
#' @keywords internal
#' @export
classifier_transform_yout = function(model, X, Y){
  cfg = model$config
  if(model$is_multiclass()){
    classes = model$objects$classes
    P = as.matrix(Y); P[!is.finite(P)] <- 0; P = pmax(P, 0)
    if(length(model$gradient_transformers) > 0){
      P = softmax_rows(log(pmax(P, 1e-15)) + model$y_gradient(X))
    }
    Y = as.data.frame(P); colnames(Y) <- classes
    if(!is.null(cfg$yout_transformer_function)){
      Y = apply_y_function(cfg$yout_transformer_function, Y, cfg$yout_transformer_arguments)
    }
    if(cfg[['return']] == 'logit'){
      Y = as.data.frame(softmax_margins(Y))
    } else if (cfg[['return']] == 'class'){
      Y = data.frame(class = model$objects$class_labels[max.col(as.matrix(Y), ties.method = 'first')], stringsAsFactors = FALSE)
      colnames(Y) <- chif(isTRUE(cfg[['return_type_in_output']]), 'class', '')
      return(Y)
    }
    colnames(Y) <- chif(isTRUE(cfg[['return_type_in_output']]), paste(cfg[['return']], classes, sep = '_'), classes)
    return(Y)
  }
  if(length(model$gradient_transformers) > 0){
    grad = model$y_gradient(X)
    for(i in numerics(Y)){Y[[i]] <- logit_inv(logit_fwd(Y[[i]]) + grad)}
  }
  if(!is.null(cfg$yout_transformer_function)){
    Y = apply_y_function(cfg$yout_transformer_function, Y, cfg$yout_transformer_arguments)
  }
  if(cfg[['return']] == 'logit'){
    for(i in numerics(Y)){Y[[i]] <- logit_fwd(Y[[i]])}
  } else if (cfg[['return']] == 'class'){
    for(i in numerics(Y)){Y[[i]] <- as.numeric(Y[[i]] > cfg[['threshold']])}
    # a binary target given as labels (e.g. 'no'/'yes') gets its labels back
    labels = model$objects$class_labels
    if(!is.null(labels) && !identical(model$objects$classes, c('0', '1'))){
      for(i in numerics(Y)){Y[[i]] <- labels[Y[[i]] + 1]}
    }
  }
  if(isTRUE(cfg[['return_type_in_output']])){
    colnames(Y) <- cfg[['return']]
  } else {colnames(Y) <- ''}
  return(Y)
}

#' @title Performance of a multi-class classifier
#' @description Scores class probabilities against the true labels.
#' @param probs \code{data.frame} or \code{matrix} of class probabilities, one column per class, named by class label.
#' @param y Vector of true labels.
#' @param metrics Any of \code{'accuracy'}, \code{'log_loss'} (multinomial), \code{'brier'} (multi-class Brier score),
#'   \code{'f1'} (macro-averaged F1 of the most likely class), \code{'auc'} (macro-averaged one-vs-rest AUC) and \code{'gini'} (\code{2*auc - 1}).
#' @return A number for one metric, otherwise a named \code{list}.
#' @examples
#' P = data.frame(a = c(0.7, 0.2, 0.1), b = c(0.2, 0.5, 0.3), c = c(0.1, 0.3, 0.6))
#' multiclass_performance(P, c('a', 'b', 'c'), metrics = c('accuracy', 'log_loss'))
#' @export
multiclass_performance = function(probs, y, metrics = 'log_loss'){
  supported = c('accuracy', 'log_loss', 'brier', 'f1', 'auc', 'gini')
  bad = metrics %-% supported
  assert(length(bad) == 0, sprintf("Metrics %s are not available for multi-class classifiers. Use: %s", paste(bad, collapse = ', '), paste(supported, collapse = ', ')))
  P = as.matrix(probs); classes = colnames(P)
  yc = match(as.character(y), classes)
  keep = !is.na(yc)
  P = P[keep, , drop = F]; yc = yc[keep]
  Y1 = matrix(0, nrow(P), ncol(P)); Y1[cbind(seq_along(yc), yc)] <- 1
  pred = max.col(P, ties.method = 'first')
  auc_macro = function(){
    mean(vapply(sequence(ncol(P)), function(k) auc_binary(P[, k], Y1[, k]), numeric(1)), na.rm = TRUE)
  }
  out = list()
  for(mt in metrics){
    out[[mt]] <- switch(mt,
      accuracy = mean(pred == yc),
      log_loss = - mean(log(pmax(P[cbind(seq_along(yc), yc)], 1e-15))),
      brier    = mean(rowSums((P - Y1)^2)),
      f1       = mean(vapply(sequence(ncol(P)), function(k){
                   tp = sum(pred == k & yc == k); fp = sum(pred == k & yc != k); fn = sum(pred != k & yc == k)
                   if(tp == 0) 0 else 2*tp/(2*tp + fp + fn)}, numeric(1))),
      auc      = auc_macro(),
      gini     = 2*auc_macro() - 1)
  }
  if(length(out) == 1){return(out[[1]])}
  return(out)
}

#' @title Wrapper for scikit-learn binary classifiers
#' @name CLS.SKLEARN-class
#' @aliases CLS.SKLEARN
#' @description
#' Superclass of scikit-learn classifiers: fits \code{sklearn.<model.module>.<model.class>} and returns \code{predict_proba()[, 2]}.
#' Requires Python with the module named below, reachable through reticulate. Set \code{python_address} to choose the Python executable; see \code{\link{python_setup}} and \code{vignette("rml-troubleshooting")} if the module is not found.
#'
#' Inherits from \code{\link{CLASSIFIER-class}}.
#' @section Configuration:
#' Arguments specific to this class (see \code{\link{MODEL-class}} for arguments shared by all models):
#' \describe{
#'   \item{\code{model.module}}{sklearn sub-module.}
#'   \item{\code{model.class}}{sklearn classifier class.}
#' }
#' @examples
#' \dontrun{
#' X = data.frame(a = rnorm(300), b = rnorm(300))
#' y = as.numeric(X$a - X$b + rnorm(300) > 0)
#' m = CLS.SKLEARN(model.module = 'naive_bayes', model.class = 'GaussianNB')
#' m$fit(X, y)
#' head(m$predict(X))
#' }
#' @export CLS.SKLEARN
CLS.SKLEARN = setRefClass('CLS.SKLEARN', contains = c('TRM.SKLEARN', "CLASSIFIER"),
   methods = list(
     initialize = function(...){
       callSuper(...)
       initialize_classifier()
     },
     
     model.predict = function(X){
       if(inherits(X, 'WIDETABLE')){X = wt_as_matrix(X)}
       retrieve_model()
       P = objects$model$predict_proba(X %>% data.matrix)
       # one column per class for multi-class targets (classes coded 0, ..., K-1, so sklearn's order is the order of objects$classes)
       if(is_multiclass()){return(as.data.frame(P))}
       P[,2, drop = F] %>% as.data.frame
     },
     
     # Methods of the second parent (CLASSIFIER) are hidden by the first parent (TRM.SKLEARN) when both define them, so repeat them here:
     fit = function(X, y){
       if(!fitted){
         y = classifier_prepare_fit(.self, y)
         callSuper(X, y)
         classifier_finish_fit(.self, X, y)
       }
     },

     fit_model = function(X, y){
       classifier_fit_model(.self, X, y)
     },

     predict_model = function(X){
       classifier_predict_model(.self, X)
     },

     supports_gradient_transformers = function(){
       chif(is_multiclass(), supports_multiclass_gradient_transformers(), inherits(.self, gb_supporting_classifiers))
     },

     transform_yout = function(X, Y = NULL){
       classifier_transform_yout(.self, X, Y)
     }
  )
)

#' @title K-nearest neighbours classifier (scikit-learn)
#' @name CLS.SKLEARN.KNN-class
#' @aliases CLS.SKLEARN.KNN
#' @description
#' Wraps \code{sklearn.neighbors.KNeighborsClassifier}. Any of its arguments (\code{n_neighbors}, \code{weights}, ...) can be passed; whole numbers are sent to Python as integers.
#' Requires Python with the module named below, reachable through reticulate. Set \code{python_address} to choose the Python executable; see \code{\link{python_setup}} and \code{vignette("rml-troubleshooting")} if the module is not found.
#'
#' Inherits from \code{\link{CLS.SKLEARN-class}}.
#' @examples
#' \dontrun{
#' X = data.frame(a = rnorm(300), b = rnorm(300))
#' y = as.numeric(X$a - X$b + rnorm(300) > 0)
#' m = CLS.SKLEARN.KNN(n_neighbors = 15L)
#' m$fit(X, y)
#' head(m$predict(X))
#' }
#' @export CLS.SKLEARN.KNN
CLS.SKLEARN.KNN = setRefClass('CLS.SKLEARN.KNN', contains = "CLS.SKLEARN",
  methods = list(
    initialize = function(...){
      callSuper(model.module = 'neighbors', model.class = 'KNeighborsClassifier', ...)
      description <<- 'K-Nearest Neighbors'

      # config$num_neighbors <<- verify(config$num_neighbors, c('numeric', 'integer'), default = 100) %>% as.integer
    }
  )
)

#' @title Fused lasso logistic regression (HDPenReg)
#' @name CLS.HDPENREG.FLASSO-class
#' @aliases CLS.HDPENREG.FLASSO
#' @description
#' Logistic regression with fused lasso penalty from \code{HDPenReg::EMfusedlasso}. Numeric features only.
#'
#' Inherits from \code{\link{CLASSIFIER-class}}.
#' @section Configuration:
#' Arguments specific to this class (see \code{\link{MODEL-class}} for arguments shared by all models):
#' \describe{
#'   \item{\code{lambda1}}{Lasso penalty. Default 1.}
#'   \item{\code{lambda2}}{Fusion penalty. Default 1.}
#' }
#' @examples
#' \dontrun{
#' X = data.frame(a = rnorm(300), b = rnorm(300))
#' y = as.numeric(X$a - X$b + rnorm(300) > 0)
#' m = CLS.HDPENREG.FLASSO(lambda1 = 0.1, lambda2 = 0.1)
#' m$fit(X, y)
#' head(m$predict(X))
#' }
#' @export CLS.HDPENREG.FLASSO
CLS.HDPENREG.FLASSO = setRefClass('CLS.HDPENREG.FLASSO', contains = 'CLASSIFIER', methods = list(
  initialize = function(...){
    callSuper(...)
    package     <<- 'HDPenReg'
    package_language <<- 'R'
    packages_required <<- c(packages_required, 'HDPenReg')
    description <<- 'Logistic Regression with Fusion Lasso'
    if(is.empty(name)){name <<- 'FLS' %>% paste0(sample(10000:99999, 1))}

    config$lambda1 <<- verify(config$lambda1, 'numeric', default = 1)
    config$lambda2 <<- verify(config$lambda2, 'numeric', default = 1)
    config$model   <<- verify(config$model,   'character', default = 'logistic')
  },

  model.fit = function(X, y){
    objects$features <<- objects$features %>% filter(fclass %in% c('numeric', 'integer'))
    X = X[objects$features$fname]
    if(inherits(X, 'WIDETABLE')){X = wt_as_matrix(X)}
    
    objects$model <<- do.call(HDPenReg::EMfusedlasso, list(X = X %>% as.matrix, y = y) %<==>% (config %>% list.remove(reserved_words)))
    objects$features$importance <<- objects$model$coefficient
  },

  model.predict = function(X){
    if(inherits(X, 'WIDETABLE')){X = wt_as_matrix(X)}
    
    X %>% as.matrix %*% objects$model$coefficient %>% logit_inv %>% as.data.frame
  }
))

#' @title Any mlr classification learner
#' @name CLS.MLR-class
#' @aliases CLS.MLR
#' @description
#' Wraps an mlr learner (\code{mlr::makeLearner(model_type, predict.type = 'prob')}).
#'
#' Inherits from \code{\link{CLASSIFIER-class}}.
#' @section Configuration:
#' Arguments specific to this class (see \code{\link{MODEL-class}} for arguments shared by all models):
#' \describe{
#'   \item{\code{model_type}}{mlr learner name, e.g. \code{'classif.randomForest'}. Default \code{'classif.gbm'}.}
#' }
#' @examples
#' \dontrun{
#' X = data.frame(a = rnorm(300), b = rnorm(300))
#' y = as.numeric(X$a - X$b + rnorm(300) > 0)
#' m = CLS.MLR(model_type = 'classif.logreg')
#' m$fit(X, y)
#' head(m$predict(X))
#' }
#' @export CLS.MLR
CLS.MLR = setRefClass('CLS.MLR', contains = "CLASSIFIER",
    methods = list(
      initialize = function(...){
        library(mlr)
        callSuper(...)
        description <<- 'MLR Model'
        package     <<- 'mlr'
        package_language <<- 'R'
        packages_required <<- c(packages_required, 'mlr')
        
        config$mlr_classification_models <<- mlr::listLearners('classif')

        if(is.empty(name)){name <<- 'MLR' %>% paste0(sample(10000:99999, 1))}
        config$model_type <<- verify(config$model_type, 'character', domain = config$mlr_classification_models %>% pull(class), default = 'classif.gbm')
        objects$model     <<- mlr::makeLearner(cl = config$model_type, predict.type = "prob")
      },

      model.fit = function(X, y){
          if(!inherits(y, 'factor')){y %<>% as.factor; assert(length(levels(y)) == 2)}

          tsk = mlr::makeClassifTask(data = cbind(X, label = y), target = 'label')
          mlr::train(objects$model, tsk) ->> objects$model
      },

      model.predict = function(X){
        stats::predict(objects$model, newdata = X) -> pred
        getPredictionProbabilities(pred) %>% as.data.frame
      }
    )
)

# A simple logistic regression classifier from SKLEARN python package:
# It extracts only numeric features, does no dummification for categorical columns.
#' @title Logistic regression (scikit-learn)
#' @name CLS.SKLEARN.LR-class
#' @aliases CLS.SKLEARN.LR
#' @description
#' Wraps \code{sklearn.linear_model.LogisticRegression} (arguments \code{C}, \code{penalty}, \code{solver}, ...). Uses numeric features only. Feature importance is the absolute coefficient scaled by the feature's standard deviation.
#' Requires Python with the module named below, reachable through reticulate. Set \code{python_address} to choose the Python executable; see \code{\link{python_setup}} and \code{vignette("rml-troubleshooting")} if the module is not found.
#'
#' \code{max_iter} defaults to 1000 (scikit-learn's default is 100). If scikit-learn still warns that \code{lbfgs failed to converge},
#' scale the features, for example with \code{transformers = list(MAP.RML.ZFS())}, or raise \code{max_iter}.
#'
#' Inherits from \code{\link{CLS.SKLEARN-class}}.
#' @section Configuration:
#' Arguments specific to this class (see \code{\link{MODEL-class}} for arguments shared by all models):
#' \describe{
#'   \item{\code{max_iter}}{Maximum solver iterations. Default 1000.}
#'   \item{other}{Any argument of \code{LogisticRegression}. Whole numbers are passed to Python as integers, so \code{max_iter = 500} works.}
#' }
#' @examples
#' \dontrun{
#' X = data.frame(a = rnorm(300), b = rnorm(300))
#' y = as.numeric(X$a - X$b + rnorm(300) > 0)
#' m = CLS.SKLEARN.LR(config = list(C = 0.5))  # C goes in config: C = would match new()'s Class argument
#' m$fit(X, y)
#' head(m$predict(X))
#' }
#' @export CLS.SKLEARN.LR
CLS.SKLEARN.LR = setRefClass('CLS.SKLEARN.LR', contains = "CLS.SKLEARN",
    methods = list(
      initialize = function(...){
        callSuper(model.module = 'linear_model', model.class = 'LogisticRegression', ...)
        description <<- 'Logistic Regression'
        if(is.empty(name)){name <<- 'SKLR' %>% paste0(sample(10000:99999, 1))}
        # scikit-learn's default (100) is often too few for unscaled data
        config$max_iter <<- verify(config$max_iter, c('numeric', 'integer'), lengths = 1, domain = c(1, Inf), default = 1000) %>% as.integer
      },

      model.fit = function(X, y){
          callSuper(X, y)
          X = X[objects$features$fname]
          # coef_ has one row per class for multi-class targets: a feature's weight is its mean absolute coefficient
          objects$model$coef_ %>% abs %>% as.matrix %>% colMeans %>% as.numeric -> weights
          assert(sum(weights > 0) > 0, "All coefficients are zero. SKLEARN-LR Model training failed!")
          # objects$features$importance <<- (weights/(X %>% apply(2, sd))) %>% na2zero %>% {./geomean(.[.>0])} %>% as.numeric
          objects$features$importance <<- (weights/(X %>% apply(2, sd))) %>% na2zero %>% {./geomean(.[.>0])} %>% vect.normalise %>% as.numeric
      },

      get.function = function(...){
        assert(fitted, 'Model not fitted!')
        rfun::build_lincomb(name = name, length(objects$features$fname), features = objects$features$fname, parameter_values = c(as.numeric(objects$model$intercept_), as.numeric(objects$model$coef_)), ...)
      }
   )
)

# A simple decision tree classifier from SKLEARN python package:
#' @title Decision tree classifier (scikit-learn)
#' @name CLS.SKLEARN.DT-class
#' @aliases CLS.SKLEARN.DT
#' @description
#' Wraps \code{sklearn.tree.DecisionTreeClassifier} (arguments \code{max_depth}, \code{min_samples_leaf}, ...).
#' Requires Python with the module named below, reachable through reticulate. Set \code{python_address} to choose the Python executable; see \code{\link{python_setup}} and \code{vignette("rml-troubleshooting")} if the module is not found.
#'
#' Inherits from \code{\link{CLS.SKLEARN-class}}.
#' @examples
#' \dontrun{
#' X = data.frame(a = rnorm(300), b = rnorm(300))
#' y = as.numeric(X$a - X$b + rnorm(300) > 0)
#' m = CLS.SKLEARN.DT(max_depth = 3L)
#' m$fit(X, y)
#' head(m$predict(X))
#' }
#' @export CLS.SKLEARN.DT
CLS.SKLEARN.DT = setRefClass('CLS.SKLEARN.DT', contains = "CLS.SKLEARN",
  methods = list(
    initialize = function(...){
      callSuper(model.module = 'tree', model.class = 'DecisionTreeClassifier', ...)
      description <<- 'Decision Tree'
      if(is.empty(name)){name <<- 'SKDT' %>% paste0(sample(10000:99999, 1))}
    }
  )
)

#' @title Logistic regression (stats::glm)
#' @name CLS.STATS.LR-class
#' @aliases CLS.STATS.LR
#' @description
#' Binomial \code{glm} on all input columns. Feature importance is derived from coefficient p-values (1 for p = 0, 0 for p >= 0.1).
#' Supports gradient transformers: their log-odds enter the model as an offset, so the regression learns the correction on top of them.
#' Other \code{glm} arguments (\code{weights}, \code{control}, ...) can be passed.
#'
#' Inherits from \code{\link{CLASSIFIER-class}}.
#' @examples
#' X = data.frame(a = rnorm(300), b = rnorm(300))
#' y = as.numeric(X$a - X$b + rnorm(300) > 0)
#' m = CLS.STATS.LR(name = 'lr')
#' m$fit(X, y)
#' head(m$predict(X))
#' # a logistic regression boosting an xgboost model, i.e. xgboost boosted by LR (requires the xgboost package):
#' if(requireNamespace('xgboost', quietly = TRUE)){
#'   m2 = CLS.STATS.LR(gradient_transformers = list(CLS.XGBOOST(nrounds = 10, verbose = 0)))
#'   m2$fit(X, y)
#' }
#' @export CLS.STATS.LR
CLS.STATS.LR = setRefClass('CLS.STATS.LR', contains = "CLASSIFIER",
                         methods = list(
                           initialize = function(...){
                             type             <<- 'Classifier'
                             description      <<- 'Logistic Regression'
                             package          <<- 'stats'
                             package_language <<- 'R'
                             
                             callSuper(...)
                             config$family <<- binomial
                             if(is.empty(name)){name <<- 'GLMLR' %>% paste0(sample(10000:99999, 1))}
                           },
                           
                           get.features.weight = function(){
                             objects$model.summary <<- summary(objects$model)
                             pv   = objects$model.summary$coefficients[-1, 'Pr(>|z|)'] %>% na2zero
                             names(pv) <- gsub('`', '', names(pv))
                             # Usually NA p-values appear when there is a perfect fit (100% R-squared), so each feature shall be considerd as important!?
                             keep = (pv < 0.1)
                             weights = pv
                             weights[!keep] <- 0
                             weights[keep]  <- 1.0 - weights[keep]/0.1
                             return(weights)
                           },
                           
                           model.fit = function(X, y){
                             if(is_multiclass()){return(model.fit.multinom(X, y))}
                             arguments = config %>% list.remove(c(reserved_words, 'family'))
                             data = as.data.frame(X)
                             data$.rml_y <- as.numeric(y)
                             rhs = paste0('`', colnames(X), '`', collapse = ' + ')
                             # Output of gradient transformers (log-odds) enters as an offset, so the regression learns the correction on top of it:
                             grad = attr(y, 'gradient')
                             if(!is.null(grad)){
                               data$.rml_offset <- as.numeric(grad)
                               rhs = paste(rhs, 'offset(.rml_offset)', sep = ' + ')
                             }
                             arguments$data <- data
                             arguments$formula <- as.formula(paste('.rml_y ~', rhs))
                             arguments$family <- stats::binomial
                             objects$model <<- do.call(stats::glm, args = arguments)
                             # Feature Importances:
                             gw = get.features.weight()
                             objects$features$importance <<- gw[objects$features$fname]
                           },
                           
                           # Multinomial logistic regression (nnet::multinom) for multi-class targets coded 0, ..., K-1.
                           # Softmax margins of gradient transformers enter as an offset matrix (one column per class).
                           model.fit.multinom = function(X, y){
                             assert(requireNamespace('nnet', quietly = TRUE), "Package 'nnet' is needed for multi-class logistic regression!")
                             K = length(objects$classes)
                             arguments = config %>% list.remove(c(reserved_words, 'family'))
                             arguments = arguments[names(arguments) %^% c(names(formals(nnet::multinom)), names(formals(nnet::nnet.default)))]
                             data = as.data.frame(X)
                             data$.rml_y <- factor(as.numeric(y), levels = sequence(K) - 1)
                             rhs = paste0('`', colnames(X), '`', collapse = ' + ')
                             grad = attr(y, 'gradient')
                             if(!is.null(grad)){
                               data$.rml_offset <- as.matrix(grad) %>% {colnames(.) <- NULL; .}
                               rhs = paste(rhs, 'offset(.rml_offset)', sep = ' + ')
                             }
                             arguments$data    <- data
                             arguments$formula <- as.formula(paste('.rml_y ~', rhs))
                             if(is.null(arguments$trace)){arguments$trace <- FALSE}
                             if(is.null(arguments$maxit)){arguments$maxit <- 1000}
                             if(is.null(arguments$MaxNWts)){arguments$MaxNWts <- max(1000, 2*K*(ncol(X) + 2))}
                             objects$model <<- do.call(nnet::multinom, args = arguments)
                             # Feature importance: mean absolute coefficient over classes, times the feature's standard deviation
                             cf = stats::coef(objects$model) %>% as.matrix
                             colnames(cf) <- gsub('`', '', colnames(cf))
                             sds = vapply(as.list(as.data.frame(X)), function(v) stats::sd(as.numeric(v)), numeric(1))
                             imp = colMeans(abs(cf[, objects$features$fname, drop = F]))*sds[objects$features$fname]
                             objects$features$importance <<- unname(imp) %>% na2zero
                           },

                           model.predict = function(X){
                             if(inherits(X, 'WIDETABLE')){X = wt_as_data_frame(X)}
                             X = as.data.frame(X) %>% na2zero
                             if(is_multiclass()){
                               # Softmax of the regression's margins (first class is the reference with margin 0). Computed from the
                               # coefficients because predict() of multinom does not handle an offset matrix.
                               if(length(gradient_transformers) > 0){X$.rml_offset <- matrix(0, nrow(X), length(objects$classes))}
                               terms = stats::delete.response(objects$model$terms)
                               mf = stats::model.frame(terms, X, na.action = stats::na.pass, xlev = objects$model$xlevels)
                               MM = stats::model.matrix(terms, mf, contrasts.arg = objects$model$contrasts)
                               cf = stats::coef(objects$model) %>% as.matrix
                               Z  = cbind(0, MM[, colnames(cf), drop = F] %*% t(cf))
                               return(as.data.frame(softmax_rows(Z)))
                             }
                             # Prediction of the regression alone; gradient transformer output is added later in transform_yout:
                             X$.rml_offset <- 0
                             objects$model %>% stats::predict(X, type = "response") %>% unname %>% as.data.frame
                           }
                           
                           # get.function = function(...){
                           #   assert(fitted, 'Model not fitted!')
                           #   xseq = paste0('x', sequence(nrow(objects$features)))
                           #   ldep = list(output = objects$features$fname)
                           #   for(pm in xseq){ldep[[pm]] <- objects$features$fname}
                           #   if(is.empty(transformers)){
                           #     fun = new('FUNCTION',
                           #               inputs        = objects$features$fname %>% as.list %>% {names(.)<-xseq;.},
                           #               objects       = list(model = objects$model),
                           #               rule.output   = function(inputs, params, objects){
                           #                 if(inherits(X, 'WIDETABLE')){X = wt_as_matrix(X)}
                           #                 objects$model$predict_proba(inputs %>% as.data.frame %>% data.matrix)[,2] %>% as.numeric
                           #               },
                           #               local_dependencies = ldep)
                           #     
                           #     if(config$return== 'logit'){
                           #       out = logit$copy()
                           #       out$inputs$x <- fun
                           #     } else {out = fun}
                           #     
                           #     out$name = paste('FN', name, sep = '_')
                           #   }
                           #   return(out)
                           # }
                         )
)


#' @title XGBoost classifier (Python xgboost)
#' @name CLS.SKLEARN.XGB-class
#' @aliases CLS.SKLEARN.XGB
#' @description
#' Wraps \code{xgboost.XGBClassifier} through reticulate (arguments \code{n_estimators}, \code{max_depth}, \code{learning_rate}, ...). For the R xgboost package use \code{\link{CLS.XGBOOST-class}}.
#' Requires Python with the module named below, reachable through reticulate. Set \code{python_address} to choose the Python executable; see \code{\link{python_setup}} and \code{vignette("rml-troubleshooting")} if the module is not found.
#'
#' Inherits from \code{\link{CLASSIFIER-class}}.
#' @section Configuration:
#' Arguments specific to this class (see \code{\link{MODEL-class}} for arguments shared by all models):
#' \describe{
#'   \item{\code{n_jobs}}{Number of threads (converted to integer).}
#' }
#' @examples
#' \dontrun{
#' X = data.frame(a = rnorm(300), b = rnorm(300))
#' y = as.numeric(X$a - X$b + rnorm(300) > 0)
#' m = CLS.SKLEARN.XGB(n_estimators = 50L, max_depth = 3L)
#' m$fit(X, y)
#' head(m$predict(X))
#' }
#' @export CLS.SKLEARN.XGB
CLS.SKLEARN.XGB = setRefClass('CLS.SKLEARN.XGB', contains = "CLASSIFIER",
    methods = list(
      initialize = function(...){
        config$model.module <<- 'xgboost'
        config$model.class  <<- 'XGBClassifier'
        
        if(!require(reticulate)) stop("Package 'reticulate' is not installed!")
        if(!is.null(config$python_address)){
          use_python(config$python_address)
        }

        type             <<- 'Classifier'
        description      <<- 'Extreme Gradient Boosting'
        package          <<- 'sklearn'
        package_language <<- 'Python'
        
        callSuper(...)
        if(is.empty(name)){name <<- 'SKXGB' %>% paste0(sample(10000:99999, 1))}
        if(!is.null(config$n_jobs)){config$n_jobs <<- as.integer(config$n_jobs)}
        objects$module <<- reticulate::import('xgboost')
      },
      
      model.save = function(path = getwd()){
        callSuper(path)
        save_model_object(paste0(path, '/', name, '.joblib'))
        release_model()
      },
      
      model.load = function(path = getwd()){
        callSuper(path)
        fn   = paste0(path, '/', name, '.joblib')
        pass = file.exists(fn)
        rutils::assert(pass, paste0('File ', fn , ' does not exist!'))
        if(pass){load_model_object(fn)}
      },
      
      save_model_object = function(filename){
        joblib = reticulate::import('joblib')
        joblib$dump(objects$model, filename)
      },
      
      load_model_object = function(filename){
        joblib = reticulate::import('joblib')
        objects$module <<- reticulate::import('xgboost')
        objects$model  <<- joblib$load(filename)
      },
      
      # save model object in a tempfile temporarily
      keep_model = function(filename){
        callSuper()
        objects$model_filename <<- tempfile() %>% gsub(pattern = "\\\\", replacement = "/")
        save_model_object(objects$model_filename)
      },
      
      retrieve_model = function(){
        callSuper()
        if(!is.null(objects$model_filename)){
          if(file.exists(objects$model_filename)){
            load_model_object(objects$model_filename)
          }
        }
      },
      
      model.fit = function(X, y){
        objects$features <<- objects$features %>% filter(fclass %in% c('numeric', 'integer'))
        X = X[objects$features$fname]
        if(inherits(X, 'WIDETABLE')){X = wt_as_matrix(X)}
        objects$module <<- reticulate::import('xgboost')

        objects$model <<- do.call(objects$module$XGBClassifier, python_args(config, reserved_words))
        objects$model$fit(X %>% data.matrix, y)
        imp = try(objects$model$feature_importances_ %>% as.numeric, silent = T)
        if(inherits(imp, 'numeric')) objects$features$importance <<- imp
      },

      model.predict = function(X){
        if(inherits(X, 'WIDETABLE')){X = wt_as_matrix(X)}
        P = objects$model$predict_proba(X %>% data.matrix)
        if(is_multiclass()){return(as.data.frame(P))}
        P[,2, drop = F] %>% as.data.frame
      },
      
      get.function = function(...){
        assert(fitted, 'Model not fitted!')
        xseq = paste0('x', sequence(nrow(objects$features)))
        ldep = list(output = objects$features$fname)
        for(pm in xseq){ldep[[pm]] <- objects$features$fname}
        if(is.empty(transformers)){
          fun = new('FUNCTION',
                    inputs        = objects$features$fname %>% as.list %>% {names(.)<-xseq;.},
                    objects       = list(model = objects$model),
                    rule.output   = function(inputs, params, objects){
                      if(inherits(X, 'WIDETABLE')){X = wt_as_matrix(X)}
                      objects$model$predict_proba(inputs %>% as.data.frame %>% data.matrix)[,2] %>% as.numeric
                    },
                    local_dependencies = ldep)

          if(config$return== 'logit'){
            out = logit$copy()
            out$inputs$x <- fun
          } else {out = fun}

          out$name = paste('FN', name, sep = '_')
        }
        return(out)
      }
    )
)

#' @title Support vector machine classifier (scikit-learn)
#' @name CLS.SKLEARN.SVM-class
#' @aliases CLS.SKLEARN.SVM
#' @description
#' Wraps \code{sklearn.svm.SVC} with \code{probability = TRUE} (arguments \code{C}, \code{kernel}, \code{gamma}, ...).
#' Requires Python with the module named below, reachable through reticulate. Set \code{python_address} to choose the Python executable; see \code{\link{python_setup}} and \code{vignette("rml-troubleshooting")} if the module is not found.
#'
#' Inherits from \code{\link{CLS.SKLEARN-class}}.
#' @examples
#' \dontrun{
#' X = data.frame(a = rnorm(300), b = rnorm(300))
#' y = as.numeric(X$a - X$b + rnorm(300) > 0)
#' m = CLS.SKLEARN.SVM(config = list(C = 1))
#' m$fit(X, y)
#' head(m$predict(X))
#' }
#' @export CLS.SKLEARN.SVM
CLS.SKLEARN.SVM = setRefClass('CLS.SKLEARN.SVM', contains = "CLS.SKLEARN",
   methods = list(
     initialize = function(...){
       callSuper(model.module = 'svm', model.class = 'SVC', ...)
       description <<- 'Support Vector Machine'
       config$probability <<- T
       
       if(is.empty(name)){name <<- 'SKSVM' %>% paste0(sample(10000:99999, 1))}
     }
   )
)

#' @title Deep neural network classifier (keras)
#' @name CLS.KERAS.DNN-class
#' @aliases CLS.KERAS.DNN
#' @description
#' Dense feed-forward network built with keras/tensorflow. Supports gradient transformers: their log-odds are fed as a
#' second input and added to the network's linear output inside a custom logistic loss.
#'
#' Inherits from \code{\link{CLASSIFIER-class}}.
#' @section Configuration:
#' Arguments specific to this class (see \code{\link{MODEL-class}} for arguments shared by all models):
#' \describe{
#'   \item{\code{num_layers}}{Number of hidden layers (1 to 25). Default 1.}
#'   \item{\code{first_layer_nodes}}{Units in the first hidden layer. Default 128.}
#'   \item{\code{layer_nodes_ratio}}{Each layer has this share of the previous layer's units. Default 0.4.}
#'   \item{\code{layers_activation}}{Activation of hidden layers. Default \code{'relu'}.}
#'   \item{\code{layers_dropout}}{Dropout rate after each hidden layer. Default 0.25.}
#'   \item{\code{layers}}{Custom list of layer specifications; overrides the five settings above.}
#'   \item{\code{kernel_regularization_penalty_l1, kernel_regularization_penalty_l2}}{Weight penalties. Default 0.}
#'   \item{\code{activity_regularization_penalty_l1, activity_regularization_penalty_l2}}{Activity penalties. Default 0.}
#'   \item{\code{kernel_initializer}}{Initializer; by default uniform between \code{initializer_minval} (-0.1) and \code{initializer_maxval} (0.1) with \code{initializer_seed} (42).}
#'   \item{\code{epochs}}{Training epochs. Default 5.}
#'   \item{\code{batch_size}}{Default 32.}
#'   \item{\code{optimizer}}{One of \code{'adam'} (default), \code{'adadelta'}, \code{'adagrad'}, \code{'adamax'}, \code{'nadam'}, \code{'rmsprop'}, \code{'sgd'}.}
#'   \item{\code{learning_rate}}{Default 1e-4.}
#'   \item{\code{loss}}{Keras loss. Default \code{'categorical_crossentropy'}.}
#'   \item{\code{callback}}{Function called at the end of each epoch.}
#' }
#' @examples
#' \dontrun{
#' X = data.frame(a = rnorm(300), b = rnorm(300))
#' y = as.numeric(X$a - X$b + rnorm(300) > 0)
#' m = CLS.KERAS.DNN(num_layers = 2, epochs = 10)
#' m$fit(X, y)
#' head(m$predict(X))
#' }
#' @export CLS.KERAS.DNN
CLS.KERAS.DNN = setRefClass('CLS.KERAS.DNN', contains = 'CLASSIFIER',
  methods = c(
    initialize = function(...){
      callSuper(...)
      description       <<- 'Deep Neural Network'
      package           <<- 'keras'
      package_language  <<- 'python'
      packages_required <<- c(packages_required, 'keras', 'tensorflow')
      

      library(tensorflow)
      library(keras)
      if(is.empty(name)){name <<- 'KRSNN' %>% paste0(sample(10000:99999, 1))}

      # config$outputs <<- config$outputs %>% verify(c('numeric', 'integer'), lengths = 1, default = 2) %>% as.integer
      config$kernel_regularization_penalty_l1    <<- verify(config$kernel_regularization_penalty_l1,   'numeric', lengths = 1, default = 0.0)
      config$kernel_regularization_penalty_l2    <<- verify(config$kernel_regularization_penalty_l2,   'numeric', lengths = 1, default = 0.0)
      config$activity_regularization_penalty_l1  <<- verify(config$activity_regularization_penalty_l1, 'numeric', lengths = 1, default = 0.0)
      config$activity_regularization_penalty_l2  <<- verify(config$activity_regularization_penalty_l2, 'numeric', lengths = 1, default = 0.0)
      if(!inherits(config$kernel_initializer, 'character')){
        if(!inherits(config$kernel_initializer, 'keras.initializers.Initializer')){
          config$initializer_minval <<- verify(config$initializer_minval, 'numeric', lengths = 1, default = - 0.1)
          config$initializer_maxval <<- verify(config$initializer_maxval, 'numeric', lengths = 1, default =   0.1)
          config$initializer_seed   <<- verify(config$initializer_seed  , c('integer', 'numeric'), lengths = 1, default = 42)  %>% as.integer
          config$kernel_initializer <<- initializer_random_uniform(minval = config$initializer_minval, maxval = config$initializer_maxval, seed = config$initializer_seed)
        }
      }
      config$num_layers         <<- verify(config$num_layers, c('integer', 'numeric'), lengths = 1, domain = c(1, 25), default = 1)   %>% as.integer
      config$first_layer_nodes  <<- verify(config$first_layer_nodes, c('integer', 'numeric'), lengths = 1, default = 128) %>% as.integer
      config$layer_nodes_ratio  <<- verify(config$layer_nodes_ratio, 'numeric', lengths = 1, default = 0.4)
      config$layers_activation  <<- verify(config$layers_activation, c('character', 'function'), lengths = 1, default = 'relu')
      config$layers_dropout     <<- verify(config$layers_dropout, 'numeric', lengths = 1, default = 0.25)
      # config$output_activation  <<- config$output_activation %>% verify(c('character', 'function'), lengths = 1, default = 'softmax')

      if(is.null(config$layers)){config$layers <<- create_keras_layers(config)}

      config$epochs     <<- verify(config$epochs,     c('numeric', 'integer'), lengths = 1, default = 5) %>% as.integer
      config$callback   <<- verify(config$callback,   'function', default = function(epoch, logs){
        if(config$verbose > 0){cat('Epoch:', epoch, ' Loss:', logs$loss, 'Validation Loss:', logs$val_loss, '\n')}})
      config$batch_size <<- verify(config$batch_size, c('numeric', 'integer'), lengths = 1, default = 32) %>% as.integer
      config$optimizer  <<- verify(config$optimizer, c('character', 'function'), lengths = 1, default = 'adam',
          domain = c('adadelta', 'adagrad', 'adam', 'adamax', 'nadam', 'rmsprop', 'sgd'))
      config$learning_rate  <<- verify(config$learning_rate, 'numeric', lengths = 1, default = 0.0001)
      if(!inherits(config$loss, 'function')){
        config$loss <<- verify(config$loss, 'character', lengths = 1, default = 'categorical_crossentropy', varname = "'loss'",
                 domain = c('categorical_crossentropy', 'mean_squared_error', 'mean_absolute_error', 'mean_absolute_percentage_error', 'mean_squared_logarithmic_error', 'squared_hinge', 'hinge', 'categorical_hinge', 'logcosh', 'huber_loss', 'sparse_categorical_crossentropy', 'binary_crossentropy', 'kullback_leibler_divergence', 'poisson', 'cosine_proximity'))
      }
    },

    model.fit = function(X, y){
      objects$features <<- objects$features %>% filter(fclass %in% c('numeric', 'integer'))
      X = X[objects$features$fname]

      # number of classes: 2 for binary targets, K for multi-class targets coded 0, ..., K-1
      nc = as.integer(max(2, length(objects$classes)))
      multi = is_multiclass()
      # one-hot labels built in R: keras' to_categorical() depends on which Python keras reticulate loaded
      onehot = diag(nc)[as.integer(y) + 1, , drop = F]
      if(is.empty(gradient_transformers)){
        target = onehot
      } else if(multi){
        # one-hot labels, then K unused columns matching the gradient columns of the output
        target = cbind(onehot, matrix(0, length(y), nc))
      } else {
        # Second column is a placeholder: the custom loss only reads the first. Must be float to match the network output.
        target = cbind(as.numeric(y), 0)
      }

      # Build the NN:
      if(is.null(objects$model)){
        input_layer = layer_input(shape = ncol(X), name = 'input')
        # objects$model <<- keras_model_sequential()

        sequential = input_layer
        for(i in config$layers %>% length %>% sequence){
          lyr = config$layers[[i]]
          sequential %<>% add_keras_layer_dense(lyr)
        }

        if(is.empty(gradient_transformers)){
          output_layer = sequential %>% layer_dense(name = 'output', units = nc, activation = 'softmax')
          objects$model <<- keras_model(inputs = input_layer, outputs = output_layer)
        } else if(multi){
          # Softmax cross-entropy of the network's margins plus the gradient transformers' margins (first nc columns: network, last nc: gradient)
          config$loss <<- function(y_true, y_pred){
            tf <- tensorflow::tf
            z <- y_pred[, 1:nc] + y_pred[, (nc + 1):(2*nc)]
            y <- y_true[, 1:nc]
            tf$reduce_mean(tf$reduce_logsumexp(z, axis = -1L) - tf$reduce_sum(y*z, axis = -1L))
          }
          grad_input   = layer_input(shape = nc, name = 'gradient')
          output_layer = sequential %>% layer_dense(name = 'output', units = nc, activation = 'linear')
          output_layer = layer_concatenate(list(output_layer, grad_input))
          objects$model <<- keras_model(inputs = list(grad_input, input_layer), outputs = output_layer)
        } else {
          config$loss <<- function(y_true, y_pred){
            # logistic loss of the network's logit plus the gradient transformer's logit (softplus(-z) = log(1 + exp(-z)), stable)
            tf <- tensorflow::tf
            z <- y_pred[,1] + y_pred[,2]
            y <- y_true[,1]
            tf$reduce_mean(y*tf$nn$softplus(- z) + (1.0 - y)*tf$nn$softplus(z))
          }
          grad_input   = layer_input(shape = 1, name = 'gradient')
          output_layer = sequential %>% layer_dense(name = 'output', units = 1, activation = 'linear')
          output_layer = layer_concatenate(list(output_layer, grad_input))
          objects$model <<- keras_model(inputs = list(grad_input, input_layer), outputs = output_layer)
        }

        # Compile the NN:
        optmzr = get(paste('optimizer', config$optimizer, sep = '_'), envir = asNamespace('keras'))(learning_rate = config$learning_rate)
        # categorical accuracy is meaningless for the (margins, gradient) output used with gradient transformers
        mtrcs  = chif(is.empty(gradient_transformers), list('categorical_accuracy'), list())
        # the method works with Keras 2 (tf_keras) and Keras 3 model objects
        objects$model$compile(loss = config$loss, optimizer = optmzr, metrics = mtrcs)
      }

      if(inherits(X, 'WIDETABLE')){X = wt_as_matrix(X)}
      if(is.empty(gradient_transformers)){
        objects$model$fit(X %>% data.matrix, target,
                          epochs = config$epochs,
                          batch_size = config$batch_size,
                          validation_split = 0.2, verbose = as.integer(config$verbose > 0),
                          callbacks = list(callback_lambda(on_epoch_end = config$callback))) ->> objects$history
      } else {
        objects$model$fit(list(attr(y, 'gradient') %>% data.matrix, X %>% data.matrix), target,
                          epochs = config$epochs,
                          batch_size = config$batch_size,
                          validation_split = 0.2, verbose = as.integer(config$verbose > 0),
                          callbacks = list(callback_lambda(on_epoch_end = config$callback))) ->> objects$history
        }
    },

    model.predict = function(X){
      if(inherits(X, 'WIDETABLE')){X = wt_as_matrix(X)}
      if(is_multiclass()){
        nc = length(objects$classes)
        if(is.empty(gradient_transformers)){
          return(objects$model$predict(X %>% data.matrix, verbose = 0L) %>% as.data.frame)
        }
        # network margins only; gradient transformer margins are added later in transform_yout
        M = objects$model$predict(list(matrix(0, nrow(X), nc), X %>% data.matrix), verbose = 0L)[, sequence(nc), drop = F]
        return(as.data.frame(softmax_rows(M)))
      }
      if(is.empty(gradient_transformers)){
        XOUT = objects$model$predict(X %>% data.matrix, verbose = 0L) %>% as.data.frame %>% {.[,2, drop = F]}
      } else {
        XOUT = objects$model$predict(list(rep(0, nrow(X)) %>% data.matrix, X %>% data.matrix), verbose = 0L)[,1] %>% logit_inv %>% as.data.frame
      }
    },

    model.save = function(path = getwd()){
      callSuper(path)
      keras::save_model_hdf5(object = objects$model, filepath = paste0(path, '/', name, '.hdf5'))
    },

    model.load = function(path = getwd()){
      callSuper(path)
      fn   = paste0(path, '/', name, '.hdf5')
      pass = file.exists(fn)
      warnif(!pass, paste0('File ', fn , ' does not exist!'))
      if(pass){
        objects$model <<- keras::load_model_hdf5(filepath = fn)
      }
    }
))

#' @title Gradient boosted trees on Spark (sparklyr)
#' @name CLS.SPARKLYR.GBT-class
#' @aliases CLS.SPARKLYR.GBT
#' @description
#' Trains \code{sparklyr::ml_gbt_classifier} on a Spark connection. Other arguments of that function can be passed.
#'
#' Inherits from \code{\link{CLASSIFIER-class}}.
#' @section Configuration:
#' Arguments specific to this class (see \code{\link{MODEL-class}} for arguments shared by all models):
#' \describe{
#'   \item{\code{spark_home}}{Spark installation. Default \code{Sys.getenv('SPARK_HOME')}.}
#'   \item{\code{spark_config}}{Spark configuration. Default \code{sparklyr::spark_config()}.}
#'   \item{\code{connection}}{An existing Spark connection; a local one is created if missing.}
#' }
#' @examples
#' \dontrun{
#' X = data.frame(a = rnorm(300), b = rnorm(300))
#' y = as.numeric(X$a - X$b + rnorm(300) > 0)
#' m = CLS.SPARKLYR.GBT(max_iter = 20)
#' m$fit(X, y)
#' head(m$predict(X))
#' }
#' @export CLS.SPARKLYR.GBT
CLS.SPARKLYR.GBT = setRefClass('CLS.SPARKLYR.GBT', contains = 'CLASSIFIER', methods = list(
  initialize = function(...){
    callSuper(...)
    description      <<- 'Gradient Boosted Tree on Spark'
    package          <<- 'sparklyr'
    package_language <<- 'R'
    packages_required <<- c(packages_required, 'sparklyr')
    
    if(is.empty(name)){name <<- 'SPRGBT' %>% paste0(sample(1000:9999, 1))}
    config$spark_home <<- verify(config$spark_home, 'character', default = Sys.getenv('SPARK_HOME'))
    if(is.null(config$spark_config)){config$spark_config <<- sparklyr::spark_config()}
    if(is.null(config$connection)){
      config$connection <<- sparklyr::spark_connect(
        master = "local",
        spark_home = config$spark_home,
        spark_config = config$spark_config)}
  },

  model.fit = function(X, y){
      X_TBL    = sparklyr::sdf_copy_to(sc = config$connection, x = cbind(X, label = y), name = 'X_TBL', memory = T, repartition = 10)
      features = colnames(X)
      formula  = paste0('label ~ ', paste(features, collapse = ' + ')) %>% as.formula
      objects$model <<- do.call(sparklyr::ml_gbt_classifier, list(X = X_TBL, formula = formula) %<==>% (config %>% list.remove(reserved_words)))
      imp = try(objects$model$model$feature_importances() %>% as.numeric, silent = T)
      if(inherits(imp, 'numeric')) objects$features$importance <<- imp
  },

  model.predict = function(X){
    X_TBL = sparklyr::sdf_copy_to(sc = config$connection, x = X, name = 'X_TBL', memory = T, repartition = 10)
    sparklyr::ml_predict(objects$model, X_TBL) %>% pull(prediction) %>% as.data.frame
  }
))


#' @title Naive Bayes classifier (e1071)
#' @name CLS.E1071.NB-class
#' @aliases CLS.E1071.NB
#' @description
#' Wraps \code{e1071::naiveBayes}.
#'
#' Inherits from \code{\link{CLASSIFIER-class}}.
#' @examples
#' \dontrun{
#' X = data.frame(a = rnorm(300), b = rnorm(300))
#' y = as.numeric(X$a - X$b + rnorm(300) > 0)
#' m = CLS.E1071.NB()
#' m$fit(X, y)
#' head(m$predict(X))
#' }
#' @export CLS.E1071.NB
CLS.E1071.NB = setRefClass('CLS.E1071.NB', contains = 'CLASSIFIER', methods = list(
    initialize = function(...){
      callSuper(...)
      description <<- 'Naive Bayes'
      package <<- 'e1071'
      package_language <<- 'R'
      packages_required <<- c(packages_required, 'e1071')
      

      if(is.empty(name)){name <<- 'E1071NB' %>% paste0(sample(10000:99999, 1))}
      library(e1071)
    },

    model.fit = function(X, y){
      require(package, character.only = T) %>% assert(paste('Package', package, 'not found!'))
      # classes are coded 0, ..., K-1 (K = 2 for binary targets)
      label = factor(y, levels = sequence(max(2, length(objects$classes))) - 1)
      objects$model <<- e1071::naiveBayes(X, label)
    },

    # probability of class 1, or of each class for multi-class targets (predict() of naiveBayes returns the class by default)
    model.predict = function(X){
      require(package, character.only = T) %>% assert(paste('Package', package, 'not found!'))
      p = stats::predict(objects$model, X[objects$features$fname], type = 'raw')
      if(is_multiclass()){return(as.data.frame(p))}
      data.frame(prob = p[, '1'])
    }

  ))

#' @title Decision tree classifier (rpart)
#' @name CLS.RPART.DT-class
#' @aliases CLS.RPART.DT
#' @description
#' Wraps \code{rpart::rpart} (CART) and predicts the share of class 1 in each leaf.
#'
#' Inherits from \code{\link{CLASSIFIER-class}}.
#' @section Configuration:
#' \describe{
#'   \item{\code{max_depth}}{Maximum depth of the tree. Default 6.}
#'   \item{\code{min_leaf}}{Minimum number of rows in a leaf. Default 30.}
#'   \item{\code{cp}}{Complexity parameter: a split must improve the fit by this share. Default 0.001.}
#' }
#' Other parameters of \code{rpart::rpart.control} can be given by name.
#' @examples
#' \dontrun{
#' X = data.frame(a = rnorm(500), b = rnorm(500))
#' y = as.numeric(X$a * X$b + rnorm(500, sd = 0.3) > 0)
#' m = CLS.RPART.DT(max_depth = 4)
#' m$fit(X, y)
#' head(m$predict(X))
#' }
#' @export CLS.RPART.DT
CLS.RPART.DT = setRefClass('CLS.RPART.DT', contains = 'CLASSIFIER', methods = list(
    initialize = function(...){
      callSuper(...)
      description <<- 'Decision Tree'
      package     <<- 'rpart'
      package_language <<- 'R'
      packages_required <<- c(packages_required, 'rpart')
      config$max_depth <<- verify(config$max_depth, c('numeric', 'integer'), lengths = 1, default = 6)
      config$min_leaf  <<- verify(config$min_leaf, c('numeric', 'integer'), lengths = 1, default = 30)
      config$cp        <<- verify(config$cp, c('numeric', 'integer'), lengths = 1, default = 0.001)
      if(is.empty(name)){name <<- 'RPRTDT' %>% paste0(sample(10000:99999, 1))}
    },

    model.fit = function(X, y){
      assert(requireNamespace('rpart', quietly = TRUE), "Package 'rpart' not found!")
      X = X[objects$features$fname]
      ctrl_args = config[names(config) %^% setdiff(names(formals(rpart::rpart.control)), '...')]
      ctrl_args$maxdepth  = config$max_depth
      ctrl_args$minbucket = config$min_leaf
      ctrl_args$cp        = config$cp
      ctrl = do.call(rpart::rpart.control, ctrl_args)
      # classes are coded 0, ..., K-1 (K = 2 for binary targets)
      objects$model <<- rpart::rpart(.y ~ ., data = cbind(X, .y = factor(y, levels = sequence(max(2, length(objects$classes))) - 1)), method = 'class', control = ctrl)
    },

    # probability of class 1, or of each class for multi-class targets
    model.predict = function(X){
      p = stats::predict(objects$model, X[objects$features$fname], type = 'prob')
      if(is_multiclass()){return(as.data.frame(p))}
      data.frame(prob = p[, '1'])
    }
  ))

# Multinominal Naive Bayes Classifier:
#' @title Multinomial naive Bayes classifier (scikit-learn)
#' @name CLS.SKLEARN.MNB-class
#' @aliases CLS.SKLEARN.MNB
#' @description
#' Wraps \code{sklearn.naive_bayes.MultinomialNB}. Uses integer (count) columns only.
#' Requires Python with the module named below, reachable through reticulate. Set \code{python_address} to choose the Python executable; see \code{\link{python_setup}} and \code{vignette("rml-troubleshooting")} if the module is not found.
#'
#' Inherits from \code{\link{CLS.SKLEARN-class}}.
#' @examples
#' \dontrun{
#' X = data.frame(a = rnorm(300), b = rnorm(300))
#' y = as.numeric(X$a - X$b + rnorm(300) > 0)
#' X$c = rpois(300, 3)
#' m = CLS.SKLEARN.MNB()
#' m$fit(X, y)
#' head(m$predict(X))
#' }
#' @export CLS.SKLEARN.MNB
CLS.SKLEARN.MNB = setRefClass('CLS.SKLEARN.MNB', contains = 'CLS.SKLEARN', methods = list(
    initialize = function(...){
      callSuper(model.module = 'naive_bayes', model.class = 'MultinomialNB', ...)
      description <<- 'Multinominal Naive Bayes'
      
      if(is.empty(name)){name <<- 'SKMNB' %>% paste0(sample(10000:99999, 1))}
    },

    model.fit = function(X, y){
        objects$features <<- objects$features %>% filter(fclass == 'integer')
        X = X[objects$features$fname]
        if(ncol(X) == 0){stop('No integer columns left!')}
        
        callSuper(X, y)
    }
  )
)

# pmg_accuracy: Performance Metric with Gradient: Accuracy
# Accuracy as loss
#' @rdname xgboost_eval_functions
#' @export
pmg_accuracy <- function(preds, dtrain){
  labels <- xgboost::getinfo(dtrain, "label")
  lgrads <- attr(dtrain, 'gradient')
  # base margin (gradient transformer output) is already included in preds; old-style gradient attribute is added if present:
  if(!is.null(lgrads)) preds <- preds + lgrads
  tp     <- sum(labels & (preds > 0))
  tn     <- sum((!labels) & (preds < 0))
  prf    <- (tp + tn)/length(labels)
  return(list(metric = "accuracy", value = prf))
}

#' @title Custom xgboost evaluation functions
#' @description
#' Evaluation functions for \code{feval} of \code{\link{CLS.XGBOOST-class}}: gini, accuracy, log loss and lift of the predicted log-odds.
#' @param preds Predicted log-odds.
#' @param dtrain \code{xgb.DMatrix} with labels.
#' @return \code{list(metric = , value = )}.
#' @rdname xgboost_eval_functions
#' @export
pmg_gini <- function(preds, dtrain){
  labels <- xgboost::getinfo(dtrain, "label")
  lgrads <- attr(dtrain, 'gradient')
  # base margin (gradient transformer output) is already included in preds; old-style gradient attribute is added if present:
  if(!is.null(lgrads)) preds <- preds + lgrads
  prf    <- correlation(preds, labels, 'gini')
  return(list(metric = "gini", value = prf))
}

#' @rdname xgboost_eval_functions
#' @export
pmg_logloss <- function(preds, dtrain){
  labels <- xgboost::getinfo(dtrain, "label")
  lgrads <- attr(dtrain, 'gradient')
  # base margin (gradient transformer output) is already included in preds; old-style gradient attribute is added if present:
  if(!is.null(lgrads)) preds <- preds + lgrads
  prf    <- correlation(preds, labels, 'log_loss')
  return(list(metric = "log_loss", value = prf))
}

#' @rdname xgboost_eval_functions
#' @export
pmg_lift <- function(preds, dtrain){
  labels <- xgboost::getinfo(dtrain, "label")
  lgrads <- attr(dtrain, 'gradient')
  # base margin (gradient transformer output) is already included in preds; old-style gradient attribute is added if present:
  if(!is.null(lgrads)) preds <- preds + lgrads
  prf    <- correlation(preds, labels, 'lift')
  return(list(metric = "lift", value = prf))
}

#' @title XGBoost classifier (R xgboost)
#' @name CLS.XGBOOST-class
#' @aliases CLS.XGBOOST
#' @description
#' Gradient boosted trees with \code{xgboost::xgb.train}. Any booster parameter (\code{max_depth}, \code{eta}, \code{subsample},
#' \code{colsample_bytree}, \code{scale_pos_weight}, ...) can be passed. Works with xgboost 1.x and 3.x.
#' Supports gradient transformers: their log-odds are set as the base margin of the training data.
#'
#' Inherits from \code{\link{CLASSIFIER-class}}.
#' @section Configuration:
#' Arguments specific to this class (see \code{\link{MODEL-class}} for arguments shared by all models):
#' \describe{
#'   \item{\code{nrounds}}{Number of boosting rounds. Default 100.}
#'   \item{\code{objective}}{Default \code{'binary:logistic'}.}
#'   \item{\code{nthread}}{Threads. Default 1.}
#'   \item{\code{early_stopping_rounds}}{Stop when the validation metric has not improved for this many rounds (uses \code{cv.set}).}
#'   \item{\code{show_progress}}{Print evaluation progress. Default FALSE.}
#'   \item{\code{print_every_n}}{Default 1.}
#'   \item{\code{eval_metric}}{Evaluation metric when progress or early stopping is on. Default \code{'auc'}.}
#'   \item{\code{obj}}{Custom objective function.}
#'   \item{\code{feval}}{Custom evaluation function, e.g. \code{\link{pmg_gini}}.}
#'   \item{\code{maximize}}{Whether \code{feval} is maximised.}
#'   \item{\code{xgb_model}}{Model to continue training from.}
#'   \item{\code{callbacks}}{List of xgboost callbacks.}
#'   \item{\code{save_period, save_name}}{Periodic saving during training.}
#' }
#' @examples
#' X = data.frame(a = rnorm(300), b = rnorm(300))
#' y = as.numeric(X$a - X$b + rnorm(300) > 0)
#' if(requireNamespace('xgboost', quietly = TRUE)){
#'   m = CLS.XGBOOST(nrounds = 20, max_depth = 3, eta = 0.2, verbose = 0)
#'   m$fit(X, y)
#'   head(m$predict(X))
#' }
#' @export CLS.XGBOOST
CLS.XGBOOST = setRefClass('CLS.XGBOOST', contains = 'CLASSIFIER', methods = list(
  initialize = function(...){
    callSuper(...)
    package          <<- 'xgboost'
    package_language <<- 'R'
    packages_required <<- c(packages_required, 'xgboost')
    
    description      <<- 'Extreme Gradient Boosting'
    if(is.empty(name)){name <<- 'XGB' %>% paste0(sample(10000:99999, 1))}
    assert(requireNamespace('xgboost', quietly = TRUE), "Package 'xgboost' needs to be installed!")
    # Default objective is 'binary:logistic'. Pass config 'objective' to change it (for example 'binary:logitraw'),
    # or a custom objective function as config 'obj'.

    reserved_words <<- c(reserved_words, 'nrounds', 'watchlist', 'obj', 'feval', 'verbose', 'print_every_n', 'early_stopping_rounds',
                       'maximize', 'save_period', 'save_name', 'xgb_model', 'callbacks', 'nthread', 'show_progress', 'python_address')
    
    # parameter 'nrounds' is equivalent to 'n_estimators' in CLS.SKLEARN.XGB
    config$nrounds       <<- verify(config$nrounds       , c('numeric', 'integer'), lengths = 1, domain = c(0,Inf), default = 100)
    config$nthread       <<- verify(config$nthread       , c('numeric', 'integer'), lengths = 1, domain = c(0,1024), default = 1)
    config$show_progress <<- verify(config$show_progress , 'logical',               lengths = 1, domain = c(T, F) , default = F)
    config$verbose       <<- verify(config$verbose       , c('numeric', 'integer', 'logical'), lengths = 1, domain = c(0,1)  , default = getOption('rml.verbose', 1)) %>% as.integer
    config$print_every_n <<- verify(config$print_every_n , c('numeric', 'integer'), lengths = 1, domain = c(0,Inf), default = 1) %>% as.integer
    config$save_name     <<- verify(config$save_name     , 'character',             lengths = 1, default = "xgboost.model")
    config$callbacks     <<- verify(config$callbacks     ,  'list', default = list())
  },

  model.fit = function(X, y){
    objects$features <<- objects$features %>% filter(fclass %in% c('numeric', 'integer'))
    X = X[objects$features$fname]
    if(ncol(X) == 0){stop('No numeric columns in the input dataset!')}
    if(inherits(X, 'WIDETABLE')){X = wt_as_matrix(X)}

    # Output of gradient transformers (log-odds) is passed to xgboost as base margin,
    # so the trees learn a correction on top of it with the standard logistic loss:
    grad = attr(y, 'gradient')
    dtrain = xgb_dmatrix(X, label = as.numeric(y), base_margin = grad)

    need_eval = config$show_progress | !is.null(config$early_stopping_rounds)
    dvalidation = list()
    if(need_eval){
      dvalidation = list(train = dtrain)
      # vp: Validation Pack
      for(vp in config$cv.set){
        nvs = length(dvalidation)
        grd = chif(length(gradient_transformers) > 0, y_gradient(X = vp$X), NULL)
        vy  = chif(is_multiclass(), classifier_encode(.self, vp$y), as.numeric(vp$y))
        dvalidation[[paste0("Validation_", nvs)]] <- xgb_dmatrix(vp$X[objects$features$fname], label = vy, base_margin = grd)
      }
    }

    params = config %>% list.remove(reserved_words)
    multi  = is_multiclass()
    if(is.null(config[['obj']]) & is.null(params[['objective']])){params$objective <- chif(multi, 'multi:softprob', 'binary:logistic')}
    if(!is.null(config[['obj']])){params$objective <- NULL}
    if(multi){
      # Multi-class: one tree per class and round, softmax over the K margins (classes coded 0, ..., K-1)
      params$num_class <- length(objects$classes)
      if(!is.null(params$objective) && params$objective == 'multi:softmax'){params$objective <- 'multi:softprob'}
    }
    # With a base margin, base_score must be neutral (probability 0.5 = margin 0, or margin 0 for every class) so that predictions without the margin are the trees' correction only:
    if(!is.null(grad) && is.null(params$base_score)){params$base_score <- chif(multi, 0, 0.5)}
    if(need_eval & is.null(config$feval) & is.null(params$eval_metric)){
      params$eval_metric <- chif(multi, 'mlogloss', 'auc')
    }
    if(!is.null(config$feval)){params$eval_metric <- NULL}
    params$nthread <- as.integer(config$nthread)

    objects$model <<- xgb_train(params = params, data = dtrain, nrounds = config$nrounds, evals = dvalidation,
      obj = config[['obj']], feval = config$feval, maximize = config$maximize, verbose = as.integer(config$show_progress & (config$verbose > 0)),
      print_every_n = config$print_every_n, early_stopping_rounds = config$early_stopping_rounds,
      save_period = config$save_period, save_name = config$save_name, xgb_model = config$xgb_model, callbacks = config$callbacks)

    imp = try(xgboost::xgb.importance(model = objects$model) %>% as.data.frame %>% select(fname = Feature, importance = Gain), silent = T)
    if(!inherits(imp, 'try-error')){
      if(!is.null(objects$features$importance)) objects$features$importance <<- NULL
      objects$features %>% dplyr::left_join(imp, by = 'fname') %>% na2zero ->> objects$features
    } else if(is.null(objects$features$importance)){
      objects$features$importance <<- 1.0/nrow(objects$features)
    }
  },

  # Returns probabilities of class 1 (or of each class, for multi-class targets) from the trees only
  # (gradient transformer output is added later in transform_yout)
  model.predict = function(X){
    X = X[objects$features$fname]
    if(inherits(X, 'WIDETABLE')){X = wt_as_matrix(X)}
    margin = stats::predict(objects$model, xgb_dmatrix(X), outputmargin = TRUE)
    if(is_multiclass()){
      K = length(objects$classes)
      # xgboost >= 2 returns an n x K matrix, older versions a vector with the K margins of each row next to each other
      if(is.null(dim(margin))){margin = matrix(margin, ncol = K, byrow = TRUE)}
      return(as.data.frame(softmax_rows(margin)))
    }
    margin %>% logit_inv %>% as.data.frame
  }
))

#' @title Elastic net logistic regression (glmnet)
#' @name CLS.GLMNET.ENET-class
#' @aliases CLS.GLMNET.ENET
#' @description
#' Penalised logistic regression from \code{glmnet::cv.glmnet}: binomial for binary targets, multinomial for multi-class targets.
#' The penalty \code{lambda} is chosen by cross-validation. Numeric features only.
#'
#' Supports gradient transformers for binary and multi-class targets: their output (log-odds, or one softmax margin per class)
#' enters as an offset, so the regression learns a correction on top of it.
#'
#' Inherits from \code{\link{CLASSIFIER-class}}.
#' @section Configuration:
#' Arguments specific to this class (see \code{\link{MODEL-class}} for arguments shared by all models). Other arguments of
#' \code{glmnet::glmnet} and \code{glmnet::cv.glmnet} (\code{nlambda}, \code{type.measure}, \code{type.multinomial}, ...) can be passed.
#' \describe{
#'   \item{\code{alpha}}{Elastic net mixing: 1 (default) lasso, 0 ridge.}
#'   \item{\code{lambda_rule}}{\code{'lambda.min'} (default) or \code{'lambda.1se'}.}
#'   \item{\code{nfolds}}{Folds of the cross-validation choosing lambda. Default 5.}
#' }
#' @examples
#' \dontrun{
#' m = CLS.GLMNET.ENET(name = 'enet', alpha = 0.5)
#' m$fit(iris[1:4], iris$Species)
#' head(m$predict(iris[1:4]))
#' }
#' @export CLS.GLMNET.ENET
CLS.GLMNET.ENET = setRefClass('CLS.GLMNET.ENET', contains = 'CLASSIFIER', methods = list(
  initialize = function(...){
    callSuper(...)
    description      <<- 'Elastic Net Logistic Regression'
    package          <<- 'glmnet'
    package_language <<- 'R'
    packages_required <<- c(packages_required, 'glmnet')
    config$alpha       <<- verify(config$alpha, 'numeric', lengths = 1, domain = c(0, 1), default = 1)
    config$lambda_rule <<- verify(config$lambda_rule, 'character', lengths = 1, domain = c('lambda.min', 'lambda.1se'), default = 'lambda.min')
    config$nfolds      <<- verify(config$nfolds, c('numeric', 'integer'), lengths = 1, domain = c(3, Inf), default = 5)
    reserved_words     <<- c(reserved_words, 'sfs.enabled', 'lambda_rule', 'family')
    if(is.empty(name)){name <<- 'ENETCLS' %>% paste0(sample(10000:99999, 1))}
  },

  model.fit = function(X, y){
    assert(requireNamespace('glmnet', quietly = TRUE), "Package 'glmnet' not found!")
    objects$features <<- objects$features %>% filter(fclass %in% c('numeric', 'integer'))
    X = X[objects$features$fname] %>% na2zero
    assert(ncol(X) > 0, 'No numeric columns in the input dataset!')
    M = as.matrix(X)
    # glmnet needs at least two columns: a constant column is added, which gets no coefficient
    if(ncol(M) < 2){M = cbind(M, .rml_const = 0)}
    multi = is_multiclass()
    args = config %>% list.remove(reserved_words)
    args = args[names(args) %^% c(names(formals(glmnet::glmnet)), names(formals(glmnet::cv.glmnet)))]
    args$x = M
    args$y = factor(as.numeric(y), levels = sequence(max(2, length(objects$classes))) - 1)
    args$family = chif(multi, 'multinomial', 'binomial')
    grad = attr(y, 'gradient')
    if(!is.null(grad)){args$offset = chif(multi, as.matrix(grad) %>% {colnames(.) <- NULL; .}, as.numeric(grad))}
    objects$model <<- do.call(glmnet::cv.glmnet, args)
    cf = stats::coef(objects$model, s = config$lambda_rule)
    if(!inherits(cf, 'list')){cf = list(cf)}
    # importance: mean absolute coefficient over classes, times the feature's standard deviation
    acf = vapply(cf, function(b) abs(as.numeric(b[objects$features$fname, 1])), numeric(nrow(objects$features))) %>% as.matrix
    imp = rowMeans(acf)*vapply(as.list(X), stats::sd, numeric(1))
    objects$features$importance <<- unname(imp) %>% na2zero
  },

  # Probability of class 1 (or of each class) from the regression alone; gradient transformer output is added later in transform_yout
  model.predict = function(X){
    M = as.matrix(X[objects$features$fname] %>% na2zero)
    if(ncol(M) < 2){M = cbind(M, .rml_const = 0)}
    args = list(object = objects$model, newx = M, s = config$lambda_rule, type = 'response')
    if(length(gradient_transformers) > 0){
      args$newoffset = chif(is_multiclass(), matrix(0, nrow(M), length(objects$classes)), rep(0, nrow(M)))
    }
    p = do.call(stats::predict, args)
    if(is_multiclass()){return(as.data.frame(matrix(p[, , 1], nrow = nrow(M))))}
    as.data.frame(unname(p[, 1]))
  }
))

#' @title Random forest classifier (ranger)
#' @name CLS.RANGER.RF-class
#' @aliases CLS.RANGER.RF
#' @description
#' Probability forest from \code{ranger::ranger(probability = TRUE)}, for binary and multi-class targets. Numeric features only.
#' Other arguments of \code{ranger::ranger} (\code{mtry}, \code{min.node.size}, \code{max.depth}, ...) can be passed.
#'
#' Inherits from \code{\link{CLASSIFIER-class}}.
#' @section Configuration:
#' Arguments specific to this class (see \code{\link{MODEL-class}} for arguments shared by all models):
#' \describe{
#'   \item{\code{num.trees}}{Number of trees. Default 300.}
#'   \item{\code{num.threads}}{Threads. Default 1.}
#' }
#' @examples
#' \dontrun{
#' m = CLS.RANGER.RF(name = 'rf', num.trees = 200)
#' m$fit(iris[1:4], iris$Species)
#' head(m$predict(iris[1:4]))
#' }
#' @export CLS.RANGER.RF
CLS.RANGER.RF = setRefClass('CLS.RANGER.RF', contains = 'CLASSIFIER', methods = list(
  initialize = function(...){
    callSuper(...)
    description      <<- 'Random Forest'
    package          <<- 'ranger'
    package_language <<- 'R'
    packages_required <<- c(packages_required, 'ranger')
    config$num.trees   <<- verify(config$num.trees, c('numeric', 'integer'), lengths = 1, domain = c(1, Inf), default = 300)
    config$num.threads <<- verify(config$num.threads, c('numeric', 'integer'), lengths = 1, domain = c(1, Inf), default = 1)
    reserved_words     <<- c(reserved_words, 'sfs.enabled')
    if(is.empty(name)){name <<- 'RFCLS' %>% paste0(sample(10000:99999, 1))}
  },

  model.fit = function(X, y){
    assert(requireNamespace('ranger', quietly = TRUE), "Package 'ranger' not found!")
    objects$features <<- objects$features %>% filter(fclass %in% c('numeric', 'integer'))
    X = X[objects$features$fname] %>% na2zero
    assert(ncol(X) > 0, 'No numeric columns in the input dataset!')
    args = config %>% list.remove(reserved_words)
    args = args[names(args) %^% names(formals(ranger::ranger))]
    if(is.null(args$importance)){args$importance = 'impurity'}
    args$x = X
    args$y = factor(as.numeric(y), levels = sequence(max(2, length(objects$classes))) - 1)
    args$probability = TRUE
    if(is.null(args$seed)){args$seed = sample.int(.Machine$integer.max, 1)}
    objects$model <<- do.call(ranger::ranger, args)
    imp = try(ranger::importance(objects$model), silent = T)
    if(!inherits(imp, 'try-error')){
      objects$features$importance <<- unname(imp[objects$features$fname]) %>% na2zero
    }
  },

  # probability of class 1, or of each class for multi-class targets
  model.predict = function(X){
    p = stats::predict(objects$model, data = X[objects$features$fname] %>% na2zero, num.threads = config$num.threads)$predictions
    p = as.matrix(p)
    if(is_multiclass()){
      # columns follow the coded levels 0, ..., K-1
      return(as.data.frame(p[, as.character(sequence(length(objects$classes)) - 1), drop = F]))
    }
    data.frame(prob = p[, '1'])
  }
))
