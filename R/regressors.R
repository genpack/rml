# Header
# Filename:     regressors.R
# Version History:
# Version   Date                 Action
# ----------------------------------
# 1.0.0     16 September 2020    Initial Issue.
# 1.0.1     26 August 2024       maler_words renamed to reserved_words

#' @title Abstract base class of regressors
#' @name REGRESSOR-class
#' @aliases REGRESSOR
#' @description
#' Regressors predict a numeric target. Every regressor supports gradient transformers: it is trained on
#' the residual \code{y - g}, where g is the aggregated gradient transformer output, and g is added back
#' at prediction. Inherit from this class to write your own regressor.
#' @section Configuration:
#' Arguments specific to this class (see \code{\link{MODEL-class}} for arguments shared by all models):
#' \describe{
#'   \item{\code{metrics}}{Default metrics of \code{performance()}, default \code{'mae'}.}
#'   \item{\code{sig_level}}{Significance level used by some subclasses. Default 0.05.}
#'   \item{\code{sfs.enabled}}{Stepwise feature selection where supported. Default FALSE.}
#' }
#' @section Plotters:
#' Every regressor inherits these methods. Charts are interactive plotly widgets when plotly is installed, otherwise
#' base graphics (argument \code{plotter}, see \code{\link{rml_charts}}):
#' \describe{
#'   \item{\code{plot.actual_vs_predicted(X, y)}}{Scatter of actual against predicted values with the diagonal.}
#'   \item{\code{plot.residuals(X, y, against = NULL)}}{Residuals against the prediction, or against column \code{against} of \code{X}, with a trend line.}
#'   \item{\code{plot.residual_distribution(X, y, kind = 'histogram')}}{Histogram or density of the residuals, with the normal curve.}
#'   \item{\code{plot.variance_explained(X, y, kind = 'pie')}}{Share of the variance of \code{y} explained by each boosting stage (base models, then this model) and the share left unexplained, as a ring (\code{'pie'}) or a 100\% bar.}
#'   \item{\code{plot.stages(X, y, metric)}}{Score after each boosting stage.}
#'   \item{\code{plot.learning_curve(X, y, metric, X_train, y_train)}}{Score against the number of trees (\code{REG.XGBOOST}, \code{REG.RANGER.RF}).}
#' }
#' Helpers behind them: \code{prediction_frame(X, y)} (actual, predicted, residual), \code{info.stages(X)} (predictions
#' after each stage) and \code{info.variance_explained(X, y)}.
#' @seealso \code{\link{MODEL-class}}, \code{\link{plot_metrics}}
#' @examples
#' X = data.frame(a = rnorm(200), b = runif(200))
#' y = 2*X$a + sin(4*X$b) + rnorm(200, sd = 0.1)
#' m = REG.STATS.LNR(name = 'lm')
#' m$fit(X, y)
#' m$performance(X, y, metrics = c('mae', 'rmse'))
#' m$plot.residuals(X, y, plotter = 'base')
#' @export REGRESSOR
REGRESSOR = setRefClass('REGRESSOR', contains = "MODEL",
 methods = list(
   initialize = function(...){
     callSuper(...)
     type               <<- 'Abstract Regressor'
     config$sig_level   <<- config$sig_level   %>% verify('numeric', domain = c(0,1), default = 0.05)
     config$sfs.enabled <<- config$sfs.enabled %>% verify('logical', domain = c(F,T), default = F)
     if(is.null(config$metrics)){config$metrics <<- 'mae'}
   },
   
   performance = function(X, y, metrics = config$metrics, ...){
     yp = predict(X) %>% {.[[ncol(.)]]}
     # we transform y only if yin has a transformer function and yout has not. This means the y in training set has been transformed
     # so the input y needs to have the same transformation to be comparable to the original label.
     # if yout has transformer function as well, then yp is already transformed and should be compared to y directly not to the transformed y
     if(!is.null(config$yin_transformer_function) & is.null(config$yout_transformer_function)){
       y = apply_y_function(config$yin_transformer_function, y, config$yin_transformer_arguments)
     }
     correlation(yp, y, metrics = metrics, ...)
   },
   
   transform_yin = function(X, y){
     y = callSuper(X, y)
     # Apply gradient transformers directly by subtracting from y in regression
     if(!is.null(attr(y, 'gradient'))){
       y = y - attr(y, 'gradient')
     }
     return(y)
   },

   # y on the scale of the predictions: transformed by yin_transformer_function when there is no yout_transformer_function
   comparable_y = function(y){
     if(!is.null(config$yin_transformer_function) & is.null(config$yout_transformer_function)){
       y = apply_y_function(config$yin_transformer_function, y, config$yin_transformer_arguments)
     }
     as.numeric(y)
   },

   # data.frame of actual values, predictions and residuals (actual - predicted) of the rows of X
   prediction_frame = function(X, y){
     yp = predict(X) %>% {.[[ncol(.)]]} %>% as.numeric
     y  = comparable_y(y)
     data.frame(actual = y, predicted = yp, residual = y - yp)
   },

   # Predictions after each boosting stage: the base models (gradient transformers, followed recursively while there is
   # a single base model) and then this model. A named list of numeric vectors, first stage first.
   info.stages = function(X){
     stages = list()
     ngt = length(gradient_transformers)
     if(ngt > 0){
       if(ngt == 1 && inherits(gradient_transformers[[1]], 'REGRESSOR')){
         stages = gradient_transformers[[1]]$info.stages(X)
       } else {
         labels = vapply(gradient_transformers, function(g) if(inherits(g, 'MODEL')) g$name else as.character(g), character(1))
         label  = if(ngt == 1) labels else sprintf('combined(%s)', paste(labels, collapse = ', '))
         stages[[label]] <- y_gradient(X)
       }
       if(!is.null(config$yout_transformer_function)){
         stages = lapply(stages, function(v) apply_y_function(config$yout_transformer_function, v, config$yout_transformer_arguments))
       }
     }
     stages[[name]] <- predict(X) %>% {.[[ncol(.)]]} %>% as.numeric
     return(stages)
   },

   # Share of the variance of y explained by each boosting stage (increase in R-squared) and the share left unexplained
   info.variance_explained = function(X, y){
     y  = comparable_y(y)
     st = info.stages(X)
     r2 = vapply(st, function(v) r_squared(v, y), numeric(1))
     data.frame(stage = c(names(st), 'unexplained'), share = c(diff(c(0, r2)), 1 - r2[length(r2)]), r_squared = c(r2, NA),
                stringsAsFactors = FALSE, row.names = NULL)
   },

   plot.actual_vs_predicted = function(X, y, title = NULL, plotter = NULL){
     d   = prediction_frame(X, y)
     rng = range(c(d$actual, d$predicted), na.rm = TRUE)
     r2  = r_squared(d$predicted, d$actual)
     if(is.null(title)){title = sprintf('%s: actual vs predicted (R-squared %.3f)', name, r2)}
     chart_scatter(d$predicted, d$actual, title = title, xlab = 'predicted', ylab = 'actual', plotter = plotter,
                   lines = list(list(x = rng, y = rng, name = 'actual = predicted', color = '#c44e52', dash = 'dash')))
   },

   plot.residuals = function(X, y, against = NULL, title = NULL, plotter = NULL){
     d = prediction_frame(X, y)
     if(is.null(against)){
       xv = d$predicted; xlab = 'predicted'
     } else {
       assert(against %in% wt_colnames(X), sprintf("Column '%s' not found in X!", against))
       xv = as.numeric(X[[against]]); xlab = against
     }
     trend = stats::lowess(xv, d$residual, f = 0.3)
     if(is.null(title)){title = sprintf('%s: residuals against %s (MAE %.3f)', name, xlab, mean(abs(d$residual)))}
     chart_scatter(xv, d$residual, title = title, xlab = xlab, ylab = 'residual (actual - predicted)', plotter = plotter,
                   lines = list(list(x = range(xv), y = c(0, 0), name = 'zero', color = '#888888', dash = 'dash'),
                                list(x = trend$x, y = trend$y, name = 'trend', color = '#c44e52')))
   },

   plot.residual_distribution = function(X, y, kind = c('histogram', 'density'), title = NULL, plotter = NULL){
     kind = match.arg(kind)
     d = prediction_frame(X, y)
     if(is.null(title)){title = sprintf('%s: residuals (mean %.3f, sd %.3f)', name, mean(d$residual), stats::sd(d$residual))}
     chart_distribution(list(residual = d$residual), type = kind, normal = TRUE, title = title,
                        xlab = 'residual (actual - predicted)', plotter = plotter)
   },

   plot.variance_explained = function(X, y, kind = c('pie', 'bar'), title = NULL, plotter = NULL){
     kind = match.arg(kind)
     ve = info.variance_explained(X, y)
     if(any(ve$share < 0)){
       message('Stages that made the fit worse are shown with a share of 0: ', paste(ve$stage[ve$share < 0], collapse = ', '))
     }
     if(is.null(title)){title = sprintf('%s: share of the variance of y explained', name)}
     n = nrow(ve)
     colors = c(rml_palette(n - 1), '#d9d9d9')
     if(kind == 'pie'){
       return(chart_pie(setNames(pmax(ve$share, 0), ve$stage), title = title, colors = colors, plotter = plotter))
     }
     chart_bar(data.frame(category = name, group = ve$stage, value = pmax(ve$share, 0)), type = 'percent', title = title,
               colors = colors, xlab = '% of the variance of y', plotter = plotter)
   },

   # Score after each boosting stage, one bar per stage
   plot.stages = function(X, y, metric = config$metrics[1], title = NULL, plotter = NULL){
     y  = comparable_y(y)
     st = info.stages(X)
     v  = vapply(st, function(p) as.numeric(correlation(p, y, metrics = metric)), numeric(1))
     if(is.null(title)){title = sprintf('%s after each boosting stage', metric)}
     chart_bar(data.frame(category = sprintf('%s. %s', seq_along(v), names(st)), value = v), title = title,
               xlab = metric, colors = rml_palette(1), plotter = plotter)
   },

   # Raw model output (before gradient transformers are added) after each of the given iterations: a matrix with one
   # column per iteration. Implemented by iterative regressors (REG.XGBOOST, REG.RANGER.RF).
   model.predict_iterations = function(X, iterations){
     stop(sprintf('Class %s is not iterative: plot.learning_curve() is not available.', class(.self)[1]))
   },

   # Number of iterations (trees) of a fitted iterative model
   info.iterations = function(){
     stop(sprintf('Class %s is not iterative.', class(.self)[1]))
   },

   # Metric against the number of iterations, on the rows of X (and optionally on the training rows)
   plot.learning_curve = function(X, y, metric = config$metrics[1], X_train = NULL, y_train = NULL, n_points = 50,
                                  title = NULL, plotter = NULL){
     its  = unique(round(exp(seq(0, log(info.iterations()), length.out = n_points))))
     sets = list(test = list(X = X, y = y))
     if(!is.null(X_train)){sets = list(train = list(X = X_train, y = y_train), test = list(X = X, y = y))}
     curves = NULL
     for(sn in names(sets)){
       Xs = sets[[sn]]$X; ys = comparable_y(sets[[sn]]$y)
       XF = transform_x(Xs)[objects$features$fname]
       P  = model.predict_iterations(XF, its) %>% as.data.frame
       P  = transform_yout(Xs, P)
       v  = vapply(P, function(p) as.numeric(correlation(p, ys, metrics = metric)), numeric(1))
       curves = rbind(curves, data.frame(x = its, y = v, group = sn))
     }
     if(is.null(title)){title = sprintf('%s: %s against the number of %s', name, metric, ifelse(inherits(.self, 'REG.XGBOOST'), 'boosting rounds', 'trees'))}
     chart_lines(curves, title = title, xlab = ifelse(inherits(.self, 'REG.XGBOOST'), 'boosting rounds', 'trees'), ylab = metric,
                 colors = rml_palette(2)[seq_along(sets) + 2 - length(sets)], plotter = plotter)
   }

 )
)


# A simple linear regression model. Features with linear dependency to others, will be removed to avoid singularity.
# feature importances are based on p-values of coefficients.
#' @title Linear regression (stats::lm)
#' @name REG.STATS.LNR-class
#' @aliases REG.STATS.LNR
#' @description
#' Ordinary least squares with \code{lm} on numeric features. Collinear features are removed until no coefficient is undefined.
#' Feature importance is derived from coefficient p-values.
#'
#' Inherits from \code{\link{REGRESSOR-class}}.
#' @section Configuration:
#' Arguments specific to this class (see \code{\link{MODEL-class}} for arguments shared by all models):
#' \describe{
#'   \item{\code{sfs.enabled}}{Run stepwise feature selection before fitting. Default FALSE.}
#' }
#' @examples
#' X = data.frame(a = rnorm(300), b = runif(300))
#' y = 2*X$a + sin(4*X$b) + rnorm(300, sd = 0.1)
#' m = REG.STATS.LNR()
#' m$fit(X, y)
#' head(m$predict(X))
#' @export REG.STATS.LNR
REG.STATS.LNR = setRefClass('REG.STATS.LNR', contains = "REGRESSOR",
   methods = list(
     initialize = function(...){
       callSuper(...)
       config$sig_level <<- config$sig_level %>% verify('numeric', domain = c(0,1), default = '0.1')
       type             <<- 'Regressor'
       description      <<- 'Linear Regression'
       package          <<- 'stats'
       package_language <<- 'R'
       
       if(is.empty(name)){name <<- 'LNR' %>% paste0(sample(1000:9999, 1))}
     },

     model.fit = function(X, y){
       objects$features <<- objects$features %>% filter(fclass %in% c('numeric', 'integer'))
       X = X[objects$features$fname] %>% na2zero

       if(ncol(X) == 0){fit.distribution(X, y); return(NULL)}
       if(config$sfs.enabled){
         D   = cbind(X, Y = y) %>% as.matrix
         res = evaluate(D)
         objects$features <<- objects$features %>% filter(fname %in% res$sig.feature.names)
       }
       # forml = as.formula('y ~ ' %>% paste(paste(colnames(X), collapse = ' + ')))
       objects$model <<- stats::lm(y ~ ., data = cbind(X, y))
       singulars = is.na(objects$model$coefficients) %>% which %>% names
       while(length(singulars) > 0){
         objects$features <<- objects$features %>% filter(!(fname %in% singulars))
         model.fit(X, y)
         singulars = is.na(objects$model$coefficients) %>% which %>% names
       }
       gw = get.features.weight()
       objects$features$importance <<- gw[objects$features$fname]
     },

     get.features.weight = function(){
       objects$model.summary <<- summary(objects$model)
       pv   = objects$model.summary$coefficients[-1, 'Pr(>|t|)'] %>% na2zero
       # Usually NA p-values appear when there is a perfect fit (100% R-squared), so each feature shall be considerd as important!?
       keep = (pv < 0.1)
       weights = pv
       weights[!keep] <- 0
       weights[keep]  <- 1.0 - weights[keep]/0.1
       return(weights)
     },

     model.predict = function(X){
       if(inherits(X, 'WIDETABLE')){X = wt_as_data_frame(X)}
       objects$model %>% stats::predict(X %>% na2zero) %>% as.data.frame
     },

     get.performance.fit = function(){
       if(is.null(objects$model.summary)){objects$model.summary <<- summary(objects$model)}
       return(objects$model.summary$adj.r.squared)
     },

     # lazy
     get.parameters = function(){},

     # lazy
     get.predictor = function(){
       function(inputs, params){
         params$model$predict(inputs %>% as.data.frame)
       }
     },

     get.predictor.gradient = function(){
       function(inputs, params, wrt){
         params$coefficient[wrt]
       }
     },

     get.expert.predictor = function(X, y){
       # select random subset from the big dataset
       expert = new('FUNCTION', name = name %>% paste('predictor', sep = '.'), inputs = get.features.name() %>% {names(.) <- .;.})
       # congrats: baby is now born! Now its time for the kid to be trained in a school:

       # train the expert and find input weights and performances:
       fit(X, y)
       expert$params          = get.parameters()
       expert$objects$weights = get.features.weight()
       expert$objects$parents = get.features.name()
       expert$objects$performance.fit = get.performance.fit(X, y)
       expert$objects$performance.cv  = get.performance.cv(X, y)

       expert$rule.output   =
         function(inputs, params){
           params$model$predict(inputs %>% as.data.frame)
         }

       expert$rule.gradient =
         function(inputs, params, wrt){
           params$coefficient[wrt]
         }
       return(expert)
     }
   )
)


#' @title XGBoost regressor (R xgboost)
#' @name REG.XGBOOST-class
#' @aliases REG.XGBOOST
#' @description
#' Gradient boosted regression trees with \code{xgboost::xgb.train}. Booster parameters (\code{max_depth}, \code{eta},
#' \code{objective}, ...) can be passed. Missing values are replaced by 0.
#'
#' Inherits from \code{\link{REGRESSOR-class}}.
#' @section Configuration:
#' Arguments specific to this class (see \code{\link{MODEL-class}} for arguments shared by all models):
#' \describe{
#'   \item{\code{nrounds}}{Number of boosting rounds. Default 100.}
#' }
#' @examples
#' X = data.frame(a = rnorm(300), b = runif(300))
#' y = 2*X$a + sin(4*X$b) + rnorm(300, sd = 0.1)
#' if(requireNamespace('xgboost', quietly = TRUE)){
#'   m = REG.XGBOOST(nrounds = 30, max_depth = 3)
#'   m$fit(X, y)
#'   head(m$predict(X))
#' }
#' @export REG.XGBOOST
REG.XGBOOST = setRefClass('REG.XGBOOST', contains = "REGRESSOR",
                     methods = list(
                       initialize = function(...){
                         callSuper(...)
                         packages_required <<- c(packages_required, 'xgboost')
                         type             <<- 'Regressor'
                         description      <<- 'XGBoost Regression'
                         package          <<- 'xgboost'
                         package_language <<- 'R'
                         
                         
                         if(is.empty(name)){name <<- 'XGBREG' %>% paste0(sample(1000:9999, 1))}
                         if(is.null(config$nrounds)){config$nrounds <<- 100}
                         
                         # nrounds is passed as a separate argument not within argument params:
                         reserved_words <<- c(reserved_words, 'nrounds', 'sig_level', 'sfs.enabled')
                       },
                       
                       model.fit = function(X, y){
                         objects$features <<- objects$features %>% filter(fclass %in% c('numeric', 'integer'))
                         X = X[objects$features$fname] %>% na2zero
                         
                         if(ncol(X) == 0){fit.distribution(X, y); return(NULL)}
                         if(config$sfs.enabled){
                           # Not supported yet
                         }

                         params = config %>% list.remove(reserved_words)
                         objects$model <<- xgb_train(params = params, data = xgb_dmatrix(X, label = as.numeric(y)), nrounds = config$nrounds, verbose = 0)
                         
                         imp = try(xgboost::xgb.importance(model = objects$model) %>% as.data.frame %>% select(fname = Feature, importance = Gain), silent = T)
                         if(!inherits(imp, 'try-error')){
                           if(!is.null(objects$features$importance)) objects$features$importance <<- NULL
                           objects$features %>% dplyr::left_join(imp, by = 'fname') %>% na2zero ->> objects$features
                         } else if(is.null(objects$features$importance)){
                           objects$features$importance <<- 1.0/nrow(objects$features)
                         }
                       },

                       model.predict = function(X){
                         X = X[objects$features$fname] %>% na2zero
                         stats::predict(objects$model, xgb_dmatrix(X)) %>% as.data.frame
                       },

                       info.iterations = function(){
                         n = try(xgboost::xgb.get.num.boosted.rounds(objects$model), silent = TRUE)
                         if(inherits(n, 'try-error')){n = objects$model$niter}
                         as.integer(n)
                       },

                       model.predict_iterations = function(X, iterations){
                         D = xgb_dmatrix(X[objects$features$fname] %>% na2zero)
                         sapply(iterations, function(k) stats::predict(objects$model, D, iterationrange = c(1, k + 1)))
                       }
                       
                     )
)


#' @title XGBoost regressor (Python xgboost)
#' @name REG.SKLEARN.XGB-class
#' @aliases REG.SKLEARN.XGB
#' @description
#' Wraps \code{xgboost.XGBRegressor} through reticulate.
#' Requires Python with the module named below, reachable through reticulate. Set \code{python_address} to choose the Python executable; see \code{\link{python_setup}} and \code{vignette("rml-troubleshooting")} if the module is not found.
#'
#' Inherits from \code{\link{REGRESSOR-class}}.
#' @examples
#' \dontrun{
#' X = data.frame(a = rnorm(300), b = runif(300))
#' y = 2*X$a + sin(4*X$b) + rnorm(300, sd = 0.1)
#' m = REG.SKLEARN.XGB(n_estimators = 50L)
#' m$fit(X, y)
#' head(m$predict(X))
#' }
#' @export REG.SKLEARN.XGB
REG.SKLEARN.XGB = setRefClass('REG.SKLEARN.XGB', contains = "REGRESSOR",
                             methods = list(
                               initialize = function(...){
                                 callSuper(...)
                                 type               <<- 'Extreme Gradient Boosting for Regression'
                                 if(is.empty(name)){name <<- 'SKXGBREG' %>% paste0(sample(1000:9999, 1))}
                                 module_xgb = reticulate::import('xgboost')
                                 objects$model     <<- do.call(module_xgb$XGBRegressor, python_args(config, reserved_words))
                               },
                               
                               model.fit = function(X, y){
                                 objects$features <<- objects$features %>% filter(fclass %in% c('numeric', 'integer'))
                                 X = X[objects$features$fname]
                                 
                                 objects$model$fit(X %>% data.matrix, y)
                                 imp = try(objects$model$feature_importances_ %>% as.numeric, silent = T)
                                 if(inherits(imp, 'numeric')) objects$features$importance <<- imp
                               },

                               model.predict = function(X){
                                 objects$model$predict(X %>% data.matrix) %>% as.data.frame
                               }
                               
                             )
)
# REG.TAYLOR = setRefClass('REG.TAYLOR', contains = 'MODEL', methods = list(
#   initialize = function(...){
#     callSuper(...)
#     type               <<- 'Taylor Booster'
#     config$model_class <<- 'REG.LM'
#   },
#   
#   model.fit = function(X, y){
#     objects$features <<- objects$features %>% filter(fclass %in% c('numeric', 'integer'))
#     X = X[objects$features$fname]
#     
#     mdl <- new(config$model_class, config = config$model_config, rfe.enabled = T, sfs.enabled = T)
#     mdl$fit(X, y)
#     Xp = X[mdl$objects$features$fname]
#     for(col in mdl$objects$features$fname){
#       Xi = X %>% as.matrix %>% apply(2, function(v) X[,col]*v) %>% {colnames(.) <- colnames(.) %>% paste('X', col, sep = '_')}
#       Xi = cbind(Xp, Xi)
#       mdl <- new(config$model_class, config = config$model_config, rfe.enabled = T, sfs.enabled = T)
#       mdl$fit(Xi, y)
#       Xp = Xi[mdl$objects$features$fname]
#     }
#     object
#   }
# ))


#' @title Decision tree regressor (rpart)
#' @name REG.RPART.DT-class
#' @aliases REG.RPART.DT
#' @description
#' Wraps \code{rpart::rpart} with \code{method = 'anova'} (a CART regression tree): every row gets the mean target of its leaf.
#' Numeric features only. Feature importance is \code{variable.importance} of the tree.
#'
#' Inherits from \code{\link{REGRESSOR-class}}.
#' @section Configuration:
#' \describe{
#'   \item{\code{max_depth}}{Maximum depth of the tree. Default 6.}
#'   \item{\code{min_leaf}}{Minimum number of rows in a leaf. Default 20.}
#'   \item{\code{cp}}{Complexity parameter: a split must improve the R-squared by this much. Default 0.001.}
#' }
#' Other parameters of \code{rpart::rpart.control} can be given by name.
#' @examples
#' X = data.frame(a = rnorm(300), b = runif(300))
#' y = 2*X$a + sin(4*X$b) + rnorm(300, sd = 0.1)
#' if(requireNamespace('rpart', quietly = TRUE)){
#'   m = REG.RPART.DT(max_depth = 4)
#'   m$fit(X, y)
#'   head(m$predict(X))
#' }
#' @export REG.RPART.DT
REG.RPART.DT = setRefClass('REG.RPART.DT', contains = 'REGRESSOR', methods = list(
  initialize = function(...){
    callSuper(...)
    type             <<- 'Regressor'
    description      <<- 'Decision Tree Regression'
    package          <<- 'rpart'
    package_language <<- 'R'
    packages_required <<- c(packages_required, 'rpart')
    config$max_depth <<- verify(config$max_depth, c('numeric', 'integer'), lengths = 1, default = 6)
    config$min_leaf  <<- verify(config$min_leaf, c('numeric', 'integer'), lengths = 1, default = 20)
    config$cp        <<- verify(config$cp, c('numeric', 'integer'), lengths = 1, default = 0.001)
    if(is.empty(name)){name <<- 'RPRTREG' %>% paste0(sample(10000:99999, 1))}
  },

  model.fit = function(X, y){
    assert(requireNamespace('rpart', quietly = TRUE), "Package 'rpart' not found!")
    objects$features <<- objects$features %>% filter(fclass %in% c('numeric', 'integer'))
    X = X[objects$features$fname] %>% na2zero
    if(ncol(X) == 0){fit.distribution(X, y); return(NULL)}
    ctrl_args = config[names(config) %^% setdiff(names(formals(rpart::rpart.control)), '...')]
    ctrl_args$maxdepth  = config$max_depth
    ctrl_args$minbucket = config$min_leaf
    ctrl_args$cp        = config$cp
    ctrl = do.call(rpart::rpart.control, ctrl_args)
    objects$model <<- rpart::rpart(.y ~ ., data = cbind(X, .y = as.numeric(y)), method = 'anova', control = ctrl)
    imp = objects$model$variable.importance
    objects$features$importance <<- imp[objects$features$fname] %>% na2zero %>% unname
  },

  model.predict = function(X){
    if(is.null(objects$model$frame)){return(predict.distribution(X))}
    stats::predict(objects$model, X[objects$features$fname] %>% na2zero) %>% unname %>% as.data.frame
  }
))


#' @title Support vector regression (e1071)
#' @name REG.E1071.SVM-class
#' @aliases REG.E1071.SVM
#' @description
#' Wraps \code{e1071::svm} with \code{type = 'eps-regression'}. Numeric features only. Features are scaled by
#' \code{svm} itself (argument \code{scale}, default TRUE).
#'
#' Inherits from \code{\link{REGRESSOR-class}}.
#' @section Configuration:
#' Any argument of \code{e1071::svm}, for example:
#' \describe{
#'   \item{\code{kernel}}{\code{'radial'} (default), \code{'linear'}, \code{'polynomial'} or \code{'sigmoid'}.}
#'   \item{\code{cost}}{Cost of constraint violation. Default 1.}
#'   \item{\code{epsilon}}{Width of the insensitive tube. Default 0.1.}
#'   \item{\code{gamma}}{Kernel coefficient. Default 1/(number of features).}
#' }
#' Training time grows faster than linearly with the number of rows.
#' @examples
#' X = data.frame(a = rnorm(300), b = runif(300))
#' y = 2*X$a + sin(4*X$b) + rnorm(300, sd = 0.1)
#' if(requireNamespace('e1071', quietly = TRUE)){
#'   m = REG.E1071.SVM(cost = 4)
#'   m$fit(X, y)
#'   head(m$predict(X))
#' }
#' @export REG.E1071.SVM
REG.E1071.SVM = setRefClass('REG.E1071.SVM', contains = 'REGRESSOR', methods = list(
  initialize = function(...){
    callSuper(...)
    type             <<- 'Regressor'
    description      <<- 'Support Vector Regression'
    package          <<- 'e1071'
    package_language <<- 'R'
    packages_required <<- c(packages_required, 'e1071')
    reserved_words   <<- c(reserved_words, 'sig_level', 'sfs.enabled', 'type')
    if(is.empty(name)){name <<- 'SVMREG' %>% paste0(sample(10000:99999, 1))}
  },

  model.fit = function(X, y){
    assert(requireNamespace('e1071', quietly = TRUE), "Package 'e1071' not found!")
    objects$features <<- objects$features %>% filter(fclass %in% c('numeric', 'integer'))
    X = X[objects$features$fname] %>% na2zero
    if(ncol(X) == 0){fit.distribution(X, y); return(NULL)}
    args = config %>% list.remove(reserved_words)
    args = args[names(args) %^% names(formals(e1071:::svm.default))]
    args$x = as.matrix(X); args$y = as.numeric(y); args$type = 'eps-regression'
    objects$model <<- do.call(e1071::svm, args)
    objects$features$importance <<- 1.0/nrow(objects$features)
  },

  model.predict = function(X){
    if(!inherits(objects$model, 'svm')){return(predict.distribution(X))}
    stats::predict(objects$model, X[objects$features$fname] %>% na2zero %>% as.matrix) %>% unname %>% as.data.frame
  }
))


#' @title Elastic net regression (glmnet)
#' @name REG.GLMNET.ENET-class
#' @aliases REG.GLMNET.ENET
#' @description
#' Penalised linear regression with \code{glmnet::cv.glmnet}: lasso (\code{alpha = 1}, default), ridge (\code{alpha = 0})
#' or a mix. The penalty is chosen by cross-validation. Numeric features only. Feature importance is the absolute
#' coefficient of the standardised feature.
#'
#' Inherits from \code{\link{REGRESSOR-class}}.
#' @section Configuration:
#' \describe{
#'   \item{\code{alpha}}{Mix of lasso (1) and ridge (0). Default 1.}
#'   \item{\code{lambda_rule}}{\code{'lambda.min'} (default, the best cross-validated penalty) or \code{'lambda.1se'} (the largest penalty within one standard error of it).}
#'   \item{\code{nfolds}}{Number of cross-validation folds. Default 5.}
#' }
#' Other arguments of \code{glmnet::glmnet} can be given by name.
#' @examples
#' X = data.frame(a = rnorm(300), b = runif(300), c = rnorm(300))
#' y = 2*X$a + sin(4*X$b) + rnorm(300, sd = 0.1)
#' if(requireNamespace('glmnet', quietly = TRUE)){
#'   m = REG.GLMNET.ENET(alpha = 0.5)
#'   m$fit(X, y)
#'   head(m$predict(X))
#' }
#' @export REG.GLMNET.ENET
REG.GLMNET.ENET = setRefClass('REG.GLMNET.ENET', contains = 'REGRESSOR', methods = list(
  initialize = function(...){
    callSuper(...)
    type             <<- 'Regressor'
    description      <<- 'Elastic Net Regression'
    package          <<- 'glmnet'
    package_language <<- 'R'
    packages_required <<- c(packages_required, 'glmnet')
    config$alpha       <<- verify(config$alpha, 'numeric', lengths = 1, domain = c(0, 1), default = 1)
    config$lambda_rule <<- verify(config$lambda_rule, 'character', lengths = 1, domain = c('lambda.min', 'lambda.1se'), default = 'lambda.min')
    config$nfolds      <<- verify(config$nfolds, c('numeric', 'integer'), lengths = 1, domain = c(3, Inf), default = 5)
    reserved_words     <<- c(reserved_words, 'sig_level', 'sfs.enabled', 'lambda_rule', 'family')
    if(is.empty(name)){name <<- 'ENETREG' %>% paste0(sample(10000:99999, 1))}
  },

  model.fit = function(X, y){
    assert(requireNamespace('glmnet', quietly = TRUE), "Package 'glmnet' not found!")
    objects$features <<- objects$features %>% filter(fclass %in% c('numeric', 'integer'))
    X = X[objects$features$fname] %>% na2zero
    if(ncol(X) < 2){
      # glmnet needs at least two columns: fall back to lm
      objects$model <<- stats::lm(.y ~ ., data = cbind(X, .y = as.numeric(y)))
      objects$features$importance <<- 1.0
      return(NULL)
    }
    args = config %>% list.remove(reserved_words)
    args = args[names(args) %^% c(names(formals(glmnet::glmnet)), names(formals(glmnet::cv.glmnet)))]
    args$x = as.matrix(X); args$y = as.numeric(y); args$family = 'gaussian'
    objects$model <<- do.call(glmnet::cv.glmnet, args)
    cf  = stats::coef(objects$model, s = config$lambda_rule)
    cf  = cf[objects$features$fname, 1]
    imp = abs(cf)*vapply(as.list(X), stats::sd, numeric(1))
    objects$features$importance <<- unname(imp)
    objects$coefficients <<- cf
  },

  model.predict = function(X){
    X = X[objects$features$fname] %>% na2zero
    if(inherits(objects$model, 'lm')){return(stats::predict(objects$model, X) %>% unname %>% as.data.frame)}
    stats::predict(objects$model, newx = as.matrix(X), s = config$lambda_rule)[, 1] %>% unname %>% as.data.frame
  }
))


#' @title Random forest regressor (ranger)
#' @name REG.RANGER.RF-class
#' @aliases REG.RANGER.RF
#' @description
#' Wraps \code{ranger::ranger}, a fast random forest. Numeric features only. Feature importance is the impurity
#' (variance) decrease.
#'
#' Inherits from \code{\link{REGRESSOR-class}}.
#' @section Configuration:
#' Any argument of \code{ranger::ranger}, for example:
#' \describe{
#'   \item{\code{num.trees}}{Number of trees. Default 300.}
#'   \item{\code{mtry}}{Number of features tried at each split. Default: square root of the number of features.}
#'   \item{\code{min.node.size}}{Minimum number of rows in a leaf. Default 5.}
#'   \item{\code{max.depth}}{Maximum depth. Default unlimited.}
#'   \item{\code{num.threads}}{Threads used for training and prediction. Default 1, so results repeat with \code{set.seed}.}
#' }
#' @examples
#' X = data.frame(a = rnorm(300), b = runif(300))
#' y = 2*X$a + sin(4*X$b) + rnorm(300, sd = 0.1)
#' if(requireNamespace('ranger', quietly = TRUE)){
#'   m = REG.RANGER.RF(num.trees = 100)
#'   m$fit(X, y)
#'   head(m$predict(X))
#' }
#' @export REG.RANGER.RF
REG.RANGER.RF = setRefClass('REG.RANGER.RF', contains = 'REGRESSOR', methods = list(
  initialize = function(...){
    callSuper(...)
    type             <<- 'Regressor'
    description      <<- 'Random Forest Regression'
    package          <<- 'ranger'
    package_language <<- 'R'
    packages_required <<- c(packages_required, 'ranger')
    config$num.trees   <<- verify(config$num.trees, c('numeric', 'integer'), lengths = 1, domain = c(1, Inf), default = 300)
    config$num.threads <<- verify(config$num.threads, c('numeric', 'integer'), lengths = 1, domain = c(1, Inf), default = 1)
    reserved_words     <<- c(reserved_words, 'sig_level', 'sfs.enabled')
    if(is.empty(name)){name <<- 'RFREG' %>% paste0(sample(10000:99999, 1))}
  },

  model.fit = function(X, y){
    assert(requireNamespace('ranger', quietly = TRUE), "Package 'ranger' not found!")
    objects$features <<- objects$features %>% filter(fclass %in% c('numeric', 'integer'))
    X = X[objects$features$fname] %>% na2zero
    if(ncol(X) == 0){fit.distribution(X, y); return(NULL)}
    args = config %>% list.remove(reserved_words)
    args = args[names(args) %^% names(formals(ranger::ranger))]
    if(is.null(args$importance)){args$importance = 'impurity'}
    args$x = X; args$y = as.numeric(y); args$seed = sample.int(.Machine$integer.max, 1)
    objects$model <<- do.call(ranger::ranger, args)
    imp = try(ranger::importance(objects$model), silent = T)
    if(!inherits(imp, 'try-error')){
      objects$features$importance <<- unname(imp[objects$features$fname]) %>% na2zero
    } else {
      objects$features$importance <<- 1.0/nrow(objects$features)
    }
  },

  info.iterations = function(){objects$model$num.trees},

  # prediction of the forest made of the first k trees, for each k in iterations
  model.predict_iterations = function(X, iterations){
    all = stats::predict(objects$model, data = X[objects$features$fname] %>% na2zero, num.threads = config$num.threads, predict.all = TRUE)$predictions
    cm  = t(apply(all, 1, cumsum))/rep(seq_len(ncol(all)), each = nrow(all))
    cm[, iterations, drop = FALSE]
  },

  model.predict = function(X){
    if(!inherits(objects$model, 'ranger')){return(predict.distribution(X))}
    stats::predict(objects$model, data = X[objects$features$fname] %>% na2zero, num.threads = config$num.threads)$predictions %>% as.data.frame
  }
))
