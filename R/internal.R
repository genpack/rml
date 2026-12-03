# Helpers shared by all modules.
# They are exported because methods inherited by model classes defined outside rml run in the user's environment
# and can only see exported functions.
#
# WIDETABLE objects used to come from package 'rbig', which has since been renamed to 'rwidetable'.
# 'rbig' exported S4 methods colnames(), as.matrix() and as.data.frame() while 'rwidetable' registers
# S3/S4 methods on the base generics. These helpers work with plain data.frames, matrices and tibbles,
# and with WIDETABLE objects from either package.

wt_pkg_function = function(fname){
  if(requireNamespace('rbig', quietly = TRUE)){
    if(fname %in% getNamespaceExports('rbig')) return(getExportedValue('rbig', fname))
  }
  return(NULL)
}

# Column names of a data.frame, matrix, tibble or WIDETABLE
#' @title Helpers for data.frames and WIDETABLE objects
#' @description
#' Column names and conversion of data.frames, matrices and WIDETABLE objects (from package rbig or its successor rwidetable).
#' @param X \code{data.frame}, matrix or WIDETABLE.
#' @return Column names, matrix or data.frame.
#' @rdname widetable_helpers
#' @export
wt_colnames = function(X){
  if(inherits(X, 'WIDETABLE')){
    fun = wt_pkg_function('colnames')
    if(!is.null(fun)) return(fun(X))
  }
  colnames(X)
}

#' @rdname widetable_helpers
#' @export
wt_as_matrix = function(X){
  if(inherits(X, 'WIDETABLE')){
    fun = wt_pkg_function('as.matrix')
    if(!is.null(fun)) return(fun(X))
  }
  as.matrix(X)
}

#' @rdname widetable_helpers
#' @export
wt_as_data_frame = function(X){
  if(inherits(X, 'WIDETABLE')){
    fun = wt_pkg_function('as.data.frame')
    if(!is.null(fun)) return(fun(X))
  }
  as.data.frame(X)
}

# Mean logistic (log) loss between predictions x and binary labels y.
# x is taken as probabilities when all values lie in [0, 1], otherwise as logits (log-odds).
#' @title Logistic loss
#' @description
#' Mean logistic (log) loss between predictions and binary labels. Predictions are taken as probabilities when all lie in [0, 1], otherwise as logits.
#' @param x \code{numeric} predictions.
#' @param y \code{numeric} binary labels (0/1).
#' @param eps Probabilities are clipped to \code{[eps, 1 - eps]}.
#' @return \code{numeric} scalar.
#' @examples
#' log_loss(c(0.9, 0.2, 0.6), c(1, 0, 1))
#' @export
log_loss = function(x, y, eps = 1e-15){
  x = as.numeric(x)
  if(any(x < 0 | x > 1, na.rm = TRUE)){x = 1.0/(1.0 + exp(- x))}
  x = pmin(pmax(x, eps), 1 - eps)
  y = as.numeric(y)
  - mean(y*log(x) + (1 - y)*log(1 - x), na.rm = TRUE)
}

# Area under the ROC curve for a numeric score and binary labels (Mann-Whitney U statistic, ties count half).
# Same value as AUC::auc(AUC::roc(score, factor(labels))) but needs no extra package and runs in O(n log n).
#' @title Area under the ROC curve
#' @description
#' AUC of a numeric score for binary labels, computed with the Mann-Whitney statistic (ties count half). Gini is \code{2*AUC - 1}.
#' @param score \code{numeric} score, higher meaning more likely class 1.
#' @param labels \code{numeric} or \code{logical} binary labels.
#' @return \code{numeric} AUC between 0 and 1, or \code{NA} if only one class is present.
#' @examples
#' auc_binary(c(0.1, 0.4, 0.35, 0.8), c(0, 0, 1, 1))
#' @export
auc_binary = function(score, labels){
  score  = as.numeric(score)
  labels = as.numeric(labels)
  keep   = !is.na(score) & !is.na(labels)
  score  = score[keep]; labels = labels[keep]
  pos    = labels == max(labels)
  n1     = sum(pos); n0 = length(labels) - n1
  if(n1 == 0 | n0 == 0) return(NA_real_)
  r = rank(score, ties.method = 'average')
  (sum(r[pos]) - n1*(n1 + 1)/2)/(as.numeric(n1)*n0)
}

# xgboost compatibility layer: the R API changed in xgboost 3.0 (watchlist -> evals, obj -> objective, feval -> custom_metric).
xgb_new_api = function(){
  utils::packageVersion('xgboost') >= '2.0.0'
}

#' @title xgboost helpers
#' @description
#' Build an \code{xgb.DMatrix} (with optional base margin) and call \code{xgb.train} with the argument names of the installed xgboost version (1.x or 3.x).
#' @param X \code{data.frame} or matrix of numeric features.
#' @param label Target vector.
#' @param base_margin Optional starting log-odds (or raw score) per row.
#' @param params Booster parameters.
#' @param data \code{xgb.DMatrix}.
#' @param nrounds Boosting rounds.
#' @param evals Named list of DMatrix objects to evaluate on.
#' @param obj Custom objective function.
#' @param feval Custom evaluation function.
#' @param ... Other arguments of \code{xgb.train}.
#' @return An \code{xgb.DMatrix} or a trained booster.
#' @rdname xgboost_helpers
#' @export
xgb_dmatrix = function(X, label = NULL, base_margin = NULL){
  X = as.matrix(X)
  storage.mode(X) <- 'double'
  args = list(data = X)
  if(!is.null(label)){args$label <- label}
  if(!is.null(base_margin)){
    # multi-class margins (one column per class) go row by row: the K margins of each row next to each other
    args$base_margin <- chif(is.null(dim(base_margin)), as.numeric(base_margin), as.numeric(t(as.matrix(base_margin))))
  }
  do.call(xgboost::xgb.DMatrix, args)
}

#' @rdname xgboost_helpers
#' @export
xgb_train = function(params, data, nrounds, evals = list(), obj = NULL, feval = NULL, ...){
  args = list(params = params, data = data, nrounds = nrounds, ...)
  if(xgb_new_api()){
    args$evals <- evals
    args$objective <- obj
    args$custom_metric <- feval
  } else {
    args$watchlist <- evals
    args$obj   <- obj
    args$feval <- feval
  }
  args = args[!vapply(args, is.null, logical(1))]
  do.call(xgboost::xgb.train, args)
}

# Returns data.frame((X[[col]] - center)/scale) for each column; non-finite results (missing values, zero scale) become 0
#' @title Scale columns
#' @description
#' Returns \code{(X[[col]] - center)/scale} for each column; missing and infinite results become 0.
#' @param X \code{data.frame}.
#' @param columns Column names.
#' @param center \code{numeric} centre per column.
#' @param scale \code{numeric} scale per column.
#' @return \code{data.frame}.
#' @export
scale_columns = function(X, columns, center, scale){
  out = vector('list', length(columns))
  for(i in seq_along(columns)){
    v = (X[[columns[i]]] - center[i])/scale[i]
    v[!is.finite(v)] <- 0
    out[[i]] <- v
  }
  names(out) <- columns
  as.data.frame(out, optional = TRUE, stringsAsFactors = FALSE)
}

# Arguments for a Python constructor (scikit-learn, xgboost, category_encoders, ...): the model config without rml's own
# settings. R numbers are doubles, so whole numbers are sent as Python int: Python libraries reject 100.0 where they expect
# an int (e.g. max_iter, n_estimators), while float parameters accept an int.
python_args = function(config, reserved_words = character()){
  args = config[setdiff(names(config), reserved_words)]
  for(nm in names(args)){
    v = args[[nm]]
    if(is.numeric(v) && !is.integer(v) && length(v) > 0 && all(is.finite(v)) &&
       all(v == round(v)) && all(abs(v) < .Machine$integer.max)){
      args[[nm]] <- as.integer(v)
    }
  }
  args
}

# Colours of node types in network charts, shared by all plotters of plot.network()
# Each known type has a fixed colour, so a type looks the same in every chart.
network_type_colors = c('Data' = '#F2A7B5', 'Prediction' = '#D6B4F0', 'Binary Classifier' = '#E8B06B', 'Classifier' = '#E8B06B', 'Multi-class Classifier' = '#E89A6B',
                        'Regressor' = '#E8C76B', 'Abstract Regressor' = '#E8C76B', 'Ensembler' = '#9FD18B', 'Encoder' = '#7FCDBB',
                        'Mapper' = '#A6C8E8', 'Binner' = '#C2B280', 'Feature Generator' = '#B3B3E6', 'Function Transformer' = '#F0D98C',
                        'Transformer' = '#CCCCCC', 'Taylor Booster' = '#E3A68F')
network_palette = function(types){
  cols = network_type_colors[types]
  other = which(is.na(cols))
  if(length(other) > 0) cols[other] = grDevices::hcl.colors(max(3, length(other)), 'Pastel 1')[seq_along(other)]
  stats::setNames(unname(cols), types)
}

# Graphviz DOT code of a model network (the output of MODEL$info.network()), drawn by DiagrammeR::grViz().
# Nodes are boxes sized to their labels and coloured by type, laid out left to right by Graphviz's layered
# ('dot') layout. Hovering over a node shows its description.
network_dot = function(net, legend = TRUE, fontsize = 11, rankdir = 'LR'){
  q   = function(s) paste0('"', gsub('"', '\\\\"', gsub('\\\\', '\\\\\\\\', s)), '"')
  esc = function(s) gsub('\n', '\\\\n', s)
  html = function(s) gsub('>', '&gt;', gsub('<', '&lt;', gsub('&', '&amp;', s)))
  types = unique(net$nodes$type)
  pal   = network_palette(types)
  tooltip = gsub('<[^>]+>', '', gsub('<br>', '\n', net$nodes$title))
  nodes = sprintf('  %s [label = %s, fillcolor = "%s", tooltip = %s]', q(net$nodes$id), esc(q(net$nodes$label)),
                  pal[net$nodes$type], esc(q(tooltip)))
  boost = net$links$relation == 'boosted by'
  links = sprintf('  %s -> %s [color = "%s", style = %s, tooltip = %s]', q(net$links$source), q(net$links$target),
                  net$links$color, ifelse(boost, 'dashed', 'solid'),
                  q(ifelse(boost, paste(net$links$source, 'is boosted by', net$links$target),
                    ifelse(net$links$relation == 'prediction', paste('prediction of', net$links$source),
                           paste(net$links$source, net$links$relation, net$links$target)))))
  lines = c('digraph rml {',
            sprintf('  graph [rankdir = %s, nodesep = 0.25, ranksep = 0.55, fontname = "Helvetica", bgcolor = "transparent"]', rankdir),
            sprintf('  node [shape = box, style = "rounded,filled", fontname = "Helvetica", fontsize = %s, color = "#4d4d4d", margin = "0.15,0.06"]', fontsize),
            '  edge [arrowsize = 0.7, penwidth = 1.2]',
            nodes, links)
  if(legend){
    cells = paste0(sprintf('<TD BGCOLOR="%s">%s</TD>', pal, html(types)), collapse = '')
    lines = c(lines, paste0('  graph [labelloc = "b", labeljust = "c", fontsize = ', fontsize - 1, ', label = <',
      '<TABLE BORDER="0" CELLBORDER="1" CELLSPACING="3" CELLPADDING="4"><TR>', cells, '</TR>',
      '<TR><TD COLSPAN="', length(types), '" BORDER="0">',
      '<FONT COLOR="#7f8c8d">&#8212;&#8212; feeds (transformer)</FONT>&#160;&#160;&#160;&#160;',
      '<FONT COLOR="#e67e22">- - - boosted by (gradient transformer)</FONT></TD></TR></TABLE>>]'))
  }
  paste(c(lines, '}'), collapse = '\n')
}

# Applies a target (yin) or output (yout) transformer function. 'arguments' are extra arguments after the data:
# NULL (none), a list (passed by name or position) or a single value (passed as the second argument).
#' @title Apply a target or output transformer function
#' @description
#' Used for config \code{yin_transformer_function} / \code{yout_transformer_function} and their \code{_arguments}.
#' @param fun Function or function name.
#' @param y Data the function is applied to.
#' @param arguments \code{NULL}, a \code{list} of extra arguments, or a single extra argument.
#' @return The result of the function.
#' @keywords internal
#' @export
apply_y_function = function(fun, y, arguments = NULL){
  if(is.null(arguments)) return(do.call(what = fun, args = list(y)))
  if(inherits(arguments, 'list')) return(do.call(what = fun, args = c(list(y), arguments)))
  do.call(what = fun, args = list(y, arguments))
}
