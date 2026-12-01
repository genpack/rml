# Header
# Filename:     charts.R
# Description:  Chart layer used by the plotter methods of rml models and by the model comparison plotters.
#               Every chart is drawn with plotly (interactive htmlwidget) when it is installed, otherwise with base
#               graphics. The backend is chosen by argument 'plotter' or by option 'rml.plotter'.
# Version History:
# Version   Date                 Action
# ----------------------------------
# 1.0.0     01 December 2026     Initial Issue.

#' @title Chart helpers used by rml plotters
#' @name rml_charts
#' @description
#' Small chart functions shared by the plotter methods of rml models (for example \code{plot.residuals()} of
#' \code{\link{REGRESSOR-class}}) and by \code{\link{plot_metrics}} and the other comparison plotters. They are
#' exported so that model classes written outside rml can draw charts in the same style.
#'
#' Each function draws with plotly when \code{plotter = 'plotly'} (default when plotly is installed; the result is
#' an interactive htmlwidget) or with base graphics when \code{plotter = 'base'} (the chart is drawn and its data is
#' returned invisibly). The default backend can be set with \code{options(rml.plotter = 'base')}.
#' @param plotter \code{'plotly'} or \code{'base'}. Default \code{getOption('rml.plotter', 'plotly')}; falls back to
#'   \code{'base'} when plotly is not installed.
#' @param title,xlab,ylab Chart title and axis titles.
#' @param colors Colours, one per group. Default \code{rml_palette()}.
#' @return A plotly htmlwidget, or (base graphics) the chart data, invisibly.
#' @examples
#' chart_bar(data.frame(category = c('a', 'b'), value = c(2, 3)), plotter = 'base')
#' chart_pie(c(explained = 0.8, unexplained = 0.2), plotter = 'base')
NULL

#' @rdname rml_charts
#' @param n Number of colours.
#' @export
rml_palette = function(n = 10){
  pal = c('#4c72b0', '#dd8452', '#55a868', '#c44e52', '#8172b3', '#937860', '#da8bc3', '#8c8c8c', '#ccb974', '#64b5cd')
  rep(pal, length.out = n)
}

#' @rdname rml_charts
#' @export
chart_backend = function(plotter = NULL){
  if(is.null(plotter)){plotter = getOption('rml.plotter', 'plotly')}
  plotter = match.arg(plotter, c('plotly', 'base'))
  if(plotter == 'plotly' && !requireNamespace('plotly', quietly = TRUE)){plotter = 'base'}
  plotter
}

# Semi-transparent version of a colour
chart_alpha = function(col, alpha = 0.5){
  rgb = grDevices::col2rgb(col)/255
  grDevices::rgb(rgb[1, ], rgb[2, ], rgb[3, ], alpha = alpha)
}

chart_layout = function(p, title = NULL, xlab = NULL, ylab = NULL, ...){
  plotly::layout(p, title = list(text = title, x = 0.02, font = list(size = 15)),
                 xaxis = list(title = xlab, zeroline = FALSE), yaxis = list(title = ylab, zeroline = FALSE),
                 legend = list(orientation = 'h', x = 0, y = -0.3, yanchor = 'top'), margin = list(t = 50), ...)
}

#' @rdname rml_charts
#' @param x,y \code{numeric} coordinates.
#' @param group Optional grouping vector: one colour per group.
#' @param text Optional hover text per point.
#' @param lines Optional list of reference lines, each a list with \code{x}, \code{y}, \code{name} and optional \code{color}, \code{dash}.
#' @param opacity Opacity of the points.
#' @param show_text \code{logical} write \code{text} next to each point (for charts with few points).
#' @param size Size of the points.
#' @export
chart_scatter = function(x, y, group = NULL, text = NULL, lines = list(), title = NULL, xlab = NULL, ylab = NULL,
                         colors = NULL, opacity = 0.5, show_text = FALSE, size = 5, plotter = NULL){
  plotter = chart_backend(plotter)
  if(is.null(group)){group = rep('', length(x))}
  group  = factor(group, levels = unique(group))
  colors = colors %>% {if(is.null(.)) rml_palette(nlevels(group)) else .}
  if(plotter == 'plotly'){
    p = plotly::plot_ly()
    for(i in seq_along(levels(group))){
      w = which(group == levels(group)[i])
      p = plotly::add_trace(p, x = x[w], y = y[w], type = 'scatter', mode = ifelse(show_text, 'markers+text', 'markers'),
                            name = levels(group)[i], textposition = 'top center', textfont = list(color = colors[i]),
                            text = if(is.null(text)) NULL else text[w], hoverinfo = if(is.null(text)) 'x+y' else 'text+x+y',
                            marker = list(color = colors[i], size = size, opacity = opacity), showlegend = nlevels(group) > 1 & !show_text)
    }
    for(ln in lines){
      p = plotly::add_lines(p, x = ln$x, y = ln$y, name = ln$name, inherit = FALSE,
                            line = list(color = ln$color %>% {if(is.null(.)) '#333333' else .}, dash = ln$dash %>% {if(is.null(.)) 'solid' else .}, width = 2))
    }
    return(chart_layout(p, title, xlab, ylab))
  }
  graphics::plot(x, y, pch = 16, cex = size/10, col = chart_alpha(colors[as.integer(group)], opacity), main = title, xlab = xlab, ylab = ylab)
  if(show_text & !is.null(text)){graphics::text(x, y, labels = text, pos = 3, cex = 0.8, col = colors[as.integer(group)])}
  for(ln in lines){
    graphics::lines(ln$x, ln$y, lwd = 2, col = ln$color %>% {if(is.null(.)) '#333333' else .},
                    lty = ifelse(identical(ln$dash, 'dash') | identical(ln$dash, 'dot'), 2, 1))
  }
  legs = c(if(nlevels(group) > 1) levels(group), vapply(lines, function(l) as.character(l$name), character(1)))
  if(length(legs) > 0){
    graphics::legend('topleft', legend = legs, bty = 'n', cex = 0.8,
                     col = c(if(nlevels(group) > 1) colors[seq_len(nlevels(group))], vapply(lines, function(l) l$color %>% {if(is.null(.)) '#333333' else .}, character(1))),
                     pch = c(if(nlevels(group) > 1) rep(16, nlevels(group)), rep(NA, length(lines))),
                     lty = c(if(nlevels(group) > 1) rep(0, nlevels(group)), rep(1, length(lines))))
  }
  invisible(data.frame(x = x, y = y, group = group))
}

#' @rdname rml_charts
#' @param values \code{numeric} vector, or a named list of vectors (one distribution per element).
#' @param type \code{'histogram'} or \code{'density'} for \code{chart_distribution}; \code{'group'}, \code{'stack'} or
#'   \code{'percent'} for \code{chart_bar}.
#' @param bins Number of histogram bins.
#' @param normal \code{logical} overlay the normal density with the same mean and standard deviation (one distribution only).
#' @export
chart_distribution = function(values, type = c('density', 'histogram'), bins = 40, normal = FALSE, title = NULL,
                              xlab = NULL, ylab = 'density', colors = NULL, plotter = NULL){
  plotter = chart_backend(plotter)
  type    = match.arg(type)
  if(!inherits(values, 'list')){values = list(values = values)}
  values  = lapply(values, function(v) v[is.finite(v)])
  colors  = colors %>% {if(is.null(.)) rml_palette(length(values)) else .}
  rng     = range(unlist(values))
  dens    = lapply(values, stats::density, from = rng[1], to = rng[2], n = 256)
  nrm     = NULL
  if(normal & length(values) == 1){
    xs  = seq(rng[1], rng[2], length.out = 256)
    nrm = list(x = xs, y = stats::dnorm(xs, mean(values[[1]]), stats::sd(values[[1]])))
  }
  if(plotter == 'plotly'){
    p = plotly::plot_ly()
    for(i in seq_along(values)){
      if(type == 'histogram'){
        p = plotly::add_histogram(p, x = values[[i]], name = names(values)[i], histnorm = 'probability density',
                                  nbinsx = bins, marker = list(color = chart_alpha(colors[i], 0.6), line = list(color = 'white', width = 0.5)))
      } else {
        p = plotly::add_lines(p, x = dens[[i]]$x, y = dens[[i]]$y, name = names(values)[i], fill = 'tozeroy',
                              fillcolor = chart_alpha(colors[i], 0.2), line = list(color = colors[i], width = 2))
      }
    }
    if(!is.null(nrm)){
      p = plotly::add_lines(p, x = nrm$x, y = nrm$y, name = 'normal', line = list(color = '#333333', dash = 'dash', width = 1.5))
    }
    return(chart_layout(p, title, xlab, ylab, barmode = 'overlay', showlegend = length(values) > 1 | !is.null(nrm)))
  }
  ymax = max(vapply(dens, function(d) max(d$y), numeric(1)), if(!is.null(nrm)) max(nrm$y))
  if(type == 'histogram'){
    graphics::hist(values[[1]], breaks = bins, freq = FALSE, col = chart_alpha(colors[1], 0.6), border = 'white',
                   main = title, xlab = xlab, ylab = ylab, ylim = c(0, ymax*1.1))
    for(i in seq_along(values)[-1]){
      graphics::hist(values[[i]], breaks = bins, freq = FALSE, col = chart_alpha(colors[i], 0.6), border = 'white', add = TRUE)
    }
  } else {
    graphics::plot(dens[[1]], col = colors[1], lwd = 2, main = title, xlab = xlab, ylab = ylab, ylim = c(0, ymax*1.05))
    for(i in seq_along(values)){
      graphics::polygon(c(dens[[i]]$x, rev(dens[[i]]$x)), c(dens[[i]]$y, rep(0, length(dens[[i]]$y))), col = chart_alpha(colors[i], 0.2), border = NA)
      graphics::lines(dens[[i]], col = colors[i], lwd = 2)
    }
  }
  if(!is.null(nrm)){graphics::lines(nrm$x, nrm$y, lty = 2, col = '#333333')}
  if(length(values) > 1){graphics::legend('topright', legend = names(values), col = colors[seq_along(values)], lwd = 2, bty = 'n', cex = 0.8)}
  invisible(dens)
}

#' @rdname rml_charts
#' @param data For \code{chart_bar}: \code{data.frame} with columns \code{category}, \code{value} and optionally
#'   \code{group} (one colour per group) and \code{label} (text shown on the bars). For \code{chart_lines}:
#'   \code{data.frame} with columns \code{x}, \code{y} and optionally \code{group}.
#' @param horizontal \code{logical} horizontal bars.
#' @param value_format \code{sprintf} format of the values shown on the bars.
#' @export
chart_bar = function(data, type = c('group', 'stack', 'percent'), horizontal = TRUE, title = NULL, xlab = NULL, ylab = NULL,
                     colors = NULL, value_format = '%.3g', plotter = NULL){
  plotter = chart_backend(plotter)
  type    = match.arg(type)
  if(is.null(data$group)){data$group = ''}
  # factors keep their level order; other vectors are ordered by first appearance
  if(!is.factor(data$category)){data$category = factor(data$category, levels = unique(data$category))}
  if(!is.factor(data$group)){data$group = factor(data$group, levels = unique(data$group))}
  data$category = droplevels(data$category); data$group = droplevels(data$group)
  if(type == 'percent'){
    totals = tapply(data$value, data$category, sum)
    data$value = 100*data$value/totals[as.character(data$category)]
    if(is.null(data$label)){data$label = sprintf('%.0f%%', data$value)}
  }
  if(is.null(data$label)){data$label = sprintf(value_format, data$value)}
  colors = colors %>% {if(is.null(.)) rml_palette(nlevels(data$group)) else .}
  if(plotter == 'plotly'){
    p = plotly::plot_ly()
    for(i in seq_along(levels(data$group))){
      d = data[data$group == levels(data$group)[i], ]
      args = list(p, type = 'bar', name = levels(data$group)[i], text = d$label,
                  textposition = ifelse(type == 'group', 'outside', 'inside'), cliponaxis = FALSE, textangle = 0,
                  insidetextanchor = 'middle', textfont = list(size = 11),
                  hovertemplate = paste0('%{', ifelse(horizontal, 'y', 'x'), '}: %{text}<extra>', levels(data$group)[i], '</extra>'),
                  marker = list(color = colors[i]), showlegend = nlevels(data$group) > 1)
      if(horizontal){args$x = d$value; args$y = d$category; args$orientation = 'h'} else {args$x = d$category; args$y = d$value}
      p = do.call(plotly::add_trace, args)
    }
    ax = list(categoryorder = 'array', categoryarray = levels(data$category))
    p = chart_layout(p, title, xlab, ylab, barmode = ifelse(type == 'group', 'group', 'stack'))
    p = plotly::layout(p, legend = list(traceorder = 'normal'))
    if(horizontal){
      p = plotly::layout(p, yaxis = c(ax, list(autorange = 'reversed', title = ylab)), margin = list(l = 10))
    } else {
      p = plotly::layout(p, xaxis = c(ax, list(title = xlab)))
    }
    return(p)
  }
  m = tapply(data$value, list(data$group, data$category), sum)
  m[is.na(m)] <- 0
  op = graphics::par(mar = c(4, ifelse(horizontal, max(4, 0.5*max(nchar(levels(data$category)))), 4), 3, 1))
  on.exit(graphics::par(op))
  if(horizontal){m = m[, rev(seq_len(ncol(m))), drop = FALSE]}
  graphics::barplot(m, beside = (type == 'group'), horiz = horizontal, las = 1, col = colors[seq_len(nrow(m))], border = NA,
                    main = title, xlab = xlab, ylab = ylab,
                    legend.text = if(nrow(m) > 1) rownames(m) else NULL,
                    args.legend = list(bty = 'n', cex = 0.8, x = 'topright'))
  invisible(data)
}

#' @rdname rml_charts
#' @param log_x \code{logical} logarithmic x axis.
#' @param hline Optional \code{numeric} value of a dashed horizontal reference line, named by its label.
#' @param markers \code{logical} show points on the lines.
#' @export
chart_lines = function(data, title = NULL, xlab = NULL, ylab = NULL, colors = NULL, log_x = FALSE, hline = NULL,
                       markers = FALSE, plotter = NULL){
  plotter = chart_backend(plotter)
  if(is.null(data$group)){data$group = ''}
  data$group = factor(data$group, levels = unique(data$group))
  colors = colors %>% {if(is.null(.)) rml_palette(nlevels(data$group)) else .}
  if(plotter == 'plotly'){
    p = plotly::plot_ly()
    for(i in seq_along(levels(data$group))){
      d = data[data$group == levels(data$group)[i], ]
      p = plotly::add_trace(p, x = d$x, y = d$y, type = 'scatter', mode = ifelse(markers, 'lines+markers', 'lines'),
                            name = levels(data$group)[i], line = list(color = colors[i], width = 2.5),
                            marker = if(markers) list(color = colors[i], size = 7) else NULL, showlegend = nlevels(data$group) > 1)
    }
    if(!is.null(hline)){
      p = plotly::add_lines(p, x = range(data$x), y = rep(hline, 2), name = names(hline) %>% {if(is.null(.)) 'reference' else .},
                            line = list(color = '#888888', dash = 'dash', width = 1.5), inherit = FALSE)
    }
    p = chart_layout(p, title, xlab, ylab)
    if(log_x){p = plotly::layout(p, xaxis = list(type = 'log', title = xlab, tickvals = sort(unique(data$x))))}
    return(p)
  }
  graphics::plot(range(data$x), range(c(data$y, hline), na.rm = TRUE), type = 'n', log = ifelse(log_x, 'x', ''),
                 main = title, xlab = xlab, ylab = ylab)
  for(i in seq_along(levels(data$group))){
    d = data[data$group == levels(data$group)[i], ]
    graphics::lines(d$x, d$y, col = colors[i], lwd = 2, type = ifelse(markers, 'b', 'l'), pch = 16)
  }
  if(!is.null(hline)){graphics::abline(h = hline, lty = 2, col = '#888888')}
  if(nlevels(data$group) > 1){graphics::legend('topright', legend = levels(data$group), col = colors, lwd = 2, bty = 'n', cex = 0.8)}
  invisible(data)
}

#' @rdname rml_charts
#' @param hole Size of the hole in the middle (0 for a pie, up to 0.9 for a ring).
#' @export
chart_pie = function(values, title = NULL, colors = NULL, hole = 0.45, plotter = NULL){
  plotter = chart_backend(plotter)
  values  = pmax(values, 0)
  colors  = colors %>% {if(is.null(.)) rml_palette(length(values)) else .}
  if(plotter == 'plotly'){
    p = plotly::plot_ly(labels = names(values), values = unname(values), type = 'pie', hole = hole, sort = FALSE,
                        direction = 'clockwise', textinfo = 'label+percent', textposition = 'outside',
                        marker = list(colors = colors, line = list(color = 'white', width = 2)))
    return(plotly::layout(p, title = list(text = title, x = 0.02, y = 0.98, yanchor = 'top', font = list(size = 15)),
                          showlegend = FALSE, margin = list(t = 90, b = 40, l = 40, r = 40)))
  }
  graphics::pie(values, labels = sprintf('%s %.0f%%', names(values), 100*values/sum(values)), col = colors,
                border = 'white', main = title, clockwise = TRUE)
  invisible(values)
}


# ---------------------------------------------------------------------------------------------------------------------
# Comparing several models

# Named list of prediction vectors from a list of fitted models (scored on the scale each model is compared on) and
# extra prediction vectors. Returns list(pred = named list, y = named list of comparable y per entry).
compare_predictions = function(models, X, y, predictions = NULL){
  if(inherits(models, 'MODEL')){models = list(models)}
  nms = names(models)
  if(is.null(nms)){nms = rep('', length(models))}
  nms[nms == ''] <- vapply(models[nms == ''], function(m) m$name, character(1))
  pred = list(); yy = list()
  for(i in seq_along(models)){
    m = models[[i]]
    pred[[nms[i]]] <- m$predict(X) %>% {.[[ncol(.)]]} %>% as.numeric
    yy[[nms[i]]]   <- if(inherits(m, 'REGRESSOR')) m$comparable_y(y) else as.numeric(y)
  }
  for(pn in names(predictions)){
    pred[[pn]] <- as.numeric(predictions[[pn]])
    yy[[pn]]   <- as.numeric(y)
  }
  list(pred = pred, y = yy)
}

#' @title Compare models in charts
#' @name plot_metrics
#' @description
#' Charts comparing fitted models on the same rows:
#' \describe{
#'   \item{\code{plot_metrics}}{Bar chart of one or more metrics per model (see \code{\link{correlation}} for the metrics).}
#'   \item{\code{plot_variance_explained}}{100\% bars: the share of the variance of \code{y} each model explains
#'     (R-squared) and the share it leaves unexplained. A model with gradient transformers is split into its boosting
#'     stages, so the bar shows how much each base model and each booster adds.}
#'   \item{\code{plot_residual_distributions}}{Overlaid densities (or histograms) of the residuals of each model.}
#'   \item{\code{plot_metric_vs_time}}{Each model as a point: fitting time against a metric.}
#' }
#' Charts are plotly widgets when plotly is installed, otherwise base graphics (see \code{\link{rml_charts}}).
#' @param models Named \code{list} of fitted models (names default to the model names), or one model.
#' @param X \code{data.frame} of the rows to score, usually test rows.
#' @param y Target of those rows.
#' @param metrics,metric Metric names; for \code{plot_metric_vs_time} one metric.
#' @param predictions Optional named \code{list} of prediction vectors shown next to the models, for example
#'   references such as the training mean or the true signal.
#' @param sort \code{logical} order the models from best to worst by the first metric.
#' @param type \code{'density'} or \code{'histogram'}.
#' @param title Chart title.
#' @param plotter \code{'plotly'} or \code{'base'}, see \code{\link{rml_charts}}.
#' @return A plotly htmlwidget, or (base graphics) the chart data, invisibly.
#' @examples
#' X = data.frame(a = rnorm(300), b = runif(300))
#' y = 2*X$a + sin(4*X$b) + rnorm(300, sd = 0.1)
#' m1 = REG.STATS.LNR(name = 'lm'); m1$fit(X, y)
#' plot_metrics(list(lm = m1), X, y, metrics = c('mae', 'rmse'), plotter = 'base')
#' plot_variance_explained(list(lm = m1), X, y, plotter = 'base')
#' @export
plot_metrics = function(models, X, y, metrics = c('mae', 'rmse'), predictions = NULL, sort = TRUE, title = NULL, plotter = NULL){
  cp = compare_predictions(models, X, y, predictions)
  sc = sapply(names(cp$pred), function(n) unlist(correlation(cp$pred[[n]], cp$y[[n]], metrics = metrics)))
  sc = matrix(sc, nrow = length(metrics), dimnames = list(metrics, names(cp$pred)))
  ord = colnames(sc)
  if(sort){
    higher_better = metrics[1] %in% c('r_squared', 'pearson', 'gini', 'aurc', 'accuracy', 'f1', 'precision', 'recall')
    ord = colnames(sc)[order(sc[1, ], decreasing = higher_better)]
  }
  d = do.call(rbind, lapply(metrics, function(mt) data.frame(category = ord, group = mt, value = sc[mt, ord])))
  if(is.null(title)){title = paste(metrics, collapse = ' and ')}
  chart_bar(d, type = 'group', title = title, xlab = paste(metrics, collapse = ', '), plotter = plotter)
}

#' @rdname plot_metrics
#' @export
plot_variance_explained = function(models, X, y, predictions = NULL, title = NULL, plotter = NULL){
  if(inherits(models, 'MODEL')){models = list(models)}
  if(is.null(names(models))){names(models) <- vapply(models, function(m) m$name, character(1))}
  rows = NULL
  for(mn in names(models)){
    m = models[[mn]]
    if(inherits(m, 'REGRESSOR')){
      ve = m$info.variance_explained(X, y)
    } else {
      p  = m$predict(X) %>% {.[[ncol(.)]]}
      r2 = r_squared(p, y)
      ve = data.frame(stage = c(m$name, 'unexplained'), share = c(r2, 1 - r2))
    }
    k = nrow(ve) - 1
    rows = rbind(rows, data.frame(category = mn, group = c(paste('stage', seq_len(k)), 'unexplained'),
                                  value = pmax(ve$share, 0), stage = ve$stage, stringsAsFactors = FALSE))
  }
  for(pn in names(predictions)){
    r2 = r_squared(as.numeric(predictions[[pn]]), y)
    rows = rbind(rows, data.frame(category = pn, group = c('stage 1', 'unexplained'), value = pmax(c(r2, 1 - r2), 0),
                                  stage = c(pn, 'unexplained'), stringsAsFactors = FALSE))
  }
  # order the bars by R-squared, best first; colour stages in order, unexplained last in grey
  expl = tapply(rows$value[rows$group != 'unexplained'], rows$category[rows$group != 'unexplained'], sum)
  rows$category = factor(rows$category, levels = names(sort(expl, decreasing = TRUE)))
  if(!any(rows$group == 'stage 2')){rows$group[rows$group == 'stage 1'] <- 'explained'}
  grp_levels = c(intersect(c('explained', paste('stage', 1:20)), unique(rows$group)), 'unexplained')
  rows$group = factor(rows$group, levels = grp_levels)
  rows = rows[order(rows$category, rows$group), ]
  rows$label = ifelse(rows$group == 'unexplained' | rows$value < 0.15, sprintf('%.0f%%', 100*rows$value), sprintf('%s %.0f%%', rows$stage, 100*rows$value))
  rows$label[rows$value < 0.04] <- ''
  colors = c(rml_palette(length(grp_levels) - 1), '#d9d9d9')
  if(is.null(title)){title = 'Share of the variance of y explained (R-squared), by boosting stage'}
  chart_bar(data.frame(category = rows$category, group = rows$group, value = rows$value, label = rows$label),
            type = 'percent', title = title, xlab = '% of the variance of y', colors = colors, plotter = plotter)
}

#' @rdname plot_metrics
#' @export
plot_residual_distributions = function(models, X, y, predictions = NULL, type = c('density', 'histogram'), title = NULL, plotter = NULL){
  type = match.arg(type)
  cp = compare_predictions(models, X, y, predictions)
  res = lapply(names(cp$pred), function(n) cp$y[[n]] - cp$pred[[n]])
  names(res) <- names(cp$pred)
  if(is.null(title)){title = 'Distribution of the residuals (actual - predicted)'}
  chart_distribution(res, type = type, title = title, xlab = 'residual', plotter = plotter)
}

#' @rdname plot_metrics
#' @export
plot_metric_vs_time = function(models, X, y, metric = 'mae', title = NULL, plotter = NULL){
  cp = compare_predictions(models, X, y)
  v  = vapply(names(cp$pred), function(n) as.numeric(correlation(cp$pred[[n]], cp$y[[n]], metrics = metric)), numeric(1))
  if(inherits(models, 'MODEL')){models = list(models)}
  tm = vapply(models, function(m) as.numeric(m$objects$fitting_duration %>% {if(is.null(.)) NA else .}), numeric(1))
  if(is.null(title)){title = sprintf('%s against fitting time', metric)}
  chart_scatter(tm, v, group = names(cp$pred), text = names(cp$pred), title = title, xlab = 'fitting time (seconds)',
                ylab = metric, opacity = 0.9, show_text = TRUE, size = 12, plotter = plotter)
}

#' @rdname rml_charts
#' @param z \code{matrix} of values, with row and column names.
#' @param digits Digits of the values written in the cells.
#' @export
chart_heatmap = function(z, title = NULL, xlab = NULL, ylab = NULL, digits = 2, plotter = NULL){
  plotter = chart_backend(plotter)
  if(plotter == 'plotly'){
    p = plotly::plot_ly(x = colnames(z), y = rownames(z), z = z, type = 'heatmap', colors = c('#f7fbff', '#6baed6', '#08306b'),
                        text = matrix(formatC(z, format = 'f', digits = digits), nrow = nrow(z)), texttemplate = '%{text}',
                        hovertemplate = '%{y}, %{x}: %{z}<extra></extra>')
    return(plotly::layout(chart_layout(p, title, xlab, ylab), yaxis = list(autorange = 'reversed', title = ylab)))
  }
  op = graphics::par(mar = c(5, 6, 3, 1)); on.exit(graphics::par(op))
  graphics::image(seq_len(ncol(z)), seq_len(nrow(z)), t(z[rev(seq_len(nrow(z))), , drop = FALSE]),
                  col = grDevices::colorRampPalette(c('#f7fbff', '#6baed6', '#08306b'))(50), axes = FALSE, main = title, xlab = xlab, ylab = ylab)
  graphics::axis(1, at = seq_len(ncol(z)), labels = colnames(z), las = 2)
  graphics::axis(2, at = seq_len(nrow(z)), labels = rev(rownames(z)), las = 1)
  graphics::text(rep(seq_len(ncol(z)), each = nrow(z)), rep(rev(seq_len(nrow(z))), ncol(z)), formatC(z, format = 'f', digits = digits), cex = 0.7)
  invisible(z)
}

#' @rdname plot_metrics
#' @param features Columns to show; default all features used by any of the models.
#' @param scale \code{logical} divide each model's importance by its maximum, so models that measure importance
#'   differently can be compared.
#' @export
plot_importance = function(models, features = NULL, scale = TRUE, title = NULL, plotter = NULL){
  if(inherits(models, 'MODEL')){models = list(models)}
  if(is.null(names(models))){names(models) <- vapply(models, function(m) m$name, character(1))}
  imps = lapply(models, function(m) setNames(m$objects$features$importance, m$objects$features$fname))
  if(is.null(features)){features = unique(unlist(lapply(imps, names)))}
  z = t(sapply(imps, function(v){
    v = v[features]; v[is.na(v)] <- 0
    if(scale && max(v) > 0){v = v/max(v)}
    v
  }))
  colnames(z) <- features
  if(is.null(title)){title = ifelse(scale, 'Feature importance (1 = most important feature of the model)', 'Feature importance')}
  chart_heatmap(z, title = title, plotter = plotter)
}
