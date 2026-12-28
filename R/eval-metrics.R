# linr 评估绘图族：指标汇总 --------------------------------------------------

#' @title ev_metrics
#' @description 分类指标 train/test 对比点图（阈值类指标 / 概率类指标）
#' @param data data.frame / data.table
#' @param kind "class"（阈值类：sens/spec/mcc/f1/...）或 "prob"（概率类：AUC/logloss/brier/...）
#' @param truth 真实标签列名（Yes/No、0/1 均可）
#' @param prob 预测概率列名（kind = "prob"）
#' @param response 预测类别列名（kind = "class"）
#' @param group 分组列名（train/test）；缺列时为单组
#' @return ggplot；attr(p, "data") 为底层 data.table(metric, train, test)
#' @export
ev_metrics <- function(data, kind = c("class", "prob"),
                       truth = "truth", prob = "prob.Yes", response = "response",
                       group = "group") {
  kind <- match.arg(kind)
  .check_cols(data, c(truth, if (kind == "class") response else prob))
  df <- data.table::data.table(truth = .tf(.as01(data[[truth]])),
                               group = .grp(data, group))
  if (kind == "class") {
    df[, estimate := .tf(.as01(data[[response]]))]
    mset <- yardstick::metric_set(
      yardstick::sens, yardstick::spec, yardstick::recall, yardstick::precision,
      yardstick::mcc, yardstick::j_index, yardstick::f_meas, yardstick::accuracy,
      yardstick::kap, yardstick::ppv, yardstick::npv, yardstick::bal_accuracy,
      yardstick::detection_prevalence
    )
    res <- lapply(split(df, df$group), function(d) mset(d, truth = truth, estimate = estimate))
  } else {
    .check_prob(as.numeric(data[[prob]]), prob)
    df[, prob := as.numeric(data[[prob]])]
    mset <- yardstick::metric_set(
      yardstick::roc_auc, yardstick::pr_auc, yardstick::average_precision,
      yardstick::mn_log_loss, yardstick::brier_class
    )
    res <- lapply(split(df, df$group), function(d) mset(d, truth = truth, prob))
  }
  res <- data.table::rbindlist(lapply(names(res), function(g) {
    data.table::as.data.table(res[[g]])[, group := g]
  }))
  res[, .metric := as.character(.metric)]
  wide <- data.table::dcast(res, .metric ~ group, value.var = ".estimate")
  long <- data.table::melt(wide, id.vars = ".metric",
                           variable.name = "group", value.name = "value")

  p <- ggplot2::ggplot(long, ggplot2::aes(x = .metric, y = value, colour = group, fill = group)) +
    ggplot2::geom_point(shape = 21, fill = NA, stroke = 1) +
    ggplot2::scale_colour_manual(values = EV_PAL) +
    ggplot2::scale_fill_manual(values = EV_PAL) +
    ggplot2::coord_flip() +
    lin_theme +
    ggplot2::theme(
      panel.grid.major.y = ggplot2::element_line(colour = "#96999C", linewidth = 0.5, linetype = 3),
      aspect.ratio = 7 / 5
    ) +
    ggplot2::labs(x = NULL, y = NULL)
  attr(p, "linr") <- list(data = wide)
  p
}

#' @title ev_measure_summary
#' @description mlr3 度量长表 → 每个指标 mean / sd / min / max
#' @param x data.table / data.frame，含 classif.* 或 surv.* 列（mlr3 benchmark 结果）
#' @param type "auto"（按列名自动识别）或 "binary"/"multi"/"surv"
#' @return data.table(metric, n, mean, sd, min, max)
#' @export
ev_measure_summary <- function(x, type = c("auto", "binary", "multi", "surv")) {
  type <- match.arg(type)
  x <- data.table::as.data.table(x)
  cols <- switch(type,
    auto = grep("^(classif|surv)\\.", names(x), value = TRUE),
    binary = grep("^classif\\.", names(x), value = TRUE),
    multi = grep("^classif\\.", names(x), value = TRUE),
    surv = grep("^surv\\.", names(x), value = TRUE)
  )
  if (length(cols) == 0) stop("x 里没有 classif.* 或 surv.* 列", call. = FALSE)
  data.table::rbindlist(lapply(cols, function(cl) {
    v <- x[[cl]]
    data.table::data.table(
      metric = cl,
      n = sum(!is.na(v)),
      mean = mean(v, na.rm = TRUE),
      sd = stats::sd(v, na.rm = TRUE),
      min = min(v, na.rm = TRUE),
      max = max(v, na.rm = TRUE)
    )
  }))
}
