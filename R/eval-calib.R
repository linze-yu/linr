# linr 评估绘图族：校准 / 决策曲线 -------------------------------------------

# DCA net-beneift 表 → ggplot（内部）
.dca_plot <- function(nb, sm = "prob_sm") {
  nb <- data.table::as.data.table(nb)
  M <- max(nb$all, na.rm = TRUE)
  band_lo <- -0.15 * M
  band_hi <- -0.05 * M
  nb[, all_draw := ifelse(all <= -0.05 * M, NA_real_, all)]
  nb[, `:=`(fillmax = NA_real_, fillmin = NA_real_)]
  nb[get(sm) > all & get(sm) > 0, fillmax := get(sm)]
  nb[get(sm) > 0 & all > 0, fillmin := all]
  nb[all <= 0, fillmin := 0]
  filldt <- nb[!is.na(fillmax) & fillmax >= 0]
  rel <- nb[get(sm) - all <= 0]
  by_y <- round(M / 4, 2)
  if (!is.finite(by_y) || by_y <= 0) by_y <- 0.05

  p <- ggplot2::ggplot(nb, ggplot2::aes(x = threshold)) +
    ggplot2::geom_ribbon(data = filldt,
                         ggplot2::aes(ymax = fillmax, ymin = fillmin),
                         alpha = 0.5, fill = "#6395EC") +
    ggplot2::geom_line(ggplot2::aes(y = all_draw), colour = "#00997B", linewidth = 1) +
    ggplot2::geom_line(ggplot2::aes(y = none), colour = "#96999C", linewidth = 1) +
    ggplot2::geom_line(ggplot2::aes(y = get(sm)), colour = "#002FA7", linewidth = 1) +
    ggplot2::annotate("rect", xmin = 0, xmax = 1, ymin = band_lo, ymax = band_hi,
                      fill = "#3266B3") +
    ggplot2::geom_ribbon(data = rel, ggplot2::aes(ymin = band_lo, ymax = band_hi),
                         alpha = 1, fill = "#BE3455") +
    ggplot2::annotate("text", x = 0.75, y = -0.1 * M, label = "Model relevant",
                      size = 8, colour = "#FFFFFF") +
    ggplot2::scale_x_continuous(breaks = seq(0, 1, by = 0.2),
                                minor_breaks = seq(0, 1, by = 0.1),
                                sec.axis = ggplot2::dup_axis(labels = NULL, name = NULL)) +
    ggplot2::scale_y_continuous(breaks = seq(-10, 10, by = by_y),
                                minor_breaks = seq(-10, 10, by = by_y / 2),
                                sec.axis = ggplot2::dup_axis(labels = NULL, name = NULL)) +
    ggplot2::labs(x = "Threshold Probability", y = "Net Benefit") +
    lin_theme +
    ggplot2::theme(legend.position = "none", aspect.ratio = 1 / 1)
  p
}

#' @title ev_calib
#' @description 校准曲线：按预测概率分位分箱（默认 5 箱），train/test 双组
#' @param data data.frame / data.table
#' @param bins 分箱数
#' @param cut_method "train" —— 用 train 的分位数切点，test 沿用同一套（默认）；
#'   "self" —— 每组各自分位（旧 CaliC.R 的写法）
#' @param truth 真实标签列名
#' @param prob 预测概率列名
#' @param group 分组列名
#' @return ggplot；attr(p, "linr")$data 为分箱后的 data.table
#' @export
ev_calib <- function(data, bins = 5, cut_method = c("train", "self"),
                     truth = "truth", prob = "prob.Yes", group = "group") {
  cut_method <- match.arg(cut_method)
  .check_cols(data, c(truth, prob))
  pv <- as.numeric(data[[prob]])
  .check_prob(pv, prob)
  df <- data.table::data.table(y = .as01(data[[truth]]), p = pv,
                               group = .grp(data, group))

  qs_train <- NULL
  if (cut_method == "train" && any(df$group == "train")) {
    qs_train <- stats::quantile(df[group == "train", p],
                                probs = seq(0, 1, length.out = bins + 1)[-c(1, bins + 1)],
                                names = FALSE)
  }

  out <- data.table::rbindlist(lapply(unique(df$group), function(g) {
    d <- df[group == g]
    qs <- if (is.null(qs_train)) {
      stats::quantile(d$p, probs = seq(0, 1, length.out = bins + 1)[-c(1, bins + 1)],
                      names = FALSE)
    } else qs_train
    d[, bin := cut(p, breaks = c(-Inf, qs, Inf),
                   labels = LETTERS[seq_len(bins)], include.lowest = TRUE)]
    d[, .(mean_pred = mean(p), mean_obs = mean(y), sd_obs = stats::sd(y), n = .N),
      by = bin][, group := g]
  }))
  out <- out[!is.na(bin) & n > 0]
  data.table::setorder(out, group, bin)
  out[, `:=`(lo = pmax(0, mean_obs - sd_obs / sqrt(n)),
             hi = pmin(1, mean_obs + sd_obs / sqrt(n)))]

  p <- ggplot2::ggplot(out, ggplot2::aes(x = mean_pred, y = mean_obs,
                                         colour = group, fill = group)) +
    ggplot2::geom_segment(x = 0, y = 0, xend = 1, yend = 1, linetype = 1,
                          linewidth = 1, colour = "#96999C") +
    ggplot2::geom_line(linewidth = 1) +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = lo, ymax = hi), linewidth = 1, width = 0.025) +
    ggplot2::geom_point(size = 3, colour = "#FFFFFF", shape = 21, alpha = 1, stroke = 1) +
    tune::coord_obs_pred() +
    ggplot2::scale_x_continuous(breaks = seq(0, 1, by = 0.25),
                                minor_breaks = seq(0, 1, by = 0.125),
                                sec.axis = ggplot2::dup_axis(labels = NULL, name = NULL)) +
    ggplot2::scale_y_continuous(breaks = seq(0, 1, by = 0.25),
                                minor_breaks = seq(0, 1, by = 0.125),
                                sec.axis = ggplot2::dup_axis(labels = NULL, name = NULL)) +
    ggplot2::scale_colour_manual(values = EV_PAL) +
    ggplot2::scale_fill_manual(values = EV_PAL) +
    ggplot2::labs(x = "Predicted Probability", y = "Actual Probability") +
    ggplot2::expand_limits(x = c(0, 1), y = c(0, 1)) +
    lin_theme +
    ggplot2::theme(legend.position = "none")
  attr(p, "linr") <- list(data = out)
  p
}

#' @title ev_dca
#' @description 决策曲线分析（DCA，二分类）；内部调用 dca_dt() 计算净获益
#' @param data data.frame / data.table
#' @param truth 真实标签列名
#' @param prob 预测概率列名
#' @param xlim 阈值范围
#' @param xby 阈值步长
#' @param smooth 是否 loess 平滑
#' @param loess.span 平滑跨度
#' @param boot bootstrap 次数（0=不算）；>0 时 net_benefit 增列 <prob>_lo/_hi 与 _dlo/_dhi
#' @return ggplot；attr(p, "linr")$net_benefit 为净获益 data.table
#' @export
ev_dca <- function(data, truth = "truth", prob = "prob.Yes",
                   xlim = c(0.001, 0.999), xby = 0.001,
                   smooth = TRUE, loess.span = 0.1, boot = 0) {
  .check_cols(data, c(truth, prob))
  y <- .as01(data[[truth]])
  pv <- as.numeric(data[[prob]])
  .check_prob(pv, prob)
  df <- data.frame(risk_p = y, prob = pv)
  pred <- dca_dt(df, outcome = "risk_p", predictors = "prob",
                 xstart = xlim[1], xstop = xlim[2], xby = xby,
                 smooth = smooth, loess.span = loess.span,
                 probability = TRUE, boot = boot)
  nb <- data.table::as.data.table(pred$net.benefit)
  p <- .dca_plot(nb, sm = "prob_sm")
  attr(p, "linr") <- list(net_benefit = nb)
  p
}

#' @title ev_dca_surv
#' @description 时间依赖 DCA（survival DCA）；内部调用 stdca_dt()
#' @param data data.frame / data.table
#' @param horizon 时间点（年）
#' @param time 生存时间列名（天）
#' @param status 生存状态列名（0/1）
#' @param points 风险评分列名
#' @param xlim 阈值范围
#' @param xby 阈值步长
#' @param smooth 是否 loess 平滑
#' @param loess.span 平滑跨度
#' @param cmprsk TRUE=竞争风险（status 编码 0=删失/1=事件/2=竞争事件），用 Aalen-Johansen CIF
#' @param probability points 是否已经是预测概率（默认 FALSE，用 Cox 转换 points→概率）
#' @param ipcw TRUE=条件逆概率删失加权（CIPCW）的稳健 NB
#' @return ggplot；attr(p, "linr")$net_benefit
#' @export
ev_dca_surv <- function(data, horizon = 1, time = "time", status = "Status",
                        points = "points", xlim = c(0.001, 0.999), xby = 0.001,
                        smooth = TRUE, loess.span = 0.1, cmprsk = FALSE,
                        probability = FALSE, ipcw = FALSE) {
  .check_cols(data, c(time, status, points))
  .need_survival()
  st <- if (isTRUE(cmprsk)) as.numeric(data[[status]]) else .as01(data[[status]])
  df <- data.frame(Status = st,
                   time = as.numeric(data[[time]]),
                   points = as.numeric(data[[points]]))
  pred <- stdca_dt(df, outcome = "Status", ttoutcome = "time",
                   timepoint = 365.25 * horizon, predictors = "points",
                   xstart = xlim[1], xstop = xlim[2], xby = xby,
                   smooth = smooth, loess.span = loess.span, probability = probability,
                   cmprsk = cmprsk, ipcw = ipcw)
  nb <- data.table::as.data.table(pred$net.benefit)
  p <- .dca_plot(nb, sm = "points_sm")
  attr(p, "linr") <- list(net_benefit = nb)
  p
}

#' @title ev_roc_dca
#' @description ROC + DCA 拼图（cowplot，ncol = 2）
#' @param data data.frame / data.table
#' @param truth 真实标签列名
#' @param prob 预测概率列名
#' @param group 分组列名
#' @param boot bootstrap 次数
#' @param seed 随机种子
#' @return cowplot 拼图对象
#' @export
ev_roc_dca <- function(data, truth = "truth", prob = "prob.Yes", group = "group",
                       boot = 10, seed = 2025) {
  p1 <- ev_roc(data, truth = truth, prob = prob, group = group, boot = boot, seed = seed)
  p2 <- ev_dca(data, truth = truth, prob = prob)
  cowplot::plot_grid(p1, p2, ncol = 2, align = "vh",
                     rel_heights = c(1, 1), rel_widths = c(1, 1))
}

#' @title ev_roc_dca_surv
#' @description 生存 ROC（timeROC）+ 时间依赖 DCA 拼图
#' @param data data.frame / data.table
#' @param horizon 时间点（年）
#' @param time 生存时间列名
#' @param status 生存状态列名
#' @param points 风险评分列名
#' @return cowplot 拼图对象
#' @export
ev_roc_dca_surv <- function(data, horizon = 1, time = "time",
                            status = "Status", points = "points") {
  p1 <- ev_roc_surv(data, method = "timeROC", horizons = horizon,
                    time = time, surv_status = status, points = points, boot = 0)
  p2 <- ev_dca_surv(data, horizon = horizon, time = time, status = status,
                    points = points)
  cowplot::plot_grid(p1, p2, ncol = 2, align = "vh",
                     rel_heights = c(1, 1), rel_widths = c(1, 1))
}
