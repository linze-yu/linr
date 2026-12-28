# linr 评估绘图族：判别能力（ROC 家族） ---------------------------------------

#' @title ev_roc
#' @description ROC 曲线：分组曲线 + bootstrap 置信带 + AUC 标注
#' @param data data.frame / data.table
#' @param truth 真实标签列名（Yes/No、0/1 均可）
#' @param prob 预测概率列名（0-1）
#' @param group 分组列名（如 "group" 的 train/test）；缺列或 NULL 时为单组 "All"
#' @param boot bootstrap 次数（0 = 不画置信带）
#' @param seed 随机种子
#' @param pal 颜色向量
#' @return ggplot；attr(p, "linr")$curve / $auc 为底层 data.table
#' @export
ev_roc <- function(data, truth = "truth", prob = "prob.Yes", group = "group",
                   boot = 10, seed = 2025, pal = EV_PAL) {
  .check_cols(data, c(truth, prob))
  pv <- as.numeric(data[[prob]])
  .check_prob(pv, prob)
  df <- data.table::data.table(
    y = .tf(.as01(data[[truth]])),
    p = pv,
    group = .grp(data, group)
  )

  grps <- unique(df$group)
  curves <- data.table::rbindlist(lapply(grps, function(g) {
    cbind(.roc_curve(df[group == g, y], df[group == g, p]), group = g)
  }))
  aucs <- data.table::rbindlist(lapply(grps, function(g) {
    data.table::data.table(group = g, auc = .roc_auc(df[group == g, y], df[group == g, p]))
  }))

  boot_area <- NULL
  if (boot > 0) {
    set.seed(seed)
    boot_area <- data.table::rbindlist(lapply(grps, function(g) {
      d <- df[group == g]
      n <- nrow(d)
      one <- lapply(seq_len(boot), function(i) {
        idx <- sample.int(n, n, replace = TRUE)
        if (length(unique(d$y[idx])) < 2) return(NULL)
        cc <- .roc_curve(d$y[idx], d$p[idx])
        cc[, specificity := round(specificity, 1)]
        cc[, .(low = min(sensitivity), high = max(sensitivity)), by = specificity]
      })
      bs <- data.table::rbindlist(one)
      bs <- bs[, .(low = min(low), high = max(high)), by = specificity]
      bs[, group := g]
      bs
    }))
  }

  # AUC 文字（两组：trAUC / teAUC / difAUC；其它：逐组）
  lab <- if (nrow(aucs) == 2) {
    nm <- ifelse(aucs$group == "train", "tr", ifelse(aucs$group == "test", "te", aucs$group))
    c(paste0(nm, "AUC=", round(aucs$auc, 4)),
      paste0("difAUC=", round(aucs$auc[1] - aucs$auc[2], 4)))
  } else if (nrow(aucs) == 1) {
    paste0("AUC=", round(aucs$auc, 4))
  } else {
    paste0(aucs$group, "AUC=", round(aucs$auc, 4))
  }
  ypos <- 0.33 - (seq_along(lab) - 1) * 0.10

  p <- ggplot2::ggplot(curves, ggplot2::aes(x = 1 - specificity,
                                            colour = group, fill = group)) +
    ggplot2::geom_abline(linetype = 1, linewidth = 1, colour = "#96999C") +
    (if (!is.null(boot_area)) {
      ggplot2::geom_ribbon(data = boot_area, ggplot2::aes(ymin = low, ymax = high),
                           colour = NA, alpha = 0.2)
    }) +
    ggplot2::geom_path(ggplot2::aes(y = sensitivity), linewidth = 1) +
    ggplot2::annotate("point", x = 0, y = 1, size = 1.25, shape = 22,
                      stroke = 0.5, colour = "#FFFFFF", fill = "#0057E4") +
    ggplot2::annotate("text", x = 0.73, y = ypos, label = lab,
                      size = 8, colour = "#0057E4") +
    tune::coord_obs_pred() +
    ggplot2::scale_x_continuous(sec.axis = ggplot2::dup_axis(labels = NULL, name = NULL)) +
    ggplot2::scale_y_continuous(sec.axis = ggplot2::dup_axis(labels = NULL, name = NULL)) +
    ggplot2::scale_colour_manual(values = pal) +
    ggplot2::scale_fill_manual(values = pal) +
    ggplot2::labs(x = "(1 - Specificity)FPR", y = "(Sensitivity)TPR") +
    lin_theme +
    ggplot2::theme(legend.position = "none")
  attr(p, "linr") <- list(curve = curves, auc = aucs)
  p
}

#' @title ev_roc_multi
#' @description 多指标 ROC（如 1Y / 3Y / 5Y 三列预测概率）
#' @param data data.frame / data.table
#' @param probs 预测概率列名向量
#' @param labels 图例标签（默认取 probs）
#' @param truth 真实标签列名
#' @param pal 颜色向量
#' @return ggplot；attr(p, "linr")$curve / $auc
#' @export
ev_roc_multi <- function(data, probs = c("prob.1Y", "prob.3Y", "prob.5Y"),
                         labels = NULL, truth = "truth", pal = EV_PAL) {
  .check_cols(data, c(truth, probs))
  y <- .tf(.as01(data[[truth]]))
  lab <- if (is.null(labels)) probs else labels
  cc <- data.table::rbindlist(lapply(seq_along(probs), function(i) {
    pv <- as.numeric(data[[probs[i]]])
    .check_prob(pv, probs[i])
    cbind(.roc_curve(y, pv), .level = lab[i], auc = .roc_auc(y, pv))
  }))
  aucs <- cc[, .(auc = auc[1]), by = .level]
  ypos <- 0.33 - (seq_len(nrow(aucs)) - 1) * 0.10

  p <- ggplot2::ggplot(cc, ggplot2::aes(x = 1 - specificity, colour = .level, fill = .level)) +
    ggplot2::geom_abline(linetype = 1, linewidth = 1, colour = "#96999C") +
    ggplot2::geom_path(ggplot2::aes(y = sensitivity), linewidth = 1) +
    ggplot2::annotate("point", x = 0, y = 1, size = 1.25, shape = 22,
                      stroke = 0.5, colour = "#FFFFFF", fill = "#0057E4") +
    ggplot2::annotate("text", x = 0.70, y = ypos,
                      label = paste0(aucs$.level, " AUC=", round(aucs$auc, 4)),
                      size = 8, colour = "#0057E4") +
    tune::coord_obs_pred() +
    ggplot2::scale_x_continuous(sec.axis = ggplot2::dup_axis(labels = NULL, name = NULL)) +
    ggplot2::scale_y_continuous(sec.axis = ggplot2::dup_axis(labels = NULL, name = NULL)) +
    ggplot2::scale_colour_manual(values = pal) +
    ggplot2::scale_fill_manual(values = pal) +
    ggplot2::labs(x = "(1 - Specificity)FPR", y = "(Sensitivity)TPR") +
    lin_theme +
    ggplot2::theme(legend.position = "none")
  attr(p, "linr") <- list(curve = cc, auc = aucs)
  p
}

#' @title ev_roc_surv
#' @description 生存资料的时点 ROC：两种口径
#'   method = "prob" —— 已有各时点二分类概率列（Y1/Y3/Y5）+ 时点状态列（status）
#'   method = "timeROC" —— 用 time + Status(0/1) + 风险评分 points，timeROC 包
#' @param data data.frame / data.table
#' @param method "prob" 或 "timeROC"
#' @param horizons 时间点（年）
#' @param prob_cols method="prob" 时的概率列名（默认 Y1/Y3/Y5）
#' @param status method="prob" 时的时点状态列名
#' @param time 生存时间列名（天）
#' @param surv_status 生存状态列名（0/1）
#' @param points 风险评分列名
#' @param boot bootstrap 次数
#' @param seed 随机种子
#' @return ggplot；attr(p, "linr")$auc
#' @export
ev_roc_surv <- function(data, method = c("prob", "timeROC"), horizons = c(1, 3, 5),
                        prob_cols = NULL, status = "status",
                        time = "time", surv_status = "Status", points = "points",
                        boot = 10, seed = 2025) {
  method <- match.arg(method)
  labs <- paste0(horizons, "Y")

  if (method == "prob") {
    if (is.null(prob_cols)) prob_cols <- paste0("Y", horizons)
    .check_cols(data, c(status, prob_cols))
    y <- .tf(.as01(data[[status]]))
    cc <- data.table::rbindlist(lapply(seq_along(prob_cols), function(j) {
      pv <- as.numeric(data[[prob_cols[j]]])
      cbind(.roc_curve(y, pv), group = labs[j])
    }))
    aucs <- data.table::rbindlist(lapply(seq_along(prob_cols), function(j) {
      data.table::data.table(group = labs[j],
                             auc = .roc_auc(y, as.numeric(data[[prob_cols[j]]])))
    }))

    boot_area <- NULL
    if (boot > 0) {
      set.seed(seed)
      n <- nrow(data)
      boot_area <- data.table::rbindlist(lapply(seq_len(boot), function(i) {
        idx <- sample.int(n, n, replace = TRUE)
        if (length(unique(y[idx])) < 2) return(NULL)
        data.table::rbindlist(lapply(seq_along(prob_cols), function(j) {
          ccl <- .roc_curve(y[idx], as.numeric(data[[prob_cols[j]]])[idx])
          ccl[, specificity := round(specificity, 1)]
          ccl[, .(low = min(sensitivity), high = max(sensitivity)), by = specificity][
            , group := labs[j]]
        }))
      }))
      boot_area <- boot_area[, .(low = min(low), high = max(high)),
                             by = .(group, specificity)]
    }

    tlab <- paste0(labs, "AUC=", round(aucs$auc, 4))
    tlab <- c(tlab, paste0("mAUC=", round(mean(aucs$auc), 4)))
    ypos <- 0.40 - (seq_along(tlab) - 1) * 0.10

    p <- ggplot2::ggplot(cc, ggplot2::aes(x = 1 - specificity, colour = group, fill = group)) +
      ggplot2::geom_abline(linetype = 1, linewidth = 1, colour = "#96999C") +
      (if (!is.null(boot_area)) {
        ggplot2::geom_ribbon(data = boot_area, ggplot2::aes(ymin = low, ymax = high),
                             colour = NA, alpha = 0.2)
      }) +
      ggplot2::geom_path(ggplot2::aes(y = sensitivity), linewidth = 1) +
      ggplot2::annotate("point", x = 0, y = 1, size = 1.25, shape = 22,
                        stroke = 0.5, colour = "#FFFFFF", fill = "#0057E4") +
      ggplot2::annotate("text", x = 0.70, y = ypos, label = tlab,
                        size = 8, colour = "#0057E4") +
      tune::coord_obs_pred() +
      ggplot2::scale_x_continuous(sec.axis = ggplot2::dup_axis(labels = NULL, name = NULL)) +
      ggplot2::scale_y_continuous(sec.axis = ggplot2::dup_axis(labels = NULL, name = NULL)) +
      ggplot2::scale_colour_manual(values = EV_PAL) +
      ggplot2::scale_fill_manual(values = EV_PAL) +
      ggplot2::labs(x = "(1 - Specificity)FPR", y = "(Sensitivity)TPR") +
      lin_theme
    attr(p, "linr") <- list(curve = cc, auc = aucs)
    return(p)
  }

  # method == "timeROC"
  .check_cols(data, c(time, surv_status, points))
  .need_survival()
  tt <- 365.25 * horizons
  res <- timeROC::timeROC(
    T = data[[time]], delta = .as01(data[[surv_status]]),
    marker = as.numeric(data[[points]]), cause = 1,
    weighting = "marginal", times = tt, iid = TRUE
  )
  dat <- data.table::data.table(
    fpr = as.numeric(res$FP), tpr = as.numeric(res$TP),
    time = rep(labs, each = nrow(res$TP))
  )
  dat[, time := factor(time, levels = labs, ordered = TRUE)]
  auc <- as.numeric(res$AUC)

  p <- ggplot2::ggplot(dat, ggplot2::aes(x = fpr, y = tpr, colour = time, fill = time)) +
    ggplot2::geom_abline(linetype = 1, linewidth = 1, colour = "#96999C") +
    ggplot2::geom_path(linewidth = 1) +
    ggplot2::annotate("point", x = 0, y = 1, size = 1.5, shape = 22,
                      stroke = 0.5, colour = "#FFFFFF", fill = "#0057E4") +
    ggplot2::annotate("text", x = 0.70, y = 0.30 - (seq_along(labs) - 1) * 0.10,
                      label = paste0(labs, "-AUC=", round(auc, 4)),
                      size = 8, colour = "#0057E4") +
    tune::coord_obs_pred() +
    ggplot2::scale_x_continuous(sec.axis = ggplot2::dup_axis(labels = NULL, name = NULL)) +
    ggplot2::scale_y_continuous(sec.axis = ggplot2::dup_axis(labels = NULL, name = NULL)) +
    ggplot2::scale_colour_manual(values = c("#6395EC", "#E34F33", "#6CA984")) +
    ggplot2::scale_fill_manual(values = c("#6395EC", "#E34F33", "#6CA984")) +
    ggplot2::labs(x = "(1 - Specificity)FPR", y = "(Sensitivity)TPR") +
    lin_theme
  attr(p, "linr") <- list(auc = data.table::data.table(group = labs, auc = auc))
  p
}

#' @title ev_auc_time
#' @description 时间依赖 AUC 曲线（timeROC）：各时点 AUC vs 年
#' @param data data.frame / data.table
#' @param times 时间点（年）
#' @param time 生存时间列名（天）
#' @param status 生存状态列名（0/1）
#' @param points 风险评分列名
#' @param group 分组列名（train/test）；缺列时为单组
#' @return ggplot；attr(p, "linr")$auc 为底层 data.table
#' @export
ev_auc_time <- function(data, times = seq(0.5, 16, by = 0.5),
                        time = "time", status = "Status", points = "points",
                        group = "group") {
  .check_cols(data, c(time, status, points))
  .need_survival()
  df <- data.table::data.table(
    time = as.numeric(data[[time]]),
    status = .as01(data[[status]]),
    points = as.numeric(data[[points]]),
    group = .grp(data, group)
  )
  tt <- times * 365.25
  auc <- data.table::rbindlist(lapply(unique(df$group), function(g) {
    d <- df[group == g]
    r <- timeROC::timeROC(T = d$time, delta = d$status, marker = d$points,
                          cause = 1, weighting = "marginal", times = tt, iid = FALSE)
    data.table::data.table(year = times, auc = as.numeric(r$AUC), group = g)
  }))

  p <- ggplot2::ggplot(auc, ggplot2::aes(x = year, y = auc, colour = group, fill = group)) +
    ggplot2::geom_line(linewidth = 0.5) +
    ggplot2::geom_point(shape = 21, size = 2, alpha = 0.5, stroke = 0.5) +
    ggplot2::scale_x_continuous(breaks = seq(0, max(times), by = 2),
                                minor_breaks = seq(0, max(times), by = 1),
                                sec.axis = ggplot2::dup_axis(labels = NULL, name = NULL)) +
    ggplot2::scale_y_continuous(breaks = seq(0, 1, by = 0.1),
                                minor_breaks = seq(0, 1, by = 0.05),
                                sec.axis = ggplot2::dup_axis(labels = NULL, name = NULL)) +
    ggplot2::scale_colour_manual(values = EV_PAL) +
    ggplot2::scale_fill_manual(values = EV_PAL) +
    ggplot2::labs(x = "year", y = "AUC") +
    lin_theme +
    ggplot2::theme(aspect.ratio = 5 / 7)
  attr(p, "linr") <- list(auc = auc)
  p
}

#' @title ev_cost
#' @description 成本归一化 ROC（cost-normalized ROC）
#' @param data data.frame / data.table
#' @param cost10 假阳性成本（实际为 1、模型判 1）
#' @param cost01 假阴性成本（实际为 0、模型判 1）
#' @param truth 真实标签列名
#' @param prob 预测概率列名
#' @param group 分组列名
#' @return ggplot；attr(p, "linr")$curve
#' @export
ev_cost <- function(data, cost10 = 1, cost01 = 1,
                    truth = "truth", prob = "prob.Yes", group = "group") {
  .check_cols(data, c(truth, prob))
  pv <- as.numeric(data[[prob]])
  .check_prob(pv, prob)
  df <- data.table::data.table(y = .tf(.as01(data[[truth]])), p = pv,
                               group = .grp(data, group))

  cc <- data.table::rbindlist(lapply(unique(df$group), function(g) {
    d <- df[group == g]
    prev <- mean(d$y == 1)
    r <- .roc_curve(d$y, d$p)
    r[, cost_norm := (sensitivity * (1 - prev) * cost10 +
                        (1 - specificity) * prev * cost01) /
        (prev * cost01 + (1 - prev) * cost10)]
    r[, group := g]
    r
  }))

  p <- ggplot2::ggplot(cc, ggplot2::aes(x = sensitivity, colour = group, fill = group)) +
    ggplot2::geom_path(ggplot2::aes(y = cost_norm), linewidth = 1) +
    tune::coord_obs_pred() +
    ggplot2::scale_x_continuous(sec.axis = ggplot2::dup_axis(labels = NULL, name = NULL)) +
    ggplot2::scale_y_continuous(sec.axis = ggplot2::dup_axis(labels = NULL, name = NULL)) +
    ggplot2::scale_colour_manual(values = EV_PAL) +
    ggplot2::scale_fill_manual(values = EV_PAL) +
    ggplot2::labs(x = "Sensitivity", y = "Normalized Cost") +
    lin_theme +
    ggplot2::theme(legend.position = "none")
  attr(p, "linr") <- list(curve = cc)
  p
}

#' @title ev_cic
#' @description 临床影响曲线（Clinical Impact Curve）；数据由 cic_dt() 计算
#' @param data data.frame / data.table
#' @param thresholds 阈值向量
#' @param truth 真实标签列名
#' @param prob 预测概率列名
#' @param per 换算到目标人群规模（默认 1000）；NULL = 原始计数
#' @param ge 阈值比较：TRUE（默认）= `p >= t`；FALSE = `p > t`（旧 CIC.R 口径）
#' @return ggplot；attr(p, "linr")$data 为底层 data.table
#' @export
ev_cic <- function(data, thresholds = seq(0.001, 0.999, by = 0.001),
                   truth = "truth", prob = "prob.Yes", per = 1000, ge = TRUE) {
  d <- cic_dt(data, outcome = truth, predictor = prob, thresholds = thresholds,
              per = per, ge = ge)

  ymax <- max(d$high_risk)
  by_y <- if (ymax > 0) round(ymax / 5) else 1
  if (by_y < 1) by_y <- 1

  p <- ggplot2::ggplot(d, ggplot2::aes(x = threshold)) +
    ggplot2::geom_smooth(ggplot2::aes(y = high_risk), method = "loess", span = 0.1,
                         colour = "#D85A7B", linewidth = 1, linetype = 1) +
    ggplot2::geom_smooth(ggplot2::aes(y = high_risk_event), method = "loess", span = 0.1,
                         colour = "#002FA7", linewidth = 1, linetype = 1) +
    ggplot2::scale_x_continuous(breaks = seq(0, 1, by = 0.2),
                                minor_breaks = seq(0, 1, by = 0.1),
                                sec.axis = ggplot2::dup_axis(labels = NULL, name = NULL)) +
    ggplot2::scale_y_continuous(breaks = seq(0, ymax, by = by_y),
                                minor_breaks = seq(0, ymax, by = by_y / 2),
                                sec.axis = ggplot2::dup_axis(labels = NULL, name = NULL)) +
    ggplot2::labs(x = "High Risk Threshold",
                  y = if (is.null(per)) "Number High Risk" else paste0("Number High Risk (per ", per, ")")) +
    lin_theme +
    ggplot2::theme(legend.position = "none", aspect.ratio = 5 / 7)
  attr(p, "linr") <- list(data = d)
  p
}
