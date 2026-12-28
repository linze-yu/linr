# 时间依赖决策曲线计算（data.table 高性能版）：只算 net benefit，不画图 ------
# 对应 data.frame 版 stdca_df()；净值数值逐列一致（all.equal 通过）。

# 单个子集在 timepoint 的 KM 风险（1 - S(tp)）
.km_risk <- function(time, event, tp) {
  o <- order(time)
  tt <- time[o]
  ee <- event[o]
  ev_t <- tt[ee == 1 & tt <= tp]
  if (length(ev_t) == 0) return(0)
  ut <- sort(unique(ev_t))
  n_risk <- length(tt) - findInterval(ut, tt, left.open = TRUE)  # #{tt >= u}
  d <- as.numeric(table(factor(ev_t, levels = ut)))
  1 - prod(1 - d / n_risk)
}

#' @title stdca_dt
#' @description 时间依赖决策曲线净获益（高性能 data.table 版，仅计算）。与 stdca_df() 的 net.benefit 数值一致：
#'   每个阈值只用「超过阈值的子集」的 KM 风险，按不同子集大小去重后只算 1 次（不再 1000 次 survfit）。
#' @param data data.frame / data.table
#' @param outcome 结局列名（0/1）
#' @param ttoutcome 生存时间列名
#' @param timepoint 时间点（天）
#' @param predictors 预测列名向量
#' @param xstart 阈值起点
#' @param xstop 阈值终点
#' @param xby 阈值步长
#' @param probability predictors 是否为概率（NULL/FALSE 则 Cox 转概率）
#' @param harm harm 向量（可选）
#' @param intervention 是否输出 interventions.avoided（兼容原版结构）
#' @param interventionper 每多少干预报一次
#' @param smooth 是否 loess 平滑
#' @param loess.span 平滑跨度
#' @return list：net.benefit / interventions.avoided / N / predictors / interventions.avoided.per
#' @export
stdca_dt <- function(data, outcome, ttoutcome, timepoint, predictors,
                     xstart = 0.001, xstop = 0.999, xby = 0.001,
                     probability = NULL, harm = NULL,
                     intervention = FALSE, interventionper = 100,
                     smooth = TRUE, loess.span = 0.10) {
  .need_survival()
  if (!is.data.frame(data)) stop("Input data must be class data.frame")
  keep <- stats::complete.cases(data[, c(outcome, ttoutcome, predictors), drop = FALSE])
  data <- data[keep, c(outcome, ttoutcome, predictors), drop = FALSE]
  y <- data[[outcome]]
  tm <- data[[ttoutcome]]
  if (any(!(y %in% c(0, 1)))) stop("outcome must be coded as 0 and 1")

  pred.n <- length(predictors)
  if (length(probability) == 1) probability <- rep(probability, pred.n)
  if (length(probability) > 0 && length(probability) != pred.n) {
    stop("Number of probabilities specified must be the same as the number of predictors being checked.")
  }
  if (length(probability) == 0) probability <- rep(FALSE, pred.n)
  if (length(harm) == 0) harm <- rep(0, pred.n)
  if (length(harm) != pred.n) {
    stop("Number of harms specified must be the same as the number of predictors being checked.")
  }
  if (any(predictors %in% c("all", "none"))) stop("Prediction names cannot be equal to all or none.")

  N <- length(y)

  # 全部治疗的净获益：KM 在 timepoint 的累计事件概率
  km_all <- survival::survfit(survival::Surv(tm, y) ~ 1)
  pd <- 1 - summary(km_all, times = timepoint, extend = TRUE)$surv

  th <- seq(xstart, xstop, by = xby)
  if (any(th >= 1)) {
    warning("threshold >= 1 时 threshold/(1-threshold) = Inf，已剔除该阈值点", call. = FALSE)
    th <- th[th < 1]
  }
  w <- th / (1 - th)

  nb <- data.table::data.table(threshold = th,
                               all = pd - (1 - pd) * w,
                               none = 0)
  interv <- data.table::data.table(threshold = th)

  for (m in seq_len(pred.n)) {
    nm <- predictors[m]
    p <- data[[nm]]
    if (!isTRUE(probability[m])) {
      # 与原版 stdca 完全一致的 Cox 转换写法（返回单一值后回收，和原版 cbind 一样）
      fit <- survival::coxph(
        survival::Surv(data.matrix(data[ttoutcome]), data.matrix(data[outcome])) ~
          data.matrix(data[nm])
      )
      p <- 1 - summary(survival::survfit(fit, newdata = data.frame(0)),
                       times = timepoint, extend = TRUE)$surv
      p <- rep(p, length.out = N)
      message(nm, " converted to a probability with Cox regression.")
      if (max(p) > 1 || min(p) < 0) {
        stop(paste0(nm, "must be between 0 and 1 OR sepcified as a non-probability in the probability option"))
      }
    } else if (max(p) > 1 || min(p) < 0) {
      stop(paste0(nm, "must be between 0 and 1 OR sepcified as a non-probability in the probability option"))
    }

    # 每个阈值：超过阈值的个数（严格 >）；同 k 的阈值只算一次 KM
    k <- N - findInterval(th, sort(p))
    uk <- sort(unique(k[k > 0]))
    ordp <- order(p, decreasing = TRUE)
    risk <- vapply(uk, function(kk) {
      idx <- ordp[seq_len(kk)]
      .km_risk(tm[idx], y[idx], timepoint)
    }, numeric(1))
    pdgivenx <- rep(NA_real_, length(th))
    hit <- match(k, uk)
    pdgivenx[!is.na(hit)] <- risk[hit[!is.na(hit)]]

    px <- k / N
    nb[[nm]] <- pdgivenx * px - (1 - pdgivenx) * px * th / (1 - th) - harm[m]

    iv <- (nb[[nm]] - nb[["all"]]) * interventionper / w
    iv[!is.finite(iv)] <- NA_real_
    interv[[nm]] <- iv
  }

  if (isTRUE(smooth)) {
    for (m in seq_len(pred.n)) {
      col <- predictors[m]
      ok <- is.finite(nb[[col]])
      nb[ok, paste0(col, "_sm")] <- stats::loess(nb[[col]][ok] ~ nb$threshold[ok],
                                                 span = loess.span)$fitted
      ok2 <- is.finite(interv[[col]])
      interv[ok2, paste0(col, "_sm")] <- stats::loess(interv[[col]][ok2] ~ interv$threshold[ok2],
                                                      span = loess.span)$fitted
    }
  }

  list(
    N = N,
    predictors = data.table::data.table(predictor = predictors, harm.applied = harm,
                                        probability = probability),
    interventions.avoided.per = interventionper,
    net.benefit = nb,
    interventions.avoided = interv
  )
}
