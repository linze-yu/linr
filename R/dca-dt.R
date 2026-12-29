# 决策曲线计算（data.table 高性能版）：只算 net benefit，不画图 ------------
# 对应 data.frame 版 dca_df()；净值数值逐列一致（all.equal 通过）。

# 单个预测向量在阈值网格上的净获益（bootstrap 复用）
.nb_vec <- function(p, y, th, w) {
  N <- length(y)
  o <- order(p, decreasing = TRUE)
  n_ge <- N - findInterval(th, sort(p), left.open = TRUE)
  cs <- c(0, cumsum(y[o]))
  TPv <- cs[n_ge + 1L]
  FPv <- n_ge - TPv
  TPv / N - (FPv / N) * w
}

#' @title dca_dt
#' @description 决策曲线净获益（高性能 data.table 版，仅计算）。与 dca_df() 的 net.benefit 数值一致，
#'   但去掉逐阈值循环：排序 + 前缀和一次算完所有阈值。
#' @param data data.frame / data.table
#' @param outcome 结局列名（0/1）
#' @param predictors 预测列名向量
#' @param xstart 阈值起点
#' @param xstop 阈值终点
#' @param xby 阈值步长
#' @param probability predictors 是否为概率（标量自动循环；FALSE 则 glm 转概率）
#' @param harm harm 向量（可选）
#' @param intervention 是否输出 interventions.avoided（兼容原版返回值结构）
#' @param interventionper 每多少干预报一次
#' @param smooth 是否 loess 平滑
#' @param loess.span 平滑跨度
#' @param boot bootstrap 次数（0=不算）；>0 时在 net.benefit 里追加点态 CI 列：<pred>_lo/_hi、<pred>_dlo/_dhi（模型−all 的差）、all_lo/_hi
#' @param seed bootstrap 随机种子
#' @param conf 置信水平（默认 0.95）
#' @return list：net.benefit / interventions.avoided / N / predictors / interventions.avoided.per
#' @export
dca_dt <- function(data, outcome, predictors, xstart = 0.001, xstop = 0.999,
                   xby = 0.001, probability = TRUE, harm = NULL,
                   intervention = FALSE, interventionper = 100,
                   smooth = TRUE, loess.span = 0.10,
                   boot = 0, seed = 2025, conf = 0.95) {
  if (!is.data.frame(data)) stop("Input data must be class data.frame")
  keep <- stats::complete.cases(data[, c(outcome, predictors), drop = FALSE])
  data <- data[keep, c(outcome, predictors), drop = FALSE]
  y <- data[[outcome]]
  if (is.null(y) || length(y) == 0) stop("outcome 列不存在或无完整观测")
  if (max(y) > 1 || min(y) < 0) stop("outcome cannot be less than 0 or greater than 1")

  pred.n <- length(predictors)
  if (length(probability) == 1) probability <- rep(probability, pred.n)
  if (length(probability) != pred.n) {
    stop("Number of probabilities specified must be the same as the number of predictors being checked.")
  }
  if (length(harm) == 0) harm <- rep(0, pred.n)
  if (length(harm) != pred.n) {
    stop("Number of harms specified must be the same as the number of predictors being checked.")
  }
  if (any(predictors %in% c("all", "none"))) stop("Prediction names cannot be equal to all or none.")

  # 阈值网格（t >= 1 时 w = t/(1-t) = Inf，剔除）
  th <- seq(xstart, xstop, by = xby)
  if (any(th >= 1)) {
    warning("threshold >= 1 时 w = t/(1-t) = Inf，已剔除该阈值点", call. = FALSE)
    th <- th[th < 1]
  }
  w <- th / (1 - th)
  N <- length(y)
  ev <- sum(y)
  ev_rate <- ev / N

  nb <- data.table::data.table(
    threshold = th,
    all = ev_rate - (1 - ev_rate) * w,
    none = 0, w = w
  )
  interv <- data.table::data.table(threshold = th)

  plist <- vector("list", pred.n)
  for (m in seq_len(pred.n)) {
    nm <- predictors[m]
    p <- data[[nm]]
    if (isTRUE(probability[m])) {
      if (max(p) > 1 || min(p) < 0) {
        stop(paste(nm, "must be between 0 and 1 OR sepcified as a non-probability in the probability option"))
      }
    } else {
      fit <- stats::glm(y ~ p, family = stats::binomial("logit"))
      p <- stats::fitted(fit)
      message(nm, " converted to a probability with logistic regression.")
    }

    plist[[m]] <- p

    # 排序 + 前缀和：n_ge = #{p >= t}；TP = 前 n_ge 个（按 p 降序）里的事件数
    o <- order(p, decreasing = TRUE)
    n_ge <- N - findInterval(th, sort(p), left.open = TRUE)
    cs <- c(0, cumsum(y[o]))
    TPv <- cs[n_ge + 1L]
    FPv <- n_ge - TPv
    FNv <- ev - TPv
    TNv <- (N - ev) - FPv

    # 与原版列顺序一致：threshold, all, none, w, TP, FP, TN, FN, 4 个 rate
    # 变量名加 v 后缀，避免 data.table 里列名 TP 遮蔽局部变量（多 predictor 时不更新）
    nb[, `:=`(TP = TPv, FP = FPv, TN = TNv, FN = FNv,
              TP_rate = TPv / N, FP_rate = FPv / N, TN_rate = TNv / N, FN_rate = FNv / N)]

    nb[[nm]] <- TPv / N - (FPv / N) * w - harm[m]
    nb[[paste0(nm, "_N")]] <- (TPv / N) * ev_rate - (FNv / N) * (1 - ev_rate) * w - harm[m]

    iv <- (nb[[nm]] - nb[["all"]]) * interventionper / w
    iv[!is.finite(iv)] <- NA_real_
    interv[[nm]] <- iv
    iv <- (nb[[paste0(nm, "_N")]] - nb[["all"]]) * interventionper / w
    iv[!is.finite(iv)] <- NA_real_
    interv[[paste0(nm, "_N")]] <- iv
  }

  # bootstrap 点态置信区间（可选）
  if (boot > 0) {
    B <- as.integer(boot)
    set.seed(seed)
    ql <- (1 - conf) / 2
    qh <- 1 - ql
    allb <- matrix(NA_real_, B, length(th))
    bmat <- lapply(seq_len(pred.n), function(i) matrix(NA_real_, B, length(th)))
    for (bb in seq_len(B)) {
      ii <- sample.int(N, N, replace = TRUE)
      yb <- y[ii]
      eb <- mean(yb)
      allb[bb, ] <- eb - (1 - eb) * w
      for (m in seq_len(pred.n)) {
        bmat[[m]][bb, ] <- .nb_vec(plist[[m]][ii], yb, th, w) - harm[m]
      }
    }
    qfun <- function(x) stats::quantile(x, probs = c(ql, qh), names = FALSE)
    for (m in seq_len(pred.n)) {
      nm <- predictors[m]
      qv <- apply(bmat[[m]], 2, qfun)
      nb[[paste0(nm, "_lo")]] <- qv[1, ]
      nb[[paste0(nm, "_hi")]] <- qv[2, ]
      dv <- apply(bmat[[m]] - allb, 2, qfun)
      nb[[paste0(nm, "_dlo")]] <- dv[1, ]
      nb[[paste0(nm, "_dhi")]] <- dv[2, ]
    }
    qa <- apply(allb, 2, qfun)
    nb[["all_lo"]] <- qa[1, ]
    nb[["all_hi"]] <- qa[2, ]
  }

  if (isTRUE(smooth)) {
    for (m in seq_len(pred.n)) {
      for (suf in c("", "_N")) {
        col <- paste0(predictors[m], suf)
        ok <- is.finite(nb[[col]])
        nb[ok, paste0(col, "_sm")] <- stats::loess(nb[[col]][ok] ~ nb$threshold[ok],
                                                   span = loess.span)$fitted
        ok2 <- is.finite(interv[[col]])
        interv[ok2, paste0(col, "_sm")] <- stats::loess(interv[[col]][ok2] ~ interv$threshold[ok2],
                                                        span = loess.span)$fitted
      }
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
