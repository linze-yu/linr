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

#' @title 决策曲线分析（净获益，data.table 高性能版）
#'
#' @description
#' 与 [dca_df()] 同一定义（Vickers & Elkin 2006 的 net benefit），
#' 但用「排序 + 前缀和」一次算完所有阈值（O(N log N)），不再逐阈值循环。
#' 数值与 `dca_df()` 逐列一致（all.equal 通过）。
#'
#' @details
#' - 净获益：`NB(t) = TP(t)/n - FP(t)/n * t/(1-t)`，参考线 `all`（全部干预）和 `none`（= 0）。
#'   判为阳性的规则是**严格大于**：`p > t`。
#' - **`boot`**（>0 时）：行重抽样 bootstrap，在 `net.benefit` 追加点态 CI 列：
#'   - `<pred>_lo` / `<pred>_hi`：模型 NB 的 CI
#'   - `<pred>_dlo` / `<pred>_dhi`：**NB(模型) − NB(treat-all) 的差值的 CI**
#'     （Vickers 2023 建议报告的口径：不要拿模型的 CI 下界去跟 `all` 的曲线比）
#'   - `all_lo` / `all_hi`：treat-all 的 CI
#' - `harm`：每条曲线一个常数危害；`interventions.avoided` 的换算为
#'   `(NB − NB_all) * interventionper / (t/(1-t))`。
#' - `probability = FALSE` → logistic 回归把该列转成概率。
#' - 阈值 `>= 1` 自动剔除（`t/(1-t)=Inf`）并 warning。
#'
#' @param data data.frame / data.table
#' @param outcome 结局列名（0/1）
#' @param predictors 预测列名向量（多个模型）
#' @param xstart 阈值起点，默认 0.001
#' @param xstop 阈值终点，默认 0.999
#' @param xby 阈值步长，默认 0.001
#' @param probability predictors 是否已是概率（标量自动循环；FALSE 用 glm 转概率）
#' @param harm harm 向量（可选）
#' @param intervention 是否输出 `interventions.avoided`（兼容旧版结构）
#' @param interventionper 每多少人报一次「少干预」（默认 100）
#' @param smooth 是否 loess 平滑（默认 TRUE）
#' @param loess.span loess 跨度（默认 0.10）
#' @param boot bootstrap 次数（0 = 不算）；>0 时追加点态 CI 列
#' @param seed bootstrap 随机种子（默认 2025）
#' @param conf 置信水平（默认 0.95）
#'
#' @return `list`：`net.benefit`（data.table，列同 `dca_df()`，`boot>0` 时多 CI 列）、
#'   `interventions.avoided`、`N`、`predictors`（predictor / harm.applied / probability）、
#'   `interventions.avoided.per`
#'
#' @references
#' Vickers AJ, Elkin EB. Decision curve analysis: a novel method for evaluating prediction
#' models. Med Decis Making. 2006;26(6):565-574. doi:10.1177/0272989X06295361
#'
#' Vickers AJ, Cronin AM, Elkin EB, Gonen M. Extensions to decision curve analysis, a novel
#' method for evaluating diagnostic tests, prediction models and molecular markers.
#' BMC Med Inform Decis Mak. 2008;8:53. doi:10.1186/1472-6947-8-53
#'
#' Vickers AJ, Van Calster B, Steyerberg EW. Net benefit approaches to the evaluation of
#' prediction models, molecular markers, and diagnostic tests. BMJ. 2016;352:i6.
#' doi:10.1136/bmj.i6
#'
#' Van Calster B, Wynants L, Verbeek JFM, et al. Reporting and interpreting decision curve
#' analysis: a guide for investigators. Eur Urol. 2018;74(6):796-804.
#' doi:10.1016/j.eururo.2018.08.038
#'
#' Vickers AJ, Van Calster B, Wynants L, Steyerberg EW. Decision curve analysis: confidence
#' intervals and hypothesis testing for net benefit. Diagn Progn Res. 2023;7:11.
#' doi:10.1186/s41512-023-00148-y
#'
#' @seealso [dca_df()], [ev_dca()], [stdca_dt()]
#'
#' @examples
#' set.seed(1)
#' d <- data.frame(y = rbinom(500, 1, 0.3), p = runif(500))
#' r <- dca_dt(d, outcome = "y", predictors = "p", probability = TRUE,
#'             xby = 0.05, xstop = 0.6, smooth = FALSE, boot = 50)
#' head(r$net.benefit[, c("threshold", "all", "p", "p_lo", "p_hi")])
#'
#' @md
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
