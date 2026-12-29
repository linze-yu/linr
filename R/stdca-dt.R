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

# 竞争风险：Aalen-Johansen 累积发生率（cause 1；status 0=删失, 1=事件, 2=竞争事件）
.cif1_risk <- function(time, status, tp) {
  if (length(time) == 0) return(NA_real_)
  if (length(time) == 1) return(as.numeric(status[1] == 1 && time[1] <= tp))  # AJ 在 n=1 时失效
  f <- factor(status, levels = c(0, 1, 2))
  sf <- survival::survfit(survival::Surv(time, f) ~ 1)
  ps <- tryCatch(summary(sf, times = tp, extend = TRUE)$pstate,
                 error = function(e) NULL)
  if (is.null(ps)) return(NA_real_)
  as.numeric(ps[1, "1"])
}

# 条件 IPCW(cIPCW)权重：Cox 删失模型（censoring=event），左极限 Ĝ(T̃−|X)
# 返回 list(we=事件权重, wh=到 τ 仍无事件权重)
.cipcw_weights <- function(tm, y, covars, timepoint, min_prob = 0.02) {
  n <- length(tm)
  d <- cbind(data.frame(.time = tm, .cens = as.integer(y == 0)), covars)
  f <- stats::reformulate(names(covars), response = "survival::Surv(.time, .cens)")
  fit <- survival::coxph(f, data = d)
  bh <- survival::basehaz(fit, centered = FALSE)
  lp <- stats::predict(fit, newdata = d, type = "lp", reference = "zero")
  h0 <- function(tt) {
    i <- findInterval(tt, bh$time, left.open = TRUE)
    h <- rep(0, length(tt)); j <- i > 0
    h[j] <- bh$hazard[i[j]]
    h
  }
  G <- function(tt) exp(-h0(tt) * exp(lp))
  Ge <- pmax(G(tm), min_prob)
  Gh <- pmax(G(rep(timepoint, n)), min_prob)
  ev <- (y == 1) & (tm <= timepoint)
  hz <- tm > timepoint
  list(we = ifelse(ev, 1 / Ge, 0), wh = ifelse(hz, 1 / Gh, 0))
}

#' @title 时间依赖决策曲线分析（data.table 高性能版）
#'
#' @description
#' 与 [stdca_df()] 同一套生存 DCA 定义（Vickers 等 2008 的时间点扩展），
#' 但按「阈值切出来的子集大小」去重：同一个 k 只估 1 次 KM，再按阈值映射回去
#' （原来 1000 个阈值就要 1000 次 `survfit`）。
#'
#' 支持三种生存风险估计：
#' - `cmprsk = FALSE, ipcw = FALSE`：**Kaplan–Meier**（默认）
#' - `cmprsk = TRUE`：**Aalen–Johansen** 累积发生率（竞争风险）
#' - `ipcw = TRUE`：**CIPCW** 加权（信息性删失下的稳健 NB）
#'
#' @details
#' - 阈值 t：把 `p > t` 的人挑出来（x=1），估该子集到 τ 的风险 `p̂`，则
#'   `NB(t) = p̂·P(x=1) − (1−p̂)·P(x=1)·t/(1−t)`；`all` 线用全体。
#' - **`cmprsk = TRUE`**：`outcome` 编码 `0` 删失 / `1` 事件 / `2` 竞争事件；
#'   用 `survfit(Surv(time, factor(status)) ~ 1)` 的 Aalen–Johansen 的 `pstate[, "1"]`
#'   作为风险（等价 `cmprsk::cuminc`，两版 max|Δ| = 0）。只支持 `probability = TRUE`。
#' - **`ipcw = TRUE`**（Farahmand 2026，arXiv:2611.21953）：
#'   用 Cox 删失模型估 `Ĝ(u | X) = P(C > u | X)`（删失当事件；协变量 = `ipcw_vars`，
#'   默认用 `predictors`），事件权重 `W = 1/Ĝ(T̃− | X)`，τ 时仍无事件用
#'   `1/Ĝ(τ | X)`，τ 前删失 = 0。按论文 Eq.1-3：
#'   `Prev = A/D`，`Se = B/A`，`Sp = C/Dneg`，
#'   `NB = Prev·Se − (1−Prev)(1−Sp)·t/(1−t)`，
#'   其中 `A = Σ事件W`，`D = Σ事件W + Σ存活W'`，`B = Σ事件&(p>t) W`，
#'   `C = Σ存活&(p≤t) W'`。`nb$all` 同步改用同一套权重的 `Prev − (1−Prev)·t/(1−t)`。
#'   Ĝ 下限截断 `ipcw_minprob`（默认 0.02，≈ 权重上限 50）。
#' - **`harm`**：每条曲线减一个常数；`interventions.avoided` 的换算同 `dca_df()`。
#' - `probability = FALSE`：Cox 把预测列转成 τ 时刻的预测概率（逐患者，非全体同值）；
#'   `cmprsk = TRUE` 时禁止（须给概率）。
#' - 数值与 `stdca_df()` 的 KM 路径一致。
#'
#' @param data data.frame / data.table
#' @param outcome 结局列名（0/1；`cmprsk=TRUE` 时 0/1/2）
#' @param ttoutcome 生存时间列名
#' @param timepoint 时间点 τ（与时间同单位，如天）
#' @param predictors 预测列名向量（多个模型）
#' @param xstart 阈值起点，默认 0.001
#' @param xstop 阈值终点，默认 0.999
#' @param xby 阈值步长，默认 0.001
#' @param probability predictors 是否已是概率（NULL/FALSE → Cox 转概率）
#' @param harm harm 向量（可选）
#' @param intervention 是否输出 `interventions.avoided`
#' @param interventionper 每多少人报一次「少干预」（默认 100）
#' @param smooth 是否 loess 平滑（默认 TRUE）
#' @param loess.span loess 跨度（默认 0.10）
#' @param cmprsk TRUE = 竞争风险（outcome 0=删失/1=事件/2=竞争事件），用 Aalen–Johansen
#'   CIF 代替 KM（Vickers 2008 扩展）
#' @param ipcw TRUE = 条件逆概率删失加权（CIPCW）稳健 NB：Cox 删失模型 + 加权 Prev/Se/Sp，
#'   抗信息性删失（Farahmand 2026）
#' @param ipcw_vars 删失模型协变量列名（默认 NULL → 用 predictors）
#' @param ipcw_minprob 删失概率 Ĝ 的下限截断（默认 0.02，即权重上限 50）
#'
#' @return `list`：`net.benefit`（data.table：threshold / all / none / w / 各 predictor 的
#'   NB、`_sm`）、`interventions.avoided`、`N`、`predictors`、`interventions.avoided.per`
#'
#' @references
#' Vickers AJ, Elkin EB. Decision curve analysis: a novel method for evaluating prediction
#' models. Med Decis Making. 2006;26(6):565-574. doi:10.1177/0272989X06295361
#'
#' Vickers AJ, Cronin AM, Elkin EB, Gonen M. Extensions to decision curve analysis, a novel
#' method for evaluating diagnostic tests, prediction models and molecular markers.
#' BMC Med Inform Decis Mak. 2008;8:53. doi:10.1186/1472-6947-8-53
#'
#' Aalen OO, Johansen S. An empirical transition matrix for non-homogeneous Markov chains
#' based on censored observations. Scand J Stat. 1978;5(3):141-150.
#'
#' Vickers AJ, Van Calster B, Steyerberg EW. Net benefit approaches to the evaluation of
#' prediction models, molecular markers, and diagnostic tests. BMJ. 2016;352:i6.
#' doi:10.1136/bmj.i6
#'
#' Van Calster B, Wynants L, Verbeek JFM, et al. Reporting and interpreting decision curve
#' analysis: a guide for investigators. Eur Urol. 2018;74(6):796-804.
#' doi:10.1016/j.eururo.2018.08.038
#'
#' Farahmand A, Lopez-Mendez M, Sadatsafavi M, Safari A, Lee TY. Robust decision curve
#' analysis for survival risk prediction models in the presence of informative censoring.
#' arXiv:2611.21953. 2026.
#'
#' @seealso [stdca_df()], [ev_dca_surv()]
#'
#' @examples
#' set.seed(1)
#' d <- data.frame(time = rexp(200), status = rbinom(200, 1, 0.6), p = runif(200))
#' r <- stdca_dt(d, outcome = "status", ttoutcome = "time", timepoint = 1,
#'               predictors = "p", probability = TRUE,
#'               xby = 0.05, xstop = 0.6, smooth = FALSE)
#' head(r$net.benefit[, c("threshold", "all", "p")])
#'
#' # 竞争风险（0=删失, 1=事件, 2=竞争事件）
#' d2 <- data.frame(time = rexp(200), status = sample(0:2, 200, TRUE), p = runif(200))
#' r2 <- stdca_dt(d2, outcome = "status", ttoutcome = "time", timepoint = 1,
#'                predictors = "p", probability = TRUE, cmprsk = TRUE,
#'                xby = 0.05, xstop = 0.6, smooth = FALSE)
#' head(r2$net.benefit[, c("threshold", "all", "p")])
#'
#' # 信息性删失的稳健 NB（CIPCW）
#' r3 <- stdca_dt(d, outcome = "status", ttoutcome = "time", timepoint = 1,
#'                predictors = "p", probability = TRUE, ipcw = TRUE,
#'                xby = 0.05, xstop = 0.6, smooth = FALSE)
#'
#' @md
#' @export
stdca_dt <- function(data, outcome, ttoutcome, timepoint, predictors,
                     xstart = 0.001, xstop = 0.999, xby = 0.001,
                     probability = NULL, harm = NULL,
                     intervention = FALSE, interventionper = 100,
                     smooth = TRUE, loess.span = 0.10, cmprsk = FALSE,
                     ipcw = FALSE, ipcw_vars = NULL, ipcw_minprob = 0.02) {
  .need_survival()
  if (!is.data.frame(data)) stop("Input data must be class data.frame")
  .extra <- if (is.null(ipcw_vars)) character(0) else setdiff(ipcw_vars, predictors)
  .cols <- unique(c(outcome, ttoutcome, predictors, .extra))
  keep <- stats::complete.cases(data[, .cols, drop = FALSE])
  data <- data[keep, .cols, drop = FALSE]
  y <- data[[outcome]]
  tm <- data[[ttoutcome]]
  if (isTRUE(cmprsk)) {
    if (any(!(y %in% c(0, 1, 2)))) stop("cmprsk=TRUE 时 outcome 须编码为 0/1/2（1=事件, 2=竞争事件）")
  } else if (any(!(y %in% c(0, 1)))) stop("outcome must be coded as 0 and 1")

  pred.n <- length(predictors)
  if (length(probability) == 1) probability <- rep(probability, pred.n)
  if (length(probability) > 0 && length(probability) != pred.n) {
    stop("Number of probabilities specified must be the same as the number of predictors being checked.")
  }
  if (length(probability) == 0) probability <- rep(FALSE, pred.n)
  if (isTRUE(cmprsk) && any(!probability)) stop("cmprsk=TRUE 只支持 probability=TRUE（传入预测概率）；暂不支持 Cox 转换")
  if (length(harm) == 0) harm <- rep(0, pred.n)
  if (length(harm) != pred.n) {
    stop("Number of harms specified must be the same as the number of predictors being checked.")
  }
  if (any(predictors %in% c("all", "none"))) stop("Prediction names cannot be equal to all or none.")

  N <- length(y)

  # 全部治疗的净获益：KM 在 timepoint 的累计事件概率（cmprsk=TRUE 用 Aalen-Johansen）
  if (isTRUE(cmprsk)) {
    pd <- .cif1_risk(tm, y, timepoint)
  } else {
    km_all <- survival::survfit(survival::Surv(tm, y) ~ 1)
    pd <- 1 - summary(km_all, times = timepoint, extend = TRUE)$surv
  }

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

  if (isTRUE(ipcw)) {
    if (isTRUE(cmprsk)) stop("ipcw 暂不支持竞争风险（cmprsk=TRUE）")
    cv_names <- if (is.null(ipcw_vars)) predictors else ipcw_vars
    miss <- setdiff(cv_names, names(data))
    if (length(miss)) stop("ipcw_vars 不在 data 中: ", paste(miss, collapse = ", "))
    cw <- .cipcw_weights(tm, y, data[, cv_names, drop = FALSE], timepoint,
                         min_prob = ipcw_minprob)
    .A <- sum(cw$we); .Dw <- .A + sum(cw$wh)
    prev_ipcw <- .A / .Dw
    nb[["all"]] <- prev_ipcw - (1 - prev_ipcw) * w   # 同一套 CIPCW 权重的 treat-all
  }

  for (m in seq_len(pred.n)) {
    nm <- predictors[m]
    p <- data[[nm]]
    if (!isTRUE(probability[m])) {
      # 逐患者 Cox 预测（原写法 newdata=data.frame(0) 只出一值再复现，等于人人同一风险）
      dc <- data.frame(.time = as.numeric(tm), .status = as.numeric(y),
                       .x = as.numeric(p))
      fit <- survival::coxph(survival::Surv(.time, .status) ~ .x, data = dc)
      sf <- survival::survfit(fit, newdata = data.frame(.x = dc$.x))
      p <- 1 - summary(sf, times = timepoint, extend = TRUE)$surv
      p <- rep(as.numeric(p), length.out = N)
      message(nm, " converted to a probability with Cox regression.")
      if (max(p) > 1 || min(p) < 0) {
        stop(paste0(nm, "must be between 0 and 1 OR sepcified as a non-probability in the probability option"))
      }
    } else if (max(p) > 1 || min(p) < 0) {
      stop(paste0(nm, "must be between 0 and 1 OR sepcified as a non-probability in the probability option"))
    }

    if (isTRUE(ipcw)) {
      # CIPCW：加权 Prev/Se/Sp → NB（Farahmand 2026 Eq.1-3）
      o <- order(p, decreasing = TRUE)
      n_ge <- N - findInterval(th, sort(p), left.open = TRUE)
      csB <- c(0, cumsum(cw$we[o]))
      csC <- c(0, cumsum(cw$wh[o]))
      Dw <- sum(cw$we) + sum(cw$wh); Dneg <- sum(cw$wh)
      # Sp = C/Dneg（p<=z 的权重/总权重）；(1-Sp) = 1 - C/Dneg = 顶层权重/Dneg
      # Dneg=0（无人活过 τ）→ 不存在假阳性，该项记 0
      fp <- if (Dneg > 0) (1 - sum(cw$we) / Dw) * (csC[n_ge + 1L] / Dneg) else 0
      nb[[nm]] <- csB[n_ge + 1L] / Dw - fp * w - harm[m]
    } else {
      # 每个阈值：超过阈值的个数（严格 >）；同 k 的阈值只算一次 KM
      k <- N - findInterval(th, sort(p))
      uk <- sort(unique(k[k > 0]))
      ordp <- order(p, decreasing = TRUE)
      risk_fun <- if (isTRUE(cmprsk)) .cif1_risk else .km_risk
      risk <- vapply(uk, function(kk) {
        idx <- ordp[seq_len(kk)]
        risk_fun(tm[idx], y[idx], timepoint)
      }, numeric(1))
      pdgivenx <- rep(NA_real_, length(th))
      hit <- match(k, uk)
      pdgivenx[!is.na(hit)] <- risk[hit[!is.na(hit)]]

      px <- k / N
      nb[[nm]] <- pdgivenx * px - (1 - pdgivenx) * px * th / (1 - th) - harm[m]
    }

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
