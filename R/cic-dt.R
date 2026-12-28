# 临床影响曲线（Clinical Impact Curve, CIC）计算 -----------------------------
# 每个阈值 t：把 p >= t 的人判为「高风险」
#   high_risk        = per * #{p >= t} / N          （高风险人数）
#   high_risk_event  = per * #{p >= t, y == 1} / N  （其中真事件数）
# 与 dca_dt() 的 TP / FP 同源：high_risk = TP + FP，high_risk_event = TP。

#' @title cic_dt
#' @description 临床影响曲线（CIC）数据：每个阈值下的高风险人数与其中真事件数。
#'   与 dca_dt() 的 TP/FP 对齐（high_risk = TP + FP，high_risk_event = TP）。
#' @param data data.frame / data.table
#' @param outcome 结局列名（0/1 或 Yes/No）
#' @param predictor 预测概率列名（0-1）
#' @param thresholds 阈值向量
#' @param per 换算到目标人群规模（默认 1000，即「每 1000 人」）；NULL = 原始计数
#' @param ge 阈值比较：TRUE（默认）= `p >= t`（与 dca_dt 对齐）；FALSE = `p > t`（旧 CIC.R 口径）
#' @return data.table(threshold, high_risk, high_risk_event)
#' @export
cic_dt <- function(data, outcome, predictor,
                   thresholds = seq(0.001, 0.999, by = 0.001), per = 1000,
                   ge = TRUE) {
  .check_cols(data, c(outcome, predictor))
  y <- .as01(data[[outcome]])
  p <- as.numeric(data[[predictor]])
  .check_prob(p, predictor)

  N <- length(y)
  # 排序 + 前缀和：n_ge = #{p >= t}（ge=TRUE）或 #{p > t}（ge=FALSE）
  sp <- sort(p)
  n_ge <- if (isTRUE(ge)) N - findInterval(thresholds, sp, left.open = TRUE) else N - findInterval(thresholds, sp)
  cs <- c(0, cumsum(y[order(p, decreasing = TRUE)]))
  hr <- n_ge
  he <- cs[n_ge + 1L]
  if (!is.null(per)) {
    hr <- hr / N * per
    he <- he / N * per
  }
  data.table::data.table(threshold = thresholds,
                         high_risk = hr,
                         high_risk_event = he)
}
