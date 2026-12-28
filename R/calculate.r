# 标准化 / 归一化 / 离群值截尾（NA 安全）

#' @title 中心化
#' @description 减去均值，不缩放（原 cscale 返回 matrix，现返回 numeric）
#' @param x 数值向量
#' @return 数值向量（与 x 等长）
#' @export
cscale <- function(x) {
  as.numeric(scale(x, center = TRUE, scale = FALSE))
}

#' @title 缩放（除以均方根，不中心化）
#' @param x 数值向量
#' @return 数值向量（与 x 等长）
#' @export
sscale <- function(x) {
  as.numeric(scale(x, center = FALSE, scale = TRUE))
}

#' @title 最小-最大归一化 (0-1)
#' @param x 数值向量
#' @return 数值向量（与 x 等长）
#' @export
minmax <- function(x) {
  r <- range(x, na.rm = TRUE)
  if (!all(is.finite(r)) || diff(r) == 0) return(rep(NA_real_, length(x)))
  (x - r[1]) / diff(r)
}

#' @title IQR 法截尾（1.5*IQR）
#' @param x 数值向量
#' @return 数值向量（与 x 等长）
#' @export
outliers_iqr <- function(x) {
  q1 <- quantile(x, 0.25, na.rm = TRUE)
  q3 <- quantile(x, 0.75, na.rm = TRUE)
  iqr <- q3 - q1
  upper_limit <- q3 + 1.5 * iqr
  lower_limit <- q1 - 1.5 * iqr
  x[which(x > upper_limit)] <- upper_limit
  x[which(x < lower_limit)] <- lower_limit
  x
}

#' @title 上下 1 与 99 百分位截尾
#' @param x 数值向量
#' @return 数值向量（与 x 等长）
#' @export
outliers_q99 <- function(x) {
  q1 <- quantile(x, 0.01, na.rm = TRUE)
  q9 <- quantile(x, 0.99, na.rm = TRUE)
  x[which(x > q9)] <- q9
  x[which(x < q1)] <- q1
  x
}

#' @title 3 倍标准差截尾
#' @param x 数值向量
#' @return 数值向量（与 x 等长）
#' @export
outliers_3sig <- function(x) {
  mean_x <- mean(x, na.rm = TRUE)
  sd_x <- sd(x, na.rm = TRUE)
  upper_limit <- mean_x + 3 * sd_x
  lower_limit <- mean_x - 3 * sd_x
  x[which(x > upper_limit)] <- upper_limit
  x[which(x < lower_limit)] <- lower_limit
  x
}
