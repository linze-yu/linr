# linr 评估绘图族：杂项（回归残差 / 目标差 / 分布平移） ----------------------

#' @title ev_resid
#' @description 回归残差图：预测值 vs 真实值 + RMSE / R² 标注
#' @param data data.frame / data.table
#' @param truth 真实值列名
#' @param response 预测值列名
#' @return ggplot
#' @export
ev_resid <- function(data, truth = "truth", response = "response") {
  .check_cols(data, c(truth, response))
  d <- data.table::data.table(truth = as.numeric(data[[truth]]),
                              response = as.numeric(data[[response]]))
  sc <- data.frame(truth = d$truth, estimate = d$response)
  rmse <- yardstick::rmse(sc, truth, estimate)$.estimate
  rsq <- yardstick::rsq(sc, truth, estimate)$.estimate

  d[, residual := (truth - response) / ifelse(response == 0, NA_real_, response)]
  d[, `:=`(truth = round(truth), response = round(response))]
  d <- d[truth != response]

  xmax <- max(d$truth, na.rm = TRUE)
  ymax <- max(d$response, na.rm = TRUE)

  p <- ggplot2::ggplot(d, ggplot2::aes(x = truth, y = response)) +
    ggplot2::geom_abline(linetype = 1, linewidth = 1, colour = "#96999C") +
    ggplot2::geom_point(ggplot2::aes(size = residual, fill = residual), colour = "#FFFFFF",
                        shape = 21, alpha = 0.5, stroke = 1) +
    ggplot2::annotate("text", x = xmax, y = ymax * 0.95, hjust = 1.1,
                      label = paste0("R\u00b2=", round(rsq, 3)), size = 8,
                      colour = "#0057E4") +
    ggplot2::annotate("text", x = xmax, y = ymax * 0.85, hjust = 1.1,
                      label = paste0("RMSE=", round(rmse, 2)), size = 8,
                      colour = "#0057E4") +
    tune::coord_obs_pred() +
    ggplot2::scale_size_continuous(range = c(1, 5)) +
    ggplot2::scale_fill_gradientn(colours = c("#DBEDEA", "#A3CFDE", "#7AB2DF", "#7092CB",
                                              "#6B72B6", "#6858A6", "#6D3995", "#571D5A",
                                              "#34002B")) +
    ggplot2::scale_x_continuous(sec.axis = ggplot2::dup_axis(labels = NULL, name = NULL)) +
    ggplot2::scale_y_continuous(sec.axis = ggplot2::dup_axis(labels = NULL, name = NULL)) +
    ggplot2::labs(x = "Truth points", y = "Predict points") +
    lin_theme +
    ggplot2::theme(legend.position = "none")
  p
}

#' @title ev_target
#' @description 极坐标目标差图：|预测 - 真实| 与偏差中位数
#' @param data data.frame / data.table
#' @param truth 真实值列名
#' @param response 预测值列名
#' @return ggplot
#' @export
ev_target <- function(data, truth = "truth", response = "response") {
  .check_cols(data, c(truth, response))
  d <- data.table::data.table(truth = as.numeric(data[[truth]]),
                              response = as.numeric(data[[response]]))
  d[, `:=`(diff = abs(response - truth), difference = response - truth)]
  mid <- round(stats::median(d$difference, na.rm = TRUE), 2)
  brk <- pretty(d$truth, 10)
  brk <- brk[brk >= 0]

  p <- ggplot2::ggplot(d, ggplot2::aes(x = truth, y = diff)) +
    ggplot2::geom_point(ggplot2::aes(size = diff, fill = diff), shape = 21,
                        colour = "#FFFFFF", alpha = 0.5, stroke = 0.5) +
    ggplot2::coord_polar(theta = "x", start = 0, direction = 1, clip = "on") +
    ggplot2::scale_fill_gradientn(colours = c("#DBEDEA", "#A3CFDE", "#7AB2DF", "#7092CB",
                                              "#6B72B6", "#6858A6", "#6D3995", "#571D5A",
                                              "#34002B")) +
    ggplot2::scale_x_continuous(breaks = brk,
                                sec.axis = ggplot2::dup_axis(labels = NULL, name = NULL)) +
    ggplot2::labs(x = "Truth points", y = paste0("Difference(mid) = ", mid)) +
    lin_theme +
    ggplot2::theme(
      legend.position = "none",
      axis.line.x = ggplot2::element_line(colour = NA),
      axis.ticks.x = ggplot2::element_line(colour = NA),
      axis.text.x = ggplot2::element_text(colour = NA),
      panel.grid.major.x = ggplot2::element_line(colour = NA),
      panel.grid.major.y = ggplot2::element_line(colour = "#96999C", linewidth = 0.5, linetype = 1)
    )
  p
}

#' @title ev_shift
#' @description 用 KS 统计量搜索最优平移量（把 y 平移 shift 后与 x 最接近）
#' @param x,y 两个数值向量
#' @param range 搜索范围：± range * sd(x)
#' @param grid 网格点数（默认 10001）
#' @return 数值：最优平移量
#' @export
ev_shift <- function(x, y, range = 1, grid = 10001) {
  x <- x[is.finite(x)]
  y <- y[is.finite(y)]
  s <- stats::sd(x)
  if (!is.finite(s) || s == 0) stop("x 的标准差无效，无法搜索平移", call. = FALSE)
  shifts <- seq(-range * s, range * s, length.out = grid)
  d <- vapply(shifts, function(k) {
    suppressWarnings(stats::ks.test(x, y + k)$statistic)
  }, numeric(1))
  shifts[which.min(d)]
}
