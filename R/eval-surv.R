# linr 评估绘图族：生存分析 ------------------------------------------------

#' @title ev_km
#' @description Kaplan-Meier 曲线（ggsurvfit）：删失标记 + 1/3/5 年 quantile 线 + log-rank P
#' @param data data.frame / data.table，含 time(天)、status(0/1)、risk(High/Low)
#' @param time 生存时间列名（天）
#' @param status 生存状态列名（0/1）
#' @param risk 风险分组列名
#' @param breaks 时间点（年），画 quantile 竖线
#' @param pal 两条曲线的颜色
#' @return ggplot
#' @export
ev_km <- function(data, time = "time", status = "Status", risk = "risk",
                  breaks = c(1, 3, 5), pal = c("#696AAD", "#FFC196")) {
  .check_cols(data, c(time, status, risk))
  df <- data.table::data.table(time = as.numeric(data[[time]]),
                               status = .as01(data[[status]]),
                               risk = factor(as.character(data[[risk]])))
  fit <- ggsurvfit::survfit2(survival::Surv(time, status) ~ risk, data = df)

  p <- ggsurvfit::ggsurvfit(fit, type = "survival", linewidth = 1, linetype_aes = FALSE) +
    ggsurvfit::add_confidence_interval(type = "ribbon", alpha = 0.2) +
    ggsurvfit::add_censor_mark(size = 6, shape = "+", colour = "#D85A7B") +
    ggsurvfit::add_quantile(y_value = 0.5, linetype = 3, colour = "#96999C", linewidth = 1)

  qcol <- rep(c("#6395EC", "#E34F33", "#6CA984"), length.out = length(breaks))
  for (i in seq_along(breaks)) {
    p <- p + ggsurvfit::add_quantile(x_value = 365.25 * breaks[i], linetype = 1,
                                     colour = qcol[i], linewidth = 1)
  }

  mx <- max(df$time, na.rm = TRUE) / 365.25
  mx2 <- max(2, ceiling(mx / 2) * 2)
  brk <- seq(0, mx2, by = 2)

  p +
    ggplot2::annotate("text", x = stats::quantile(df$time, 0.925), y = 0.925,
                      label = paste0("Log-rank ", ggsurvfit::survfit2_p(fit)),
                      size = 7, colour = "#0057E4") +
    ggplot2::scale_x_continuous(breaks = 365.25 * brk, labels = brk,
                                sec.axis = ggplot2::dup_axis(labels = NULL, name = NULL)) +
    ggplot2::scale_y_continuous(breaks = seq(0, 1, by = 0.25), labels = seq(0, 100, by = 25),
                                sec.axis = ggplot2::dup_axis(labels = NULL, name = NULL)) +
    ggplot2::scale_colour_manual(values = pal) +
    ggplot2::scale_fill_manual(values = pal) +
    ggplot2::labs(x = "Follow-up time(year)", y = "Survival probability") +
    lin_theme +
    ggplot2::theme(
      axis.title.x = ggplot2::element_text(size = 30, vjust = 0.5, hjust = 0.5, angle = 0,
                                           margin = ggplot2::margin(0, 5, 0, 0, unit = "pt")),
      axis.title.y = ggplot2::element_text(size = 30, vjust = 0.5, hjust = 0.5, angle = 90,
                                           margin = ggplot2::margin(0, 5, 0, 0, unit = "pt")),
      axis.text.x = ggplot2::element_text(size = 20, vjust = 0.5, hjust = 0.5, angle = 0,
                                          margin = ggplot2::margin(2, 0, 0, 0, unit = "pt")),
      axis.text.y = ggplot2::element_text(size = 20, vjust = 0.5, hjust = 1, angle = 0,
                                          margin = ggplot2::margin(0, 5, 0, 0, unit = "pt")),
      legend.title = ggplot2::element_text(size = 20, margin = ggplot2::margin(0, 0, 0, 0), hjust = 0),
      legend.text = ggplot2::element_text(size = 20, margin = ggplot2::margin(0, 0, 0, 0), hjust = 0),
      aspect.ratio = 5 / 7
    )
}

#' @title ev_risk
#' @description 预后风险得分三连图：A 风险得分排序 / B 生存时间散点 / C 变量热图
#' @param data data.frame / data.table，需含 n、points、risk、risk_p、time、Status 及协变量列
#' @param method "ml"（含 points 的协变量集）或 "nom"（列线图变量集）
#' @param covariates 自定义热图协变量列名（覆盖 method 默认）
#' @param pal 风险组颜色
#' @return cowplot 三连图
#' @export
ev_risk <- function(data, method = c("ml", "nom"), covariates = NULL,
                    pal = c("#696AAD", "#FFC196")) {
  method <- match.arg(method)
  need <- c("n", "points", "risk", "risk_p", "time", "Status")
  .check_cols(data, need)
  if (is.null(covariates)) {
    covariates <- if (method == "ml") {
      c("Ascites", "Hepatomegaly", "Edema", "Age", "Bilirubin", "Cholesterol",
        "Albumin", "Copper", "Alk_Phos", "SGOT", "Platelets", "Prothrombin", "Stage")
    } else {
      c("Age", "Bilirubin", "Edema", "Prothrombin", "SGOT", "Stage")
    }
  }
  .check_cols(data, covariates)

  df <- data.table::copy(data.table::as.data.table(data))
  lo <- min(df$points); hi <- max(df$points)
  df[, points := (points - lo) / (hi - lo)]
  df[, StatusD := ifelse(Status == 1, "Dead", "Alive")]
  df[, risk := factor(risk, levels = c("High", "Low"))]

  # A: 风险得分
  pA <- ggplot2::ggplot(df, ggplot2::aes(x = n, y = points, colour = risk, fill = risk)) +
    ggplot2::geom_vline(xintercept = sum(df$risk == "Low"), linewidth = 2,
                        colour = "#96999C", linetype = 4) +
    ggplot2::geom_hline(yintercept = min(df[risk == "High", points]), linewidth = 2,
                        colour = "#96999C", linetype = 4) +
    ggplot2::geom_point(size = 5, shape = 21, stroke = 0.5, alpha = 0.25) +
    ggplot2::scale_colour_manual(values = pal) +
    ggplot2::scale_fill_manual(values = pal) +
    ggplot2::scale_x_continuous(breaks = seq(0, max(df$n), by = 100),
                                minor_breaks = seq(0, max(df$n), by = 50),
                                sec.axis = ggplot2::dup_axis(labels = NULL, name = NULL)) +
    ggplot2::scale_y_continuous(breaks = seq(0, 1, by = 0.2), minor_breaks = seq(0, 1, by = 0.1),
                                sec.axis = ggplot2::dup_axis(labels = NULL, name = NULL)) +
    ggplot2::labs(x = "", y = "Risk Score", tag = "A") +
    lin_theme +
    ggplot2::theme(
      aspect.ratio = 3 / 7,
      plot.tag = ggplot2::element_text(size = 30, angle = 0, lineheight = 1,
                                       margin = ggplot2::margin(0, 10, 0, 0, unit = "pt")),
      axis.text.x = ggplot2::element_text(size = 0),
      axis.title.y = ggplot2::element_text(size = 30, angle = 90,
                                           margin = ggplot2::margin(0, 5, 0, 0, unit = "pt")),
      axis.text.y = ggplot2::element_text(size = 20),
      legend.title = ggplot2::element_text(size = 20, hjust = 0),
      legend.text = ggplot2::element_text(size = 15, hjust = 0)
    )

  # B: 生存时间
  pB <- ggplot2::ggplot(df, ggplot2::aes(x = n, y = time / 365.25, colour = StatusD, fill = StatusD)) +
    ggplot2::geom_vline(xintercept = sum(df$risk == "Low"), linewidth = 2,
                        colour = "#96999C", linetype = 4) +
    ggplot2::geom_point(size = 5, shape = 21, stroke = 1, alpha = 0.5) +
    ggplot2::scale_colour_manual(values = c("#4DB6AD", "#D85A7B")) +
    ggplot2::scale_fill_manual(values = c("#4DB6AD", "#D85A7B")) +
    ggplot2::scale_x_continuous(breaks = seq(0, max(df$n), by = 100),
                                minor_breaks = seq(0, max(df$n), by = 50),
                                sec.axis = ggplot2::dup_axis(labels = NULL, name = NULL)) +
    ggplot2::scale_y_continuous(sec.axis = ggplot2::dup_axis(labels = NULL, name = NULL)) +
    ggplot2::coord_fixed(ratio = (nrow(df) / (max(df$time / 365.25) - min(df$time / 365.25))) * 0.5) +
    ggplot2::labs(x = "", y = "Survival Time(y)", tag = "B") +
    lin_theme +
    ggplot2::theme(
      aspect.ratio = 3 / 7,
      plot.tag = ggplot2::element_text(size = 30, angle = 0, lineheight = 1,
                                       margin = ggplot2::margin(0, 10, 0, 0, unit = "pt")),
      axis.text.x = ggplot2::element_text(size = 0),
      axis.title.y = ggplot2::element_text(size = 30, angle = 90,
                                           margin = ggplot2::margin(0, 5, 0, 0, unit = "pt")),
      axis.text.y = ggplot2::element_text(size = 20),
      legend.title = ggplot2::element_text(size = 20, hjust = 0),
      legend.text = ggplot2::element_text(size = 15, hjust = 0)
    )

  # C: 变量热图
  mcols <- c("risk_p", if (method == "ml") "points", covariates)
  if (method == "nom" && "MLmodel" %in% names(df)) mcols <- c(mcols, "MLmodel")
  m2 <- df[, c("n", mcols), with = FALSE]
  for (j in mcols) {
    v <- as.numeric(m2[[j]])
    rng <- range(v, na.rm = TRUE)
    m2[[j]] <- if (diff(rng) > 0) (v - rng[1]) / diff(rng) else 0
  }
  long <- data.table::melt(m2, id.vars = "n", variable.name = "variable", value.name = "value")

  pC <- ggplot2::ggplot(long, ggplot2::aes(x = n, y = variable, fill = value)) +
    ggplot2::geom_tile() +
    ggplot2::scale_fill_gradientn(colours = c("#FFC196", "#EBB9BF", "#C7A3B5", "#9B9CBD",
                                              "#788AB6", "#5B679B", "#696AAD")) +
    ggplot2::labs(x = "", y = "", tag = "C") +
    lin_theme +
    ggplot2::theme(
      legend.position = "none",
      aspect.ratio = 3 / 7,
      plot.tag = ggplot2::element_text(size = 30, angle = 0, lineheight = 1,
                                       margin = ggplot2::margin(0, 10, 0, 0, unit = "pt")),
      axis.text.x = ggplot2::element_text(size = 0),
      axis.title.y = ggplot2::element_text(size = 30, angle = 90,
                                           margin = ggplot2::margin(0, 5, 0, 0, unit = "pt")),
      axis.text.y = ggplot2::element_text(size = 20)
    )

  cowplot::plot_grid(pA, pB, pC, ncol = 1, align = "vh",
                     rel_heights = c(1, 1, 1), rel_widths = c(1, 1, 1))
}

#' @title ev_cut
#' @description 按风险评分切点分高低危 + 可选 IPW 权重（沿用原 bestCut 的权重公式）
#' @param data data.frame / data.table
#' @param points 风险得分列名
#' @param cutoff "median" / "mean" / "maxstat"（survminer::surv_cutpoint）
#' @param time 生存时间列名
#' @param status 生存状态列名
#' @param covariates 传入协变量列名则 glm 估 PS 并给 weight；NULL 则不算
#' @return data.table（新增 risk / risk_p / n / ps / weight；按 points 排序；attr(,"cut") 为切点）
#' @export
ev_cut <- function(data, points = "points", cutoff = c("median", "mean", "maxstat"),
                   time = "time", status = "Status", covariates = NULL) {
  cutoff <- match.arg(cutoff)
  .check_cols(data, c(points, time, status))
  df <- data.table::copy(data.table::as.data.table(data))
  pt <- points  # 避免与 df 里的 points 列同名遮蔽
  tr <- if ("group" %in% names(df) && any(df$group == "train")) df[group == "train"] else df

  cut <- switch(cutoff,
    median = stats::median(tr[[pt]], na.rm = TRUE),
    mean = mean(tr[[pt]], na.rm = TRUE),
    maxstat = {
      .need_survival()
      tmp <- data.frame(time = tr[[time]], status = .as01(tr[[status]]),
                        points = tr[[pt]])
      sc <- survminer::surv_cutpoint(tmp, time = "time", event = "status",
                                     variables = "points")
      summary(sc)$cutpoint[1]
    }
  )

  df[, risk := ifelse(get(pt) >= cut, "High", "Low")]
  df[, risk_p := as.integer(risk == "High")]
  data.table::setorderv(df, pt)
  df[, n := seq_len(.N)]

  if (!is.null(covariates)) {
    .check_cols(df, covariates)
    trn <- if ("group" %in% names(df)) df[group == "train"] else df
    f <- stats::as.formula(paste("risk_p ~", paste(covariates, collapse = " + ")))
    ps_model <- stats::glm(f, data = as.data.frame(trn), family = stats::binomial())
    df[, ps := stats::predict(ps_model, newdata = as.data.frame(df), type = "response")]
    n_high <- sum(trn$risk_p == 1)
    n_low <- sum(trn$risk_p == 0)
    df[risk_p == 1, weight := (n_high / n_low) / ps]
    df[risk_p == 0, weight := (n_low / n_high) / (1 - ps)]
  }
  attr(df, "cut") <- cut
  df[]
}

#' @title ev_lc
#' @description mlr3 学习曲线（不同训练集大小下 train / test 度量）
#' @param task mlr3 Task
#' @param learner mlr3 Learner
#' @param measure 度量名（如 "classif.logloss"）
#' @param sizes 训练样本量向量
#' @param resampling mlr3 重采样（默认 4 折 CV）
#' @param seed 随机种子
#' @return ggplot；attr(p, "linr")$data
#' @export
ev_lc <- function(task, learner, measure,
                  sizes = c(10, 20, 50, seq(100, 1000, 100)),
                  resampling = NULL, seed = 2025) {
  if (!requireNamespace("mlr3", quietly = TRUE)) stop("需要 mlr3 包", call. = FALSE)
  if (is.null(resampling)) resampling <- mlr3::rsmp("cv", folds = 4)
  learner$predict_sets <- c("train", "test")
  m1 <- mlr3::msr(measure, predict_sets = "train")
  m2 <- mlr3::msr(measure, predict_sets = "test")

  set.seed(seed)
  n <- length(sizes)
  train_score <- numeric(n)
  valid_score <- numeric(n)
  for (i in seq_len(n)) {
    ids <- sample(task$row_ids, sizes[i], replace = TRUE)
    tmp <- task$clone()$filter(ids)
    rr <- mlr3::resample(tmp, learner, resampling)
    train_score[i] <- rr$aggregate(m1)
    valid_score[i] <- rr$aggregate(m2)
  }
  d <- data.table::data.table(train_size = sizes, train_score = train_score,
                              valid_score = valid_score)
  long <- data.table::melt(d, id.vars = "train_size", variable.name = "group",
                           value.name = "value")

  p <- ggplot2::ggplot(long, ggplot2::aes(x = train_size, y = value,
                                          colour = group, fill = group)) +
    ggplot2::geom_line(linewidth = 1) +
    ggplot2::geom_point(shape = 21, fill = NA, stroke = 1) +
    ggplot2::scale_colour_manual(values = EV_PAL) +
    ggplot2::scale_fill_manual(values = EV_PAL) +
    ggplot2::labs(x = "Train_size", y = measure) +
    lin_theme +
    ggplot2::theme(aspect.ratio = 5 / 7)
  attr(p, "linr") <- list(data = d)
  p
}
