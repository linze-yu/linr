# linr 评估绘图族：内部工具 ------------------------------------------------
# 所有 ev_* 函数共用：列校验、0/1 转换、组列解析、默认色板（不导出）

EV_PAL <- c("#002FA7", "#FC766A", "#6CA984", "#BE3455")

.check_cols <- function(data, cols) {
  miss <- setdiff(cols, names(data))
  if (length(miss) > 0) {
    stop("data 缺少列: ", paste(miss, collapse = ", "), call. = FALSE)
  }
  invisible(TRUE)
}

.check_prob <- function(x, name = "prob") {
  if (!is.numeric(x)) stop(name, " 必须是数值概率 (0-1)", call. = FALSE)
  if (any(x < 0 | x > 1, na.rm = TRUE)) stop(name, " 超出 0-1 范围", call. = FALSE)
  invisible(TRUE)
}

# 把 Yes/No、0/1、factor 统一成 0/1 整数；二分类以外的输入直接报错
.as01 <- function(x) {
  if (is.logical(x)) return(as.integer(x))
  if (is.numeric(x)) {
    u <- unique(x[!is.na(x)])
    if (length(setdiff(u, c(0, 1))) == 0) return(as.integer(x))
    stop("truth 须为 0/1 或二水平 factor/字符", call. = FALSE)
  }
  ch <- as.character(x)
  u <- unique(ch[!is.na(ch)])
  if (length(u) != 2) {
    stop("truth 需要恰好 2 个水平，当前: ", paste(u, collapse = "/"), call. = FALSE)
  }
  neg <- c("No", "no", "NO", "0", "FALSE", "False", "false")
  pos <- setdiff(u, neg)
  if (length(pos) == 0) pos <- u[2]
  as.integer(ch %in% pos)
}

# 分组列：group 缺列或 NULL 时退化为单组 "All"
.grp <- function(data, group) {
  if (is.null(group) || !(group %in% names(data))) {
    return(rep("All", nrow(data)))
  }
  as.character(data[[group]])
}

# 二水平 factor（yardstick 用）：水平顺序 c(1, 0)，让事件(1)落在 first 事件位
.tf <- function(truth01) factor(truth01, levels = c(1, 0))

# ROC 曲线 / AUC 小工具（yardstick 封装；列名用 .y/.p 避免与外层变量歧义）
.roc_curve <- function(y_factor, p) {
  d <- data.frame(.y = y_factor, .p = p)
  r <- yardstick::roc_curve(d, .y, .p)
  data.table::as.data.table(r)[, .(specificity, sensitivity)]
}

.roc_auc <- function(y_factor, p) {
  d <- data.frame(.y = y_factor, .p = p)
  yardstick::roc_auc(d, .y, .p)$.estimate
}

# timeROC 的公式在自身命名空间里找 Surv -> 要求 survival 已 attach
.need_survival <- function() {
  if (!requireNamespace("survival", quietly = TRUE)) stop("需要 survival 包", call. = FALSE)
  if (!any(grepl("package:survival", search()))) {
    suppressPackageStartupMessages(library("survival"))
  }
  invisible(TRUE)
}
