#' @title 决策曲线分析（净获益，data.frame 版）
#'
#' @description
#' 决策曲线分析（decision curve analysis, DCA；Vickers & Elkin 2006），二分类结局。
#' 对每个阈值概率 `t`，计算「预测概率 >= t 就干预」这一策略的临床净获益（net benefit）：
#'
#' `NB(t) = TP(t)/n - FP(t)/n * t/(1-t)`
#'
#' 并与两条参考策略对比：**全部干预**（all）和**全不干预**（none，NB 恒为 0）。
#'
#' @details
#' - **阈值 t 的含义**：愿意在预测风险 >= t 时接受干预，等价于认为
#'   「漏掉一个真阳性」的代价是「一个假阳性」的 `t/(1-t)` 倍（threshold odds）。
#'   阈值低 = 怕漏诊；阈值高 = 怕过度治疗。
#' - **harm**：干预本身的额外危害（常数），传长度与 `predictors` 相同的向量，
#'   从该曲线 NB 里直接减掉。
#' - **interventions.avoided**：相对「全部干预」每 `interventionper` 人少干预的人数。
#' - **probability = FALSE**：预测列不是概率时，内部用 logistic 回归把它转成概率；
#'   线性假设可能导致校准误差，能自己给概率就别用这个开关。
#' - **smooth = TRUE**：对 NB 曲线做 loess 平滑（`loess.span` 跨度），平滑列后缀 `_sm`（画图用）。
#' - 数值与 `dca_dt()` 一致（逐列 all.equal 通过）；大样本 / 细阈值网格优先用 `dca_dt()`。
#' - 阈值 **>= 1** 会自动剔除（`t/(1-t) = Inf`）并 warning。
#'
#' @param data data.frame
#' @param outcome 结局列名，0/1 编码
#' @param predictors 预测列名向量（可同时放多个模型）
#' @param xstart 阈值起点，默认 0.001
#' @param xstop 阈值终点，默认 0.999
#' @param xby 阈值步长，默认 0.001
#' @param ymin 净获益下限（兼容参数，绘图用）
#' @param probability predictors 是否已是概率（TRUE/FALSE；长度 1 自动循环）
#' @param harm harm 向量（可选，每条曲线一个常数）
#' @param intervention 是否输出 `interventions.avoided`（默认 FALSE）
#' @param interventionper 每多少人报一次「少干预」（默认 100）
#' @param smooth 是否 loess 平滑（默认 TRUE）
#' @param loess.span loess 跨度（默认 0.10）
#'
#' @return `list`：
#' - `net.benefit`：data.table，每个阈值一行；列 `threshold`, `all`, `none`, `w`,
#'   `TP`, `FP`, `TN`, `FN` 及对应 rate，各 predictor 的 NB、`<pred>_N`、`<pred>_sm`
#' - `interventions.avoided`：data.table（同为阈值行，值为「少干预人数」）
#' - `N`（complete.cases 后的样本量）、`predictors`（data.table：predictor / harm.applied /
#'   probability）、`interventions.avoided.per`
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
#' @seealso [dca_dt()], [ev_dca()], [stdca_df()], [stdca_dt()]
#'
#' @examples
#' set.seed(1)
#' d <- data.frame(y = rbinom(300, 1, 0.3), p = runif(300))
#' r <- dca_df(d, outcome = "y", predictors = "p",
#'             probability = TRUE, xby = 0.05, xstop = 0.6, smooth = FALSE)
#' head(r$net.benefit[, c("threshold", "all", "p")])
#'
#' @md
#' @export
dca_df <- function(data, outcome, predictors,
                xstart = 0.001, xstop = 0.999, xby = 0.001,
                ymin = -0.05, probability = T, harm = NULL,
                intervention = F, # graph = F,
                interventionper = 100, smooth = T,
                loess.span = 0.10) {
  # LOADING REQUIRED libraryS
# 加载所需的库
  # require(stats)

  # data MUST BE A data.frame
  # 数据必须是data.frame
  if (!is.data.frame(data)) {
    stop("Input data must be class data.frame")
  }

  # ONLY KEEPING COMPLETE CASES
  # 仅保留完整案例
  data <- data[
    complete.cases(data[append(outcome, predictors)]),
    append(outcome, predictors)
  ]

  # outcome MUST BE CODED AS 0 AND 1
  # outcome 必须编码为0和1
  if (max(data[[outcome]]) > 1 | min(data[[outcome]]) < 0) {
    stop("outcome cannot be less than 0 or greater than 1")
  }
  # xstart IS BETWEEN 0 AND 1
  # xstart 在0和1之间
  if (xstart < 0 | xstart > 1) {
    stop("xstart must lie between 0 and 1")
  }

  # xstop IS BETWEEN 0 AND 1
  # xstop 在0和1之间
  if (xstop < 0 | xstop > 1) {
    stop("xstop must lie between 0 and 1")
  }

  # xby IS BETWEEN 0 AND 1
  # xby 在0和1之间
  if (xby <= 0 | xby >= 1) {
    stop("xby must lie between 0 and 1")
  }

  # xstart IS BEFORE xstop
  # xstart 在 xstop 之前
  if (xstart >= xstop) {
    stop("xstop must be larger than xstart")
  }

  # STORING THE NUMBER OF predictorS SPECIFIED
  # 计算使用了几个predictor
  pred.n <- length(predictors)

  # 标量 probability（默认 TRUE）对多个 predictor 自动循环
  if (length(probability) == 1) {
    probability <- rep(probability, pred.n)
  }
  # IF probability SPECIFIED ENSURING THAT EACH predictor IS INDICATED AS A YES OR NO
  # 如果probability是指定的,确保每个predictor被标示为YES或NO
  if (length(probability) > 0 & pred.n != length(probability)) {
    # 指定probability的数量必须与正在检查的predictor的数量相同
    stop("Number of probabilities specified must be the same as the number of predictors being checked.")
  }

  # IF harm SPECIFIED ENSURING THAT EACH predictor HAS A SPECIFIED harm
  # 如果harm是指定的,确保每个predictor都有对应的harm
  if (length(harm) > 0 & pred.n != length(harm)) {
    # 指定的harm的数量必须与正在检查的predictor的数量相同
    stop("Number of harms specified must be the same as the number of predictors being checked.")
  }

  # INITIALIZING DEFAULT VALUES FOR PROBABILITES AND HARMS AND w IF NOT SPECIFIED
  # 如果未指定,初始化probabilities和harms的默认值
  if (length(harm) == 0) {
    harm <- rep(0, pred.n)
  }
  if (length(probability) == 0) {
    probability <- rep(F, pred.n)
  }

  # CHECKING THAT EACH probability ELEMENT IS EQUAL TO YES OR NO,
  # 检查每个probability是否等于T或F。
  # AND CHECKING THAT probabilityS ARE BETWEEN 0 and 1
  # 检查probabilityS是否在0和1之间
  # IF NOT A PROB THEN CONVERTING WITH A LOGISTIC REGRESSION
  # 如果不是一个概率问题,那么使用逻辑回归进行转换
  for (m in seq_len(pred.n)) {
    if (!is.logical(probability[m])) {
      # probability向量的每个元素必须是T或F
      stop("Each element of probability vector must be T or F")
    }
    if (probability[m] == T & (max(data[predictors[m]]) > 1 | min(data[predictors[m]]) < 0)) {
      # predictor向量必须在0和1之间,或者在probability选项中指定为非概率值。
      stop(paste(predictors[m], "must be between 0 and 1 OR sepcified as a non-probability in the probability option", sep = " "))
    }
    if (probability[m] == F) {
      model <- NULL
      pred <- NULL
      model <- glm(data.matrix(data[outcome]) ~ data.matrix(data[predictors[m]]), family = binomial("logit"))
      pred <- data.frame(model$fitted.values)
      pred <- data.frame(pred)
      names(pred) <- predictors[m]
      data <- cbind(data[names(data) != predictors[m]], pred)
      # predictor转换为逻辑回归的概率。由于线性假设,可能会发生校准误差。
      print(paste0(predictors[m], "converted to a probability with logistic regression. Due to linearity assumption, miscalibration may occur."))
    }
  }

  # THE predictor NAMES CANNOT BE EQUAL TO all OR none.
  # predictor名称不能是all或none
  if (length(predictors[predictors == "all" | predictors == "none"])) {
    stop("Prediction names cannot be equal to all or none.")
  }

  ################# CALCULATING NET BENEFIT #################
  ####################### 计算净获益 ########################

  N <- nrow(data)
  event.rate <- colMeans(data[outcome])

  # CREATING data.frame THAT IS ONE LINE PER threshold PER all AND none STRATEGY
  # 创建一个data.frame,每个阈值对应一行,分别对应"all"和"none"。
  nb <- data.frame(seq(from = xstart, to = xstop, by = xby))
  names(nb) <- "threshold"
  if (any(nb$threshold >= 1)) {
    warning("threshold >= 1 时 w = t/(1-t) = Inf，已剔除该阈值点", call. = FALSE)
    nb <- nb[nb$threshold < 1, , drop = FALSE]
  }
  interv <- nb
  # nb["all"] <- event.rate - (1 - event.rate) * nb$threshold / (1 - nb$threshold)
  # nb["none"] <- 0
  nb %>%
    mutate_dt(all = event.rate - (1 - event.rate) * nb$threshold / (1 - nb$threshold)) %>%
    mutate_dt(none = 0) %>%
   #mutate_dt() %>%
    data.frame() -> nb

  # OLD:Net Benefit = TPrate − FPrate × ( 1 − T )
  # NEW:Net Benefit = sensitivity × prevalence − ( 1 − specificity ) × ( 1 − prevalence ) × w
  # sensitivity=sens(),敏感性,真阳性率,所有实际为阳性的样本中,模型预测为阳性的比例
  # specificity=spec(),特异性,真阴性率,所有实际为阴性的样本中,模型预测为阴性的比例
  # prevalence,流行率,所有样本中实际为阳性的比例
  # w,在阈值概率下的获益与损失的比值,可以理解为一个副作用很强的干预对于阳性病人干预的获益是对阴性病人干预损失的倍数

  # True Positive(TP):真正类;样本的真实是正类,将其识别为正类
  # False Negative(FN):假负类;样本的真实是正类,将其识别为负类
  # False Positive(FP):假正类;样本的真实是负类,将其识别为正类
  # True Negative(TN):真负类;样本的真实是负类,将其识别为负类

  # CYCLING THROUGH EACH predictor AND CALCULATING NET BENEFIT
  # 循环遍历每个predictor并计算净获益
  for (m in seq_len(pred.n)) {
    for (r in 1:length(nb$threshold)) {
      w <- nb$threshold[r] / (1 - nb$threshold[r])
      nb[r, "w"] <- w
      # 计算在该阈值下被判断为正例的数量的数量
      TFP <- data[[predictors[m]]] >= nb$threshold[r]
      sum_T <- sum(TFP)
      # 计算在该阈值下被判断为反例的数量的数量
      TFN <- data[[predictors[m]]] < nb$threshold[r]
      sum_N <- sum(TFN)

      # COUNTING T POSITIVES AT EACH threshold
      # 在每个阈值下计算真正例TP/N真阳性率
      TP <- mean(data[TFP, outcome]) * sum_T

      # COUNTING F POSITIVES AT EACH threshold
      # 在每个阈值下计算误报数FP/N假阳性率
      FP <- (1 - mean(data[TFP, outcome])) * sum_T

      # COUNTING T NEGATIVE AT EACH threshold
      # 在每个阈值下计算真负例TN/N真阴性率
      TN <- (1 - mean(data[TFN, outcome])) * sum_N

      # COUNTING T NEGATIVE AT EACH threshold
      # 在每个阈值下计算真负例FN/N假阴性率
      FN <- mean(data[TFN, outcome]) * sum_N

      # setting TP and FP to 0 if no observations meet threshold prob.
      # 如果没有任何观测值满足阈值概率,则将真正例(TP)和假正例(FP)设为0
      if (sum_T == 0) {
        TP <- 0
        FP <- 0
      }
      if (sum_N == 0) {
        TN <- 0
        FN <- 0
      }
      TP_rate <- TP / N
      FP_rate <- FP / N
      TN_rate <- TN / N
      FN_rate <- FN / N
      #
      nb[r, "TP"] <- TP
      nb[r, "FP"] <- FP
      nb[r, "TN"] <- TN
      nb[r, "FN"] <- FN
      #
      nb[r, "TP_rate"] <- TP_rate
      nb[r, "FP_rate"] <- FP_rate
      nb[r, "TN_rate"] <- TN_rate
      nb[r, "FN_rate"] <- FN_rate
      # CALCULATING NET BENEFIT
      # 计算净获益
      ##################################### TP_rate − FP_rate × ( 1 − T )
      nb[r, predictors[m]] <- TP_rate - FP_rate * w - harm[m]
      ##################################### TP_rate × event.rate − (1 − TN_rate) × (1 − event.rate) × w
      nb[r, paste0(predictors[m], "_N")] <- TP_rate * event.rate - FN_rate * (1 - event.rate) * w - harm[m]
    }
    iv <- (nb[[predictors[m]]] - nb[["all"]]) * interventionper / (interv$threshold / (1 - interv$threshold))
    iv[!is.finite(iv)] <- NA_real_
    interv[[predictors[m]]] <- iv
    iv <- (nb[[paste0(predictors[m], "_N")]] - nb[["all"]]) * interventionper / (interv$threshold / (1 - interv$threshold))
    iv[!is.finite(iv)] <- NA_real_
    interv[[paste0(predictors[m], "_N")]] <- iv
  }

  # CYCLING THROUGH EACH predictor AND smooth NET BENEFIT AND INTERVENTIONS AVOIDED
  # 循环遍历每个predictor,平滑净获益和避免的干预措施
  for (m in seq_len(pred.n)) {
    if (smooth == T) {
      for (suf in c("", "_N")) {
        col <- paste0(predictors[m], suf)
        ok <- is.finite(nb[[col]])
        nb[ok, paste0(col, "_sm")] <- loess(nb[[col]][ok] ~ nb$threshold[ok], span = loess.span)$fitted
        ok2 <- is.finite(interv[[col]])
        interv[ok2, paste0(col, "_sm")] <- loess(interv[[col]][ok2] ~ interv$threshold[ok2], span = loess.span)$fitted
      }
    }
  }

  ###
  # graph
  ###

  # RETURNING RESULTS
  # 返回结果
  results <- list()
  results$N <- N
  results$predictors <- data.frame(cbind(predictors, harm, probability)) %>% data.table()
  names(results$predictors) <- c("predictor", "harm.applied", "probability")
  results$interventions.avoided.per <- interventionper
  results$net.benefit <- nb %>% data.table()
  results$interventions.avoided <- interv %>% data.table()
  # results$plot<-p

  return(results)
}
