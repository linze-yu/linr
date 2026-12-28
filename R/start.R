#' @title Start_creating
#' @description 项目开场：设全局 options、注册 showtext 字体、按任务加载常用包
#' @param x "mlr3verse" / "tidymodels" / "EDA"
#' @param font HOS 字体文件路径；默认取 getOption("linr.font")，文件不存在则跳过字体注册
#'   （避免 G:/ 这类 Windows 路径在别的机器上直接报错）
#' @return invisible(TRUE)
#' @export
Start_creating <- function(x, font = NULL) {
  x <- match.arg(x, c("mlr3verse", "tidymodels", "EDA"))
  options(timeout = 6000)

  if (is.null(font)) {
    font <- getOption("linr.font",
                      "G:/fonts/HarmonyOS Sans/HarmonyOS_Sans_SC/HarmonyOS_Sans_SC_Regular.ttf")
  }
  if (!is.na(font) && file.exists(font)) {
    showtext::font_add("HOS", font)
    showtext::showtext_auto()
    showtext::showtext_opts(dpi = 400)
  } else {
    message("字体文件不存在，跳过 HOS 注册（可用 options(linr.font = ...) 指定）")
  }

  need <- function(pkgs) {
    for (p in pkgs) {
      if (requireNamespace(p, quietly = TRUE)) {
        suppressPackageStartupMessages(library(p, character.only = TRUE))
      } else {
        message("缺少包，已跳过: ", p)
      }
    }
  }

  if (x == "mlr3verse") {
    need(c("tidymodels", "mlr3verse", "mlr3extralearners", "survival",
           "ggsurvfit", "distr6"))
    w1 <- max(1L, future::availableCores() %/% 4L)
    w2 <- max(1L, future::availableCores() %/% 8L)
    future::plan(list(
      future::tweak(future::multisession, workers = w1),
      future::tweak(future::multisession, workers = w2)
    ))
    options(mlr3.allow_utf8_names = TRUE)
    options(scipen = 999)
    options(digits = 10)
  }
  if (x == "tidymodels") {
    need(c("tidymodels", "survival", "vip"))
    all_cores <- parallel::detectCores(logical = FALSE)
    if (is.na(all_cores) || all_cores < 1) all_cores <- 1
    doParallel::registerDoParallel(cores = all_cores)
  }
  if (x == "EDA") {
    need(c("tidymodels", "mice", "gtsummary", "glmnet", "rms", "nomogramFormula",
           "survival", "ggsurvfit", "ComplexHeatmap", "circlize"))
  }
  message("Everything is ready!")
  invisible(TRUE)
}
