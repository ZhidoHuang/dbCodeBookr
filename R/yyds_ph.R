#' Cox 模型的比例风险假设检验与 Schoenfeld 残差图
#'
#' 对已拟合的 Cox 模型逐项检验比例风险假设，并给出全局检验。
#' 多分类变量整体检验，每个模型项对应一行结果和一幅图。
#'
#' @param model 由 `survival::coxph()` 拟合的模型。请在将模型转为回归表前调用。
#' @param plot 默认 `TRUE`，生成残差图。仅需检验结果时设为 `FALSE`。
#' @param vars 要绘图的模型项名称，默认绘制全部。可从 `table$Variable` 中选取。
#'   只影响绘图范围，检验始终基于完整模型。全局检验 `GLOBAL` 只出现在表中。
#'
#' @details
#' 使用 [survival::cox.zph()] 的默认 Kaplan-Meier 时间变换。
#' 横轴刻度沿用原随访时间单位，间距按变换后的时间确定。
#' 图中显示缩放后的 Schoenfeld 残差、平滑曲线及其上下两个标准误的范围。
#' 比例风险假设成立时，系数应随时间保持稳定。
#' 本函数不提供复杂抽样设计校正的比例风险检验。
#'
#' @return 包含以下元素的列表。
#' - `table` 每个模型项及 GLOBAL 的卡方统计量、自由度和 P 值，保留原始精度。
#' - `plot` 可由 `ggplot2::ggsave()` 保存的图。若 `plot = FALSE` 则为 `NULL`。
#' - `test` 原始 `cox.zph` 对象。
#'
#' @examples
#' fit <- survival::coxph(
#'   survival::Surv(time, status) ~ age + factor(sex),
#'   data = survival::lung
#' )
#' ph <- yyds_ph(fit)
#' ph$table
#' ph$plot
#' yyds_ph(fit, vars = "age")$plot
#' yyds_ph(fit, plot = FALSE)$table
#'
#' @importFrom rlang .data
#' @export
yyds_ph <- function(model, plot = TRUE, vars = NULL) {
  if (inherits(model, "svycoxph")) {
    stop("svycoxph 需要考虑抽样设计的检验，不能直接使用普通 Cox 检验的 P 值。")
  }
  if (!inherits(model, "coxph")) {
    stop("请传入 coxph() 拟合的模型，在 yyds_table2() 制表前调用。")
  }

  test <- survival::cox.zph(model)
  tab <- data.frame(
    Variable = rownames(test$table),
    Chisq = test$table[, "chisq"],
    df = test$table[, "df"],
    `P-value` = test$table[, "p"],
    row.names = NULL,
    check.names = FALSE
  )
  figure <- if (plot) ph_residual_plot(test, vars) else NULL
  list(table = tab, plot = figure, test = test)
}

ph_residual_plot <- function(test, vars) {
  terms <- colnames(test$y)
  if (is.null(vars)) vars <- terms
  if (!is.character(vars) || !length(vars) || !all(vars %in% terms)) {
    stop("vars 请选择可绘图的模型项。可选项为 ", paste(terms, collapse = ", "))
  }
  vars <- unique(vars)
  p <- test$table[vars, "p"]
  p_label <- ifelse(p < 0.001, "P < 0.001", sprintf("P = %.3f", p))
  panels <- factor(vars, levels = vars, labels = paste(vars, p_label, sep = "\n"))
  points <- data.frame(
    panel = rep(panels, each = length(test$x)),
    x = test$x,
    y = as.vector(test$y[, vars, drop = FALSE])
  )

  # 直接提取 survival 的平滑曲线和标准误范围，避免另行拟合。
  curves <- lapply(seq_along(vars), function(i) {
    line <- graphics::plot(test, var = vars[i], plot = FALSE)
    data.frame(
      panel = panels[i], x = line$x, y = line$y[, 1],
      upper = line$y[, 2], lower = line$y[, 3]
    )
  })
  curves <- do.call(rbind, curves)
  ticks <- seq(min(test$x), max(test$x), length.out = 5)
  at <- unique(vapply(ticks, function(x) which.min(abs(test$x - x)), integer(1)))

  ggplot2::ggplot(points, ggplot2::aes(x = .data$x, y = .data$y)) +
    ggplot2::geom_point(size = 0.65, alpha = 0.23, colour = "#526779", na.rm = TRUE) +
    ggplot2::geom_ribbon(
      data = curves, ggplot2::aes(ymin = .data$lower, ymax = .data$upper),
      fill = "#098578", alpha = 0.18
    ) +
    ggplot2::geom_line(data = curves, colour = "#00695F", linewidth = 0.85) +
    ggplot2::facet_wrap(~panel, scales = "free_y") +
    ggplot2::scale_x_continuous(breaks = test$x[at], labels = signif(test$time[at], 3)) +
    ggplot2::labs(x = "Follow-up time (KM scale)", y = expression(beta(t))) +
    ggplot2::theme_classic(base_size = 11) +
    ggplot2::theme(
      strip.background = ggplot2::element_blank(),
      strip.text = ggplot2::element_text(hjust = 0, colour = "#24384A", lineheight = 1.12),
      axis.line = ggplot2::element_line(colour = "#84929B", linewidth = 0.35),
      axis.ticks = ggplot2::element_line(colour = "#84929B", linewidth = 0.35)
    )
}
