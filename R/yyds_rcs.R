#' 限制性立方样条（RCS）分析可视化函数
#'
#' 该函数基于 \pkg{rms} 包，对 Cox、Logistic 和线性回归模型中的限制性立方样条（Restricted Cubic Spline, RCS）进行建模分析与可视化。
#' 支持自动选择 knots 数量，支持置信区间、参考点、分布图与非线性检验。
#' 支持模型包括：
#' - `cph`: Cox 比例风险模型
#' - `lrm`: Logistic 回归模型
#' - `ols`: 线性回归模型
#'
#' @param fit 含一个 `rcs()` 暴露项的 `rms` 模型，支持 `cph`、`lrm` 和 `ols`。
#'   暴露项可放在协变量之前或之后。
#' @param ref_zero 逻辑值。是否设置参考点并计算相对效应（默认 `TRUE`）。
#'   - **Cox 模型**：若 `TRUE`，则 `fun = exp`，输出 “Hazard Ratio (vs Ref)”。
#'   - **Logistic 模型**：若 `TRUE`，则 `fun = exp` 输出 “Odds Ratio (vs Ref)”；否则 `plogis` 输出概率。
#'   - **线性模型**：若 `TRUE`，输出 “Difference in Y (vs Ref)”；否则输出预测值。
#' @param ref 数值型。参考点位置（默认 `NULL`，自动使用中位数）。仅在 `ref_zero = TRUE` 时生效。
#' @param dist_type 字符串，控制分布展示方式：
#'   - `"hist"`：直方图（默认）
#'   - `"density"`：密度曲线
#'   - `"none"`：不显示分布
#' @param rug 逻辑值。是否在 x 轴添加地毯图（默认 `FALSE`）。
#' @param color_dist 字符串。分布图颜色（默认 `"#374E55"`）。
#' @param color_rcs 字符串。RCS 曲线颜色（默认 `"#F79118"`）。
#' @param color_ribbon 字符串或 `NA`。置信区间填充颜色；默认 `NA`，由函数
#'   根据曲线颜色生成透明填充色。
#'
#' @return 返回一个包含以下元素的列表（不可见）：
#' - `plot`: ggplot2 图形对象（可以调用继续用\pkg{ggplot2}作图）
#' - `predictions`: 数据框，包含 x 值、预测值及其置信区间
#' - 输出RCS_info.txt 文件，记录打印信息
#'
#' 结果数据框具有以下属性：
#' - `p_overall`: 整体 P 值（来自 ANOVA）
#' - `p_nonlinear`: 非线性 P 值（来自 ANOVA）
#' - `Inflection_point`: 拐点位置（若检测到）
#' - `best_knot`: 最佳 knots 数量（若为自动选择）
#' - `model_type`: 模型类型（"cox"、"logistic"、"linear"）
#'
#' @examples
#' \dontrun{
#' library(rms)
#'
#' # Cox 模型
#' # 函数里会提取模型信息重新设置，这里仅为了顺利建模rcs()
#' options(datadist = NULL)
#' fit <- cph(Surv(time, status) ~ rcs(age) + sex, data = data)
#' yyds_rcs(fit)
#'
#' # Logistic 模型 + 指定参考点
#' fit <- lrm(death ~ rcs(bmi, 5), data = data)
#' yyds_rcs(fit, ref_zero = TRUE, ref = 22.5)
#'
#' # 线性模型，不设置参考点
#' fit <- ols(y ~ rcs(age, 4), data = data)
#' yyds_rcs(fit, ref_zero = FALSE)
#' }
#'
#' @importFrom rms Predict datadist cph lrm ols
#' @importFrom crayon green red yellow blue bold underline
#' @export
yyds_rcs <- function(fit, ref_zero = TRUE, ref = NULL,
                     dist_type = c("hist", "density","none"), rug = FALSE,
                     color_dist = "#374E55", color_rcs = "#F79118", color_ribbon = NA) {

  # 1. 识别模型类型 ----------------------------------------------------------
  model_type <- class(fit)[1]
  if (!model_type %in% c("cph", "lrm", "ols")) {
    stop("仅支持 cph (Cox), lrm (Logistic), ols (Linear) 模型")
  }

  # 2. 提取变量和数据 -------------------------------------------------------
  fit_formula <- stats::formula(fit)
  data <- eval(fit$call$data, envir = parent.frame())
  vars <- intersect(all.vars(fit_formula), names(data))
  data <- na.omit(data[, vars, drop = FALSE])

  # 3. 用拟合模型记录的变量名定位样条项，与公式顺序无关。
  xvar <- fit$Design$name[fit$Design$assume == "rcspline"]
  if (length(xvar) != 1L) stop("请在模型中指定一个 rcs() 暴露项。")
  terms_used <- as.list(attr(stats::terms(fit), "variables"))[-1L]
  spline <- Filter(function(term) {
    is.call(term) && identical(utils::tail(as.character(term[[1L]]), 1L), "rcs") &&
      identical(term[[2L]], as.name(xvar))
  }, terms_used)
  if (length(spline) != 1L) stop("无法定位 rcs() 暴露项。")

  if (model_type == "cph") {
    O <- vars[2]
  } else {
    O <- vars[1]
  }

  # 定义一个辅助函数，同时输出到控制台和文件
  dual_cat <- function(..., file = "RCS_info.txt", append = TRUE) {
    cat(... )  # 输出到控制台
    clean_text <- gsub("\033\\[[0-9;]+m", "", paste0(...))
    cat(clean_text, file = file, append = append)  # 输出到文件
  }

  # 4. 打印基础信息 --------------------------------------------------------
  dual_cat(paste0(crayon::blurred("\n------------------------------------------")," 基础信息 \n"))
  dual_cat(blue("Model type  :", model_type, "\n"))
  dual_cat("Sample size :", nrow(data), "\n")
  dual_cat("Outcome     :", O, "\n")
  dual_cat("Exposure    :", xvar, "\n")
  dual_cat("median      :", round(median(data[[xvar]]), 3), "\n")


  # 5. 设置datadist和参考点 -------------------------------------------------
  dd <- datadist(data)
  if (ref_zero == TRUE) {
    if (!is.null(ref)) {
      dd$limits[[xvar]][2] <- ref
      dual_cat(red(paste0("参考点       :手动指定 ref =", ref, "\n")))
    } else {
      dual_cat(red("参考点       :中位数(默认) \n"))
    }
  } else {
    dual_cat(red("参考点       :无 \n"))
  }
  previous <- options(datadist = dd)
  on.exit(options(previous), add = TRUE)

  # 仅在 rcs(x) 未指定结点时比较不同结点数，保留原公式的其他项。
  has_knot <- length(spline[[1L]]) > 2L

  dual_cat(paste0(crayon::blurred("------------------------------------------")," Knots选择 \n"))
  if (!has_knot) {
    set_knots <- function(term, k) {
      if (identical(term, spline[[1L]])) term[[3L]] <- k
      else if (is.call(term)) term <- as.call(lapply(term, set_knots, k = k))
      term
    }
    fits <- lapply(3:7, function(k) {
      formula_rcs <- stats::as.formula(call("~", fit_formula[[2L]], fit_formula[[3L]]),
                                       env = environment(fit_formula))
      formula_rcs[[3L]] <- set_knots(formula_rcs[[3L]], k)

      switch(model_type,
             "cph" = cph(formula_rcs, data = data, x = TRUE, y = TRUE, surv = TRUE),
             "lrm" = lrm(formula_rcs, data = data, x = TRUE, y = TRUE),
             "ols" = ols(formula_rcs, data = data, x = TRUE, y = TRUE))
    })
    aics <- sapply(fits, AIC)

    # 打印格式化表格
    dual_cat("+--------+----------+----------+----------+----------+----------+\n")
    dual_cat("| Knots  |    3     |    4     |    5     |    6     |    7     |\n")
    dual_cat("+--------+----------+----------+----------+----------+----------+\n")
    dual_cat(sprintf("|  AIC   | %8.2f | %8.2f | %8.2f | %8.2f | %8.2f |\n",
                     aics[1], aics[2], aics[3], aics[4], aics[5]))
    dual_cat("+--------+----------+----------+----------+----------+----------+\n")

    best_k <- which.min(aics)
    fit_rcs <- fits[[best_k]]
    used_knot <- best_k + 2
    dual_cat(red(paste0("选用最佳 knots 数量: ", used_knot, "（AIC 最小）\n")))
  } else {
    fit_rcs <- fit
    used_knot <- length(fit_rcs$Design$parms[[xvar]])
    dual_cat(red(paste0("手动指定的 knots 数量: ", used_knot, "\n")))
    dual_cat(paste0("对应模型 AIC: ", round(AIC(fit_rcs), 2), "\n"))
  }

  # 8. anova 得到 p 值 ------------------------------------------------------
  dual_cat(paste0(crayon::blurred("------------------------------------------")," P值结果 \n"))
  aov <- stats::anova(fit_rcs)
  tests <- attr(aov, "vinfo")
  exposure_p <- function(type) {
    hit <- vapply(tests, function(test) {
      identical(test$name, xvar) && test$type %in% type
    }, logical(1))
    if (sum(hit) != 1L) stop("无法唯一定位 ", xvar, " 的 ", type[1L], " 检验。")
    unname(aov[hit, "P"])
  }
  p_overall <- exposure_p(c("main effect", "combined effect"))
  p_nonlinear <- exposure_p("nonlinear")
  dual_cat(sprintf("P_overall    = %.4g\n", p_overall))
  dual_cat(sprintf("P_nonlinear  = %.4g\n", p_nonlinear))


  # 9. 模型特异性设置 ------------------------------------------------------
  if (model_type == "cph") {
    fun <- exp
    ylab <- if (ref_zero) "Hazard Ratio (vs Ref)" else "HR (95% CI)"
    hline <- 1
  } else if (model_type == "lrm") {
    fun <- if (ref_zero) exp else plogis
    ylab <- if (ref_zero) "Odds Ratio (vs Ref)" else "Probability"
    hline <- if (ref_zero) 1 else NULL
  } else if (model_type == "ols") {
    fun <- NULL
    ylab <- if (ref_zero) "Difference in Y (vs Ref)" else "Predicted Y"
    hline <- if (ref_zero) 0 else NULL
  }


  # 10. 生成预测值 ----------------------------------------------------------
  p <- do.call(Predict, list(fit_rcs, as.name(xvar), ref.zero = ref_zero, fun = fun))

  # 找到 yhat 的最小值和最大值
  min_yhat <- which.min(p$yhat)
  max_yhat <- which.max(p$yhat)
  min_x <- p[[xvar]][min_yhat]
  max_x <- p[[xvar]][max_yhat]

  # 11. 拐点检测逻辑 -------------------------------------------------------
  dual_cat(paste0(crayon::blurred("------------------------------------------")," 拐点观察 \n"))
  # 如果最小值或最大值在中间段，则返回对应的 x 值作为拐点
  if (min_x > quantile(p[[xvar]], 0.05) && min_x < quantile(p[[xvar]], 0.95)) {
    Inflection_point <- min_x
    dual_cat(sprintf("Inflection point (yhat 最小点) = %.3f\n", Inflection_point))
  } else if (max_x > quantile(p[[xvar]], 0.05) && max_x < quantile(p[[xvar]], 0.95)) {
    Inflection_point <- max_x
    dual_cat(sprintf("Inflection point (yhat 最大点) = %.3f\n", Inflection_point))
  } else {
    Inflection_point <- NA  # 没有拐点
    dual_cat(sprintf("没有观察到显著拐点\n"))
  }

  # 添加属性
  attr(p, "p_overall") <- p_overall
  attr(p, "p_nonlinear") <- p_nonlinear
  attr(p, "Inflection_point") <- Inflection_point
  attr(p, "best_knot") <- used_knot
  attr(p, "model_type") <- model_type

  dual_cat(paste0(crayon::blurred("====================================================")," \n\n"))

  # 12. 绘图设置 -----------------------------------------------------------
  # 1. 计算密度或直方图数据
  if ("hist" %in% dist_type) {
    hist_data <- graphics::hist(data[[xvar]], plot = FALSE, breaks = 30)  # breaks控制分箱数
    hist_df <- data.frame(
      xmin = head(hist_data$breaks, -1),  # 每组左边界
      xmax = tail(hist_data$breaks, -1),  # 每组右边界
      density = hist_data$density         # 使用密度值（与回归曲线比例匹配）
    )

    range_y <- range(c(p$lower, p$upper), na.rm = TRUE)
    scale_factor <- diff(range_y) / max(hist_df$density, na.rm = TRUE) * 0.8  # 添加比例系数

    plot_histogram <- ggplot2::geom_rect(data = hist_df,
                                aes(xmin = xmin, xmax = xmax,
                                    ymin = min(range_y) - diff(range_y)*0.1,  # 从Y轴最小值开始
                                    ymax = min(range_y) - diff(range_y)*0.1 + density * scale_factor),
                                fill = color_dist, alpha = 0.1, color = "white")
  } else if ("density" %in% dist_type) {
    dens <- density(data[[xvar]], na.rm = TRUE)
    density_df <- data.frame(A_BMI = dens$x, density = dens$y)

    range_y <- range(c(p$lower, p$upper), na.rm = TRUE)
    scale_factor <- diff(range_y) / max(density_df$density, na.rm = TRUE) * 0.8  # 添加比例系数

    plot_histogram <- ggplot2::geom_polygon(data = density_df,
                                   aes(x = A_BMI,
                                       y = min(range_y) - diff(range_y)*0.1 + density * scale_factor),  # 从Y轴最小值开始
                                   fill = color_dist, alpha = 0.1)
  } else if ("none" %in% dist_type) {
    scale_factor <- 1
    plot_histogram <- NULL
  }

  rug_layer <- if (rug) {
    list(ggplot2::geom_rug(data = data, aes(x = .data[[xvar]]), sides = "b", color = color_dist,
                  alpha = 0.1))
  } else {
    list()
  }

  ref_point <- if (ref_zero == TRUE) {
    point_x <- if (!is.null(ref)) ref else median(data[[xvar]])

    # 从预测数据中找到对应 x 值的 y 值
    point_data <- p[p[[xvar]] == point_x, ]

    # 如果精确匹配不到，找最接近的
    if (nrow(point_data) == 0) {
      idx <- which.min(abs(p[[xvar]] - point_x))
      point_data <- p[idx, ]
      point_x <- point_data[[xvar]]  # 使用实际匹配到的 x 值
    }

    point_y <- point_data$yhat  # 曲线上的 y 值

    # 生成标签文字
    label_text <- if (!is.null(ref)) {
      paste0("ref = ", sprintf("%.3f", ref))
    } else {
      paste0("median = ", sprintf("%.3f", median(data[[xvar]])))
    }

    list(
      # 圆点标记（落在曲线上）
      ggplot2::geom_point(data = data.frame(x = point_x, y = point_y),
                 aes(x = x, y = y),
                 shape = 21,        # 带边框的圆
                 size = 4,
                 fill = color_rcs,  # 橙色填充
                 color = color_rcs,   # 白色边框
                 stroke = 1,
                 show.legend = FALSE),
      # 文字标签（放在圆点旁边）
      geom_text(data = data.frame(x = point_x, y = point_y),
                aes(x = x, y = y,
                    label = label_text),
                vjust = -5,   # 负值：向上；正值：向下
                hjust = 0.5,    # 0.5 表示水平居中
                size = 4.5)
    )
  } else {
    list()
  }



  hline_layer <- if (ref_zero == TRUE && !is.null(hline)) {
    ggplot2::geom_hline(yintercept = hline, linetype = "dashed")
  } else {
    NULL
  }

  # 2. 创建图形 -----------------------------------------------------------
  plot_rcs<-ggplot() +
    # 直方图或密度图
    plot_histogram +
    # 地毯线
    rug_layer +
    # 主回归曲线和置信区间
    ggplot2::geom_line(data = p, aes(x = .data[[xvar]], y = yhat), color = color_rcs, linewidth = 1) +
    ggplot2::geom_line(data = p, aes(x = .data[[xvar]], y = lower), color = color_rcs, linewidth = 0.5) +
    ggplot2::geom_line(data = p, aes(x = .data[[xvar]], y = upper), color = color_rcs, linewidth = 0.5) +
    ggplot2::geom_ribbon(data = p, aes(x = .data[[xvar]], ymin = lower, ymax = upper),
                fill = color_ribbon) +
    # 添加垂直线
    ref_point +

    # 添加参考线
    hline_layer +
    # 添加文本注释
    geom_text(aes(x = -Inf, y = Inf,
                  label = ifelse(p_overall < 0.001,
                                 paste0("italic('P for overall < 0.001')"),
                                 paste0("italic('P for overall = ", sprintf("%.3f", p_overall), "')"))),
              parse = TRUE, hjust = -0.1, vjust = 2, size = 4.5) +
    geom_text(aes(x = -Inf, y = Inf,
                  label = ifelse(p_nonlinear < 0.001,
                                 paste0("italic('P for nonlinearity < 0.001')"),
                                 paste0("italic('P for nonlinearity = ", sprintf("%.3f", p_nonlinear), "')"))),
              parse = TRUE, hjust = -0.1, vjust = 4, size = 4.5) +

    # 双Y轴设置
    scale_y_continuous(
      name = ylab,
      breaks = function(x) {
        b <- scales::pretty_breaks(n = 5)(x)
        b <- sort(unique(c(b, hline)))
        b
      },
      expand = ggplot2::expansion(mult = c(0.05, 0.2))  # 上下各扩展10%的空间
    ) +
    labs(title = NULL, x = xvar) +
    ggplot2::theme_bw() +
    theme(
      panel.grid = element_blank(),
      # 增加坐标轴标题与轴线的距离
      axis.title.x = element_text(margin = margin(t = 10)),  # x轴标题向上偏移10pt
      axis.title.y = element_text(margin = margin(r = 10)),  # y轴标题向右偏移10pt
      # 可选：增加刻度标签与轴线的距离
      axis.text.x = element_text(margin = margin(t = 5)),
      axis.text.y = element_text(margin = margin(r = 5))
    )
  # 显示图形
  print(plot_rcs)
  # 返回结果
  invisible(list(predictions = p, plot = plot_rcs))
}
