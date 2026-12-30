#' 分层回归分析与森林图绘制
#'
#' @description
#'   - 该函数用于进行亚组分析并绘制森林图，支持Cox比例风险模型。
#'   - 支持Cox比例风险模型、逻辑回归、泊松回归和线性回归。
#'
#' @param data 数据框（data.frame），包含所有分析所需变量。普通回归分析使用。
#' @param design survey 包创建的复杂抽样设计对象。若提供，则自动使用
#'   `survey::svycoxph()` 或 `survey::svyglm()` 进行复杂抽样加权亚组分析，
#'   此时 `data` 可省略。
#' @param time 生存分析中的随访时间变量。若进行 Cox 回归必须提供。
#' @param family_type 回归模型族类。支持 "binomial"（二项）、
#'   "poisson"（泊松）、"gaussian"（高斯）。`design` 加权模式下也支持
#'   "quasibinomial" 和 "quasipoisson"。若为生存分析则设为 NULL。
#' @param status 状态变量，用于表示事件是否发生（0/1）。
#' @param exposure 暴露变量，可以是分类变量或连续变量。
#' @param adjust_vars 向模型中加入的协变量（字符串向量）。
#' @param stratify_vars 用于分层分析的变量（字符串向量）。
#' @param ref 是否在森林图中展示参照组。默认为 FALSE。各亚组参照组不同时保留参照行。
#' @param plot_type 图类型 c(1,2,3)。
#' @param plot_column 用于绘图的列索引，可自选展示列和排序。
#' @param xlim X轴范围，用于控制森林图的显示范围。
#' @param ticks_at X轴刻度点，用于控制森林图的坐标刻度。
#'
#' @return 返回一个列表：`table` 为格式化后的回归结果汇总表，`plot` 为森林图对象。
#'   森林图的点和区间使用模型原始估计值，表格中的数值保留两位小数。
#'
#' @details
#'   - 若指定 `time`，则进行 Cox 生存分析。
#'   - 若指定 `family_type`，则按指定族类进行广义线性模型分析。
#'   - `time`和`family_type`不能同时出现。
#'   - 普通模型的交互作用 P 值通过 `yyds_pforinteraction()` 进行 LRT；复杂抽样
#'     design 模型通过 `survey::regTermTest()` 进行 Wald 检验。两种分支采用相同的
#'     控制台提示、P 值格式和结果表位置。
#'   - 普通和加权分析均按各亚组实际入模记录统计 `total_event_N` 和
#'     `Events, n/N`。仅展示该亚组有记录的暴露水平。
#'   - 普通分支和 `design` 加权分支共用同一套森林图生成逻辑。
#'
#' @examples
#' # 加载必要的包
#' library(survival)
#' library(dplyr)
#' library(forestploter)
#'
#' # 创建随机生存数据
#' set.seed(123)
#' n <- 500
#' survival_data <- data.frame(
#'   id = 1:n,
#'   #' 治疗组(0=对照组, 1=治疗组)
#'   treatment = sample(c(0,1), n, replace = TRUE),
#'   #' 年龄(20-80岁)
#'   age = round(runif(n, 20, 80)),
#'   #' 性别(0=女, 1=男)
#'   sex = sample(c(0,1), n, replace = TRUE),
#'   #' 疾病分期(I,II,III)
#'   stage = sample(c("I","II","III"), n, replace = TRUE, prob = c(0.3,0.4,0.3)),
#'   #' 肿瘤部位(A,B)
#'   site = sample(c("A","B"), n, replace = TRUE),
#'   #' 生存时间(1-60个月)
#'   time = round(runif(n, 1, 60)),
#'   #' 事件状态(0=删失, 1=事件)
#'   status = sample(c(0,1), n, replace = TRUE, prob = c(0.2,0.8))
#' )
#'
#' # 将分类变量转为因子
#' survival_data$treatment <- factor(survival_data$treatment, levels = c(0,1), labels = c("Control", "Treatment"))
#' survival_data$sex <- factor(survival_data$sex, levels = c(0,1), labels = c("Female", "Male"))
#' survival_data$stage <- factor(survival_data$stage, levels = c("I","II","III"))
#' survival_data$site <- factor(survival_data$site)
#' #' 进行亚组分析
#' result_cox <- yyds_sub_analysis(
#'   data = survival_data,
#'   time = "time",
#'   status = "status",
#'   exposure = "treatment",
#'   adjust_vars = c("age", "sex"),
#'   stratify_vars = c( "site"),
#'   ref = FALSE,
#'   plot_type = 2,
#'   xlim = c(0.1, 10),
#'   ticks_at = c(0.1, 1, 5, 10)
#' )
#'
#' # 查看结果表格
#' head(result_cox)
#'
#' ##
#' set.seed(123)
#' n <- 400
#' bina_data <- data.frame(
#'   id = 1:n,
#'   #' 治疗组(0=对照组, 1=治疗组)
#'   treatment = sample(c(0,1), n, replace = TRUE),
#'   #' 年龄(20-80岁)
#'   age = round(runif(n, 20, 80)),
#'   #' 性别(0=女, 1=男)
#'   sex = sample(c(0,1), n, replace = TRUE),
#'   #' 疾病严重程度(轻,中,重)
#'   severity = sample(c("Mild","Moderate","Severe"), n, replace = TRUE, prob = c(0.4,0.4,0.2)),
#'   #' 并发症(无,有)
#'   complication = sample(c("No","Yes"), n, replace = TRUE),
#'   #' 治疗结果(0=失败, 1=成功)
#'   outcome = sample(c(0,1), n, replace = TRUE, prob = c(0.3,0.7))
#' )
#'
#' # 将分类变量转为因子
#' bina_data$treatment <- factor(bina_data$treatment, levels = c(0,1), labels = c("Placebo", "Active"))
#' bina_data$sex <- factor(bina_data$sex, levels = c(0,1), labels = c("Female", "Male"))
#' bina_data$severity <- factor(bina_data$severity, levels = c("Mild","Moderate","Severe"))
#' bina_data$complication <- factor(bina_data$complication)
#'
#' # 进行亚组分析
#' result_logistic <- yyds_sub_analysis(
#'   data = bina_data,
#'   family_type = "binomial",
#'   status = "outcome",
#'   exposure = "treatment",
#'   adjust_vars = c("age", "sex"),
#'   stratify_vars = c("severity", "complication"),
#'   ref = TRUE,
#'   plot_type = 3,
#'   xlim = c(0.1, 20),
#'   ticks_at = c(0.1, 1, 5, 10, 20)
#' )
#'
#' # 查看结果表格
#' head(result_logistic)
#'
#' @export
#'
yyds_sub_analysis <- function(data = NULL,
                              design = NULL,
                              time = NULL,
                              family_type = NULL,
                              status,
                              exposure,
                              adjust_vars,
                              stratify_vars,
                              ref = FALSE,
                              plot_type = 1,
                              plot_column = NULL,
                              xlim = NULL,
                              ticks_at = NULL) {

  # time和family_type不能同时为NULL,也不能同时存在
  if (is.null(time) && is.null(family_type)) {
    stop("\n Either 'time' or 'family_type' must be provided.")
  } else if (!is.null(time) && !is.null(family_type)) {
    stop("\n 'time' and 'family_type' cannot both be provided.")
  }

  info <- list(type = "subgroup", outcome = status, exposure = exposure, adjust = adjust_vars,
               weighted = !is.null(design))
  bt <- function(x) paste0("`", x, "`")

  standardize_family <- function(family_type) {
    if (is.null(family_type)) return(NULL)
    family_type <- trimws(tolower(family_type))
    switch(family_type,
           "binomial" = binomial(),
           "quasibinomial" = quasibinomial(),
           "poisson" = poisson(),
           "quasipoisson" = quasipoisson(),
           "gaussian" = gaussian(),
           stop("\n Unsupported family_type type."))
  }

  # 每个模型单独取暴露和总人数。同名亚组不会跨分层合计。
  extract_exposure_rows <- function(fit) {
    tab <- regression_table(
      fit, effect_digits = 2, p_digits = 3, full = TRUE, event = TRUE,
      time_unit = NULL, rate_per = NULL, keep_precision = TRUE
    )
    mf <- stats::model.frame(fit)
    x <- mf[[exposure]]
    if (is.factor(x) || is.character(x)) {
      # 只取该变量标题下、实际进入模型的水平，不按全数据的水平数截行。
      block <- cumsum(!startsWith(tab$Variable, "  "))
      header <- match(exposure, tab$Variable)
      levels_used <- paste0("  ", unique(as.character(x)))
      keep <- !is.na(header) & block == block[header] & tab$Variable %in% levels_used
    } else {
      keep <- tab$Variable == exposure
    }
    out <- tab[keep, , drop = FALSE]
    if (nrow(out) == 0L) return(out)
    out$p_interaction <- NA_character_
    out$total_event_N <- if (!is.null(time) || family_type %in% c("binomial", "quasibinomial")) {
      events <- fitted_event_status(stats::model.response(mf))
      paste0(sum(events), "/", nrow(mf))
    } else {
      nrow(mf)
    }
    out
  }

  draw_forest <- function(p) {
    tryCatch(
      print(p),
      error = function(e) {
        grid::grid.newpage()
        grid::grid.draw(p)
      }
    )
    invisible(p)
  }

  make_forest_plot <- function(dt_plot) {
    dt_plot$Stratum <- factor(dt_plot$Stratum, levels = unique(dt_plot$Stratum))
    dt_plot$Subgroup <- paste0("     ", dt_plot$Subgroup)
    dt_plot <- dt_plot %>%
      group_by(Stratum, .drop = FALSE) %>%
      dplyr::do({
        a <- .$Stratum[1]
        b <- .$p_interaction[1]
        .$p_interaction[1] <- NA

        new_row <- .[1, ]
        new_row[-(8:10)] <- ""
        new_row[8:10] <- NA_real_
        new_row$Stratum <- a
        new_row$Subgroup <- a
        new_row$p_interaction <- b

        rbind(new_row, .)
      }) %>%
      dplyr::ungroup()

    extreme_idx <- is.infinite(dt_plot[[8]]) | is.na(dt_plot[[8]]) |
      is.infinite(dt_plot[[9]]) | is.na(dt_plot[[9]]) |
      is.infinite(dt_plot[[10]]) | is.na(dt_plot[[10]])

    if (any(extreme_idx, na.rm = TRUE)) {
      dt_plot[extreme_idx, 8:10] <- NA
    }

    dt_plot$`         Forestplot` <- paste(rep(" ", 20), collapse = " ")
    dt_plot$p_interaction <- ifelse(is.na(dt_plot$p_interaction), " ", dt_plot$p_interaction)
    dt_plot$sign <- ifelse(is.na(dt_plot$sign), " ", dt_plot$sign)
    dt_plot <- dt_plot[, c(1, 2, 3, 4, 5, 6, 13, 11, 12, 7, 8, 9, 10)]

    theme_forest <- forestploter::forest_theme(base_size = 10)

    if (!ref) {
      is_ref <- dt_plot[[5]] %in% "Ref"
      refs <- unique(trimws(dt_plot[[3]][is_ref]))
      if (length(refs) == 1L) {
        colnames(dt_plot)[3] <- paste0(" (vs. ", refs, ")")
        dt_plot <- dt_plot[!is_ref, ]
      }
    }

    if (!is.null(time) || family_type %in% c("binomial", "quasibinomial", "poisson", "quasipoisson")) {
      ref_line <- 1
    } else if (family_type == "gaussian") {
      ref_line <- 0
    }

    if (!is.null(plot_column)) {
      column <- plot_column
      ci_column <- grep("Forestplot", colnames(dt_plot[, column]))
      if (length(ci_column) == 0) {

        message("\n 注意：plot_column 不要删掉7，为画图区域")
        ci_column <- 1
      }
    } else {
      column <- c(1, 2, 3, 4, 5, 6, 7, 8)
      ci_column <- 7
    }

    if (is.null(xlim) || is.null(ticks_at)) {
      all_estimates <- c(dt_plot[[11]], dt_plot[[12]], dt_plot[[13]])
      all_estimates <- all_estimates[is.finite(all_estimates)]

      if (length(all_estimates) == 0) {
        if (!is.null(time) || family_type %in% c("binomial", "quasibinomial", "poisson", "quasipoisson")) {
          xlim_auto <- c(0.5, 1.5)
        } else {
          xlim_auto <- c(-1, 1)
        }
      } else {
        data_min <- min(all_estimates)
        data_max <- max(all_estimates)
        padding <- (data_max - data_min) * 0.2
        if (!is.finite(padding) || padding == 0) padding <- max(abs(data_max), 1) * 0.2
        xlim_auto <- c(data_min - padding, data_max + padding)
      }

      ticks_auto <- pretty(xlim_auto, n = 5)
    }

    final_xlim <- if (!is.null(xlim)) xlim else xlim_auto
    final_ticks_at <- if (!is.null(ticks_at)) ticks_at else ticks_auto

    p <- suppressWarnings(forestploter::forest(
      dt_plot[, column],
      est = list(dt_plot[[11]]),
      lower = list(dt_plot[[12]]),
      upper = list(dt_plot[[13]]),
      size = 0.5,
      ci_column = ci_column,
      ref_line = ref_line,
      arrow_la = c("Low risk", "High risk"),
      xlim = final_xlim,
      ticks_at = final_ticks_at,
      theme = theme_forest
    ))

    p <- forestploter::add_border(p, part = "header", gp = grid::gpar(lwd = 1, col = "black"))

    if (plot_type == 2) {
      group_start <- c(1, which(dt_plot$Subgroup[-1] != dt_plot$Subgroup[-length(dt_plot$Subgroup)]) + 1)
      group_id <- rep(seq_along(group_start), diff(c(group_start, length(dt_plot$Subgroup) + 1)))
      class1_rows <- which(group_id %% 2 == 1)
      class2_rows <- which(group_id %% 2 == 0)

      p <- forestploter::edit_plot(p, row = class2_rows,
                                   which = "background",
                                   gp = grid::gpar(fill = "white"))
      p <- forestploter::edit_plot(p, row = class1_rows,
                                   which = "background",
                                   gp = grid::gpar(fill = "#EFF3F2"))
    }

    if (plot_type == 3) {
      group_start <- c(1, which(dt_plot$Stratum[-1] != dt_plot$Stratum[-length(dt_plot$Stratum)]) + 1)
      group_id <- rep(seq_along(group_start), diff(c(group_start, length(dt_plot$Stratum) + 1)))
      class1_rows <- which(group_id %% 2 == 1)
      class2_rows <- which(group_id %% 2 == 0)

      p <- forestploter::edit_plot(p, row = class2_rows,
                                   which = "background",
                                   gp = grid::gpar(fill = "white"))
      p <- forestploter::edit_plot(p, row = class1_rows,
                                   which = "background",
                                   gp = grid::gpar(fill = "#EFF3F2"))
    }

    attr(p, "plot_data") <- dt_plot
    p
  }

  finish_results <- function(groups) {
    dt_plot <- dplyr::bind_rows(groups, .id = "Stratum")
    if (!nrow(dt_plot)) stop("没有可估计的亚组结果。")
    result_table <- dt_plot[, c("Stratum", "Subgroup", exposure, "total_event_N",
                                "Events, n/N", names(dt_plot)[5L], "p-value", "sign", "p_interaction")]
    result_table$Stratum <- factor(result_table$Stratum, levels = unique(result_table$Stratum))
    result_table$Subgroup <- paste0("      ", result_table$Subgroup)
    result_table <- result_table %>%
      group_by(Stratum, .drop = FALSE) %>%
      dplyr::do({
        header <- .[1L, ]
        header[] <- NA
        header$Stratum <- .$Stratum[1L]
        header$Subgroup <- .$Stratum[1L]
        header$p_interaction <- .$p_interaction[1L]
        .$p_interaction[1L] <- NA
        rbind(header, .)
      }) %>%
      dplyr::ungroup()

    p <- make_forest_plot(dt_plot)
    draw_forest(p)
    attr(result_table, "yyds") <- info
    invisible(list(table = result_table, plot = p))
  }

  # ==================== 复杂抽样加权亚组分析 ====================
  if (!is.null(design)) {
    if (!requireNamespace("survey", quietly = TRUE)) {
      stop("使用 design 参数需要安装 survey 包。")
    }

    if (exposure %in% adjust_vars) {
      stop("\n The exposure '", exposure, "' variable should not be included in 'adjust_vars'.")
    }
    if (exposure %in% stratify_vars) {
      stop("\n The exposure '", exposure, "' variable should not be included in 'stratify_vars'.")
    }

    design_vars <- names(design$variables)
    check_vars <- c(status, time, exposure, adjust_vars, stratify_vars)
    missing_vars <- setdiff(check_vars, design_vars)
    if (length(missing_vars) > 0) {
      stop("\n The following variables are not in design$variables: ", paste(missing_vars, collapse = ", "))
    }

    if (!is.null(time) || family_type %in% c("binomial", "quasibinomial")) {
      status_values <- unique(na.omit(design$variables[[status]]))
      if (length(status_values) != 2) {
        stop("\n For survival analysis or binomial family, status '", status, "' must be a binary variable.")
      }
    }

    family_obj <- standardize_family(family_type)
    res_all <- list()
    fmt_formula <- function(f) paste(deparse(f), collapse = " ")
    cat_svy_failure <- function(stage, sub, lv = NULL, formula = NULL, reason = NULL,
                                endpoint_lines = character(),
                                covariate_lines = character()) {
      lines <- c(
        "",
        "[yyds_sub_analysis] design 分支跳过结果",
        paste0("  阶段: ", stage),
        paste0("  分层变量: ", sub)
      )
      if (!is.null(lv)) {
        lines <- c(lines, paste0("  分层水平: ", lv))
      }
      if (!is.null(formula)) {
        lines <- c(lines, paste0("  模型公式: ", fmt_formula(formula)))
      }
      if (!is.null(reason)) {
        lines <- c(lines, paste0("  原因: ", reason))
      }
      if (length(endpoint_lines) > 0) {
        lines <- c(lines, "  complete-case 暴露分层终点分布:", endpoint_lines)
      }
      if (length(covariate_lines) > 0) {
        lines <- c(lines, "  complete-case 可疑矫正变量分类分布:", covariate_lines)
      }
      lines <- c(lines, "")
      message(paste(lines, collapse = "\n"))
    }
    make_complete_case_data <- function(design_sub, model_vars) {
      data_sub <- design_sub$variables
      model_vars <- unique(model_vars[!is.na(model_vars) & nzchar(model_vars)])
      model_vars <- intersect(model_vars, names(data_sub))
      if (length(model_vars) == 0) return(data_sub[0, , drop = FALSE])

      cc_idx <- stats::complete.cases(data_sub[, model_vars, drop = FALSE])
      data_sub[cc_idx, , drop = FALSE]
    }
    make_complete_case_endpoint_lines <- function(data_cc, design_sub) {
      has_event <- !is.null(time) || family_type %in% c("binomial", "quasibinomial")
      if (!isTRUE(has_event)) return(character())
      if (!all(c(status, exposure) %in% names(data_cc))) return(character())

      exposure_values <- design_sub$variables[[exposure]]
      exposure_levels <- if (is.factor(exposure_values)) {
        levels(exposure_values)
      } else {
        sort(unique(na.omit(as.character(exposure_values))))
      }

      status_num <- suppressWarnings(as.numeric(as.character(data_cc[[status]])))
      event_flag <- if (all(is.na(status_num))) {
        data_cc[[status]] == 1
      } else {
        status_num == 1
      }

      lines <- character()

      for (lev in exposure_levels) {
        idx <- as.character(data_cc[[exposure]]) == lev
        n_lev <- sum(idx, na.rm = TRUE)
        event_lev <- sum(event_flag[idx], na.rm = TRUE)
        lines <- c(lines, paste0("    - ", lev, ": ", event_lev, "/", n_lev))
      }
      lines
    }
    make_complete_case_covariate_lines <- function(data_cc, adjust_vars) {
      adjust_vars <- intersect(adjust_vars, names(data_cc))
      if (length(adjust_vars) == 0 || nrow(data_cc) == 0) return(character())

      out <- character()
      has_event <- (!is.null(time) || family_type %in% c("binomial", "quasibinomial")) &&
        status %in% names(data_cc)
      event_flag <- NULL
      if (isTRUE(has_event)) {
        status_num <- suppressWarnings(as.numeric(as.character(data_cc[[status]])))
        event_flag <- if (all(is.na(status_num))) {
          data_cc[[status]] == 1
        } else {
          status_num == 1
        }
      }

      for (v in adjust_vars) {
        x <- data_cc[[v]]
        n_unique <- length(unique(stats::na.omit(x)))
        is_categorical <- is.factor(x) || is.character(x) || is.logical(x) || n_unique <= 10
        if (!isTRUE(is_categorical)) next

        tab <- table(x, useNA = "ifany")
        observed_n <- as.integer(tab)
        reasons <- character()
        if (sum(observed_n > 0) <= 1) {
          reasons <- c(reasons, "仅1个有效水平")
        }
        if (any(observed_n == 0)) {
          reasons <- c(reasons, "存在空水平")
        }
        if (any(observed_n > 0 & observed_n < 5)) {
          reasons <- c(reasons, "存在n<5水平")
        }
        if (isTRUE(has_event)) {
          event_tab <- tapply(event_flag, x, sum, na.rm = TRUE)
          event_tab <- event_tab[names(tab)]
          event_tab[is.na(event_tab)] <- 0
          nonevent_tab <- observed_n - as.integer(event_tab)
          if (any(observed_n > 0 & as.integer(event_tab) == 0)) {
            reasons <- c(reasons, "存在0事件水平")
          }
          if (any(observed_n > 0 & nonevent_tab == 0)) {
            reasons <- c(reasons, "存在0非事件水平")
          }
        }
        if (length(reasons) == 0) next

        pieces <- paste0(names(tab), "=", as.integer(tab))
        out <- c(
          out,
          paste0(
            "    - ", v, " [", paste(unique(reasons), collapse = "；"), "]: ",
            paste(pieces, collapse = ", ")
          )
        )
      }
      out
    }

    for (sub in stratify_vars) {
      for (v in unique(c(exposure, sub))) {
        if (is.character(design$variables[[v]])) {
          design$variables[[v]] <- as.factor(design$variables[[v]])
          message("Note: Variable '", v, "' converted from character to factor")
        }
      }

      levels_sub <- sort(unique(na.omit(as.character(design$variables[[sub]]))))
      adjust_interaction <- setdiff(adjust_vars, sub)
      rhs_base <- paste0(
        bt(exposure), " + ", bt(sub),
        if (length(adjust_interaction) > 0) {
          paste0(" + ", paste(bt(adjust_interaction), collapse = " + "))
        } else ""
      )
      f_base <- if (!is.null(time)) {
        as.formula(paste0("Surv(", bt(time), ", ", bt(status), ") ~ ", rhs_base))
      } else {
        as.formula(paste0(bt(status), " ~ ", rhs_base))
      }

      fit_base_error <- NULL
      fit_base <- tryCatch({
        if (!is.null(time)) {
          survey::svycoxph(f_base, design = design)
        } else {
          survey::svyglm(f_base, design = design, family = family_obj)
        }
      }, error = function(e) {
        fit_base_error <<- conditionMessage(e)
        NULL
      })

      if (is.null(fit_base)) {
        cat_svy_failure(
          stage = "交互检验模型拟合失败",
          sub = sub,
          formula = f_base,
          reason = fit_base_error
        )
        message("Interaction term: ", exposure, ":", sub, " ")
        message("Wald test p-value for interaction: NA")
        p_interaction_fmt <- "NA"
      } else {
        p_interaction_fmt <- tryCatch(
          yyds_pforinteraction(
            fit_base,
            exposure,
            sub,
            design = design
          ),
          error = function(e) {
            cat_svy_failure(
              stage = "交互检验失败",
              sub = sub,
              formula = f_base,
              reason = conditionMessage(e)
            )
            "NA"
          }
        )
      }

      res_sub <- lapply(levels_sub, function(lv) {
        design_lv <- subset(design, get(sub) == lv)
        adjust_lv <- setdiff(adjust_vars, sub)
        rhs_lv <- paste0(
          bt(exposure),
          if (length(adjust_lv) > 0) {
            paste0(" + ", paste(bt(adjust_lv), collapse = " + "))
          } else ""
        )
        f_lv <- if (!is.null(time)) {
          as.formula(paste0("Surv(", bt(time), ", ", bt(status), ") ~ ", rhs_lv))
        } else {
          as.formula(paste0(bt(status), " ~ ", rhs_lv))
        }
        diagnostic_model_vars <- c(status, time, exposure, adjust_lv)
        diagnostic_data <- make_complete_case_data(design_lv, diagnostic_model_vars)
        endpoint_lines <- make_complete_case_endpoint_lines(diagnostic_data, design_lv)
        covariate_lines <- make_complete_case_covariate_lines(diagnostic_data, adjust_lv)

        # 完整记录中没有的水平会给加权 Cox 留下一列全零值。
        # 只移除本次拟合的空水平，保留原抽样设计、权重和已有水平的顺序。
        for (v in c(exposure, adjust_lv)) {
          x <- design_lv$variables[[v]]
          if (!is.factor(x)) next
          unused <- setdiff(levels(x), as.character(diagnostic_data[[v]]))
          if (length(unused)) design_lv$variables[[v]] <- droplevels(x, exclude = unused)
        }

        fit_lv_error <- NULL
        fit_lv <- tryCatch({
          if (!is.null(time)) {
            survey::svycoxph(f_lv, design = design_lv)
          } else {
            survey::svyglm(f_lv, design = design_lv, family = family_obj)
          }
        }, error = function(e) {
          fit_lv_error <<- conditionMessage(e)
          NULL
        })
        if (is.null(fit_lv)) {
          cat_svy_failure(
            stage = "分层模型拟合失败",
            sub = sub,
            lv = lv,
            formula = f_lv,
            reason = fit_lv_error,
            endpoint_lines = endpoint_lines,
            covariate_lines = covariate_lines
          )
          return(NULL)
        }

        tab <- tryCatch(
          extract_exposure_rows(fit_lv),
          error = function(e) {
            cat_svy_failure(
              stage = "yyds_table2 提取失败",
              sub = sub,
              lv = lv,
              formula = f_lv,
              reason = conditionMessage(e),
              endpoint_lines = endpoint_lines,
              covariate_lines = covariate_lines
            )
            NULL
          }
        )
        if (is.null(tab)) return(NULL)
        if (nrow(tab) == 0) {
          cat_svy_failure(
            stage = "暴露变量结果为空",
            sub = sub,
            lv = lv,
            formula = f_lv,
            reason = paste0("yyds_table2 未返回暴露变量 ", exposure, " 的可提取结果"),
            endpoint_lines = endpoint_lines,
            covariate_lines = covariate_lines
          )
          return(NULL)
        }

        names(tab)[1L] <- exposure
        dplyr::bind_cols(Subgroup = lv, tab)
      })

      res_all[[sub]] <- dplyr::bind_rows(res_sub)
      if (nrow(res_all[[sub]]) > 0) {
        res_all[[sub]]$p_interaction[[1]] <- p_interaction_fmt
      }
    }

    return(finish_results(res_all))
  }

  if (is.null(data)) {
    stop("\n普通分析模式下必须提供 data；复杂抽样加权分析请提供 design。")
  }

  check_vars <- c(status, time, exposure, adjust_vars, stratify_vars)
  missing_vars <- setdiff(check_vars, names(data))

  if (length(missing_vars) > 0) {
    stop("\n The following variables are not in the dataset: ", paste(missing_vars, collapse = ", "))
  }

  # 检查exposure是否跟adjust_vars和stratify_vars重复
  if (exposure %in% adjust_vars) {
    stop("\n The exposure '",exposure,"' variable should not be included in 'adjust_vars'.")
  }
  if (exposure %in% stratify_vars) {
    stop("\n The exposure '", exposure,"' variable should not be included in 'stratify_vars'.")
  }

  # 如果time存在或者family_type为"binomial"，则status必须为2分类1和0
  if (!is.null(time) || family_type == "binomial") {
    if (length(unique(na.omit(data[[status]]))) != 2) {
      stop("\n For survival analysis or binomial family, status '",status,"' must be a binary variable.")
    }
  }

  final_results <- list()

  for (sub in stratify_vars) {
    allvars <- unique(c(status, time, exposure, adjust_vars, sub))
    data_sub <- na.omit(data[allvars])

    current_adjust <- adjust_vars[!adjust_vars %in% sub]
    adjusted <- paste(current_adjust, collapse = "+")

    if (!is.null(family_type)) {
      family_type <- trimws(tolower(family_type))
    }

    results <- data_sub %>%
      group_by(!!rlang::sym(sub)) %>%
      dplyr::group_modify(~ {
        current_data <- droplevels(.)

        if (!is.null(time)) {
          # Cox 模型
          f_formula <- as.formula(paste("Surv(", time, ",", status, ") ~ ", exposure,
                                        if (adjusted != "") paste("+", adjusted) else "", sep = ""))
          model_fit <- tryCatch(coxph(f_formula, data = current_data, model = TRUE), error = function(e) NULL)
        } else if (family_type == "binomial") {
          # GLM 模型
          f_formula <- as.formula(paste(status, "~", exposure,
                                        if (adjusted != "") paste("+", adjusted) else "", sep = ""))
          model_fit <- tryCatch(glm(f_formula, family = binomial, data = current_data), error = function(e) NULL)
        } else if (family_type == "poisson") {
          # GLM 模型
          f_formula <- as.formula(paste(status, "~", exposure,
                                        if (adjusted != "") paste("+", adjusted) else "", sep = ""))
          model_fit <- tryCatch(glm(f_formula, family = poisson, data = current_data), error = function(e) NULL)
        } else if (family_type == "gaussian") {
          # GLM 模型
          f_formula <- as.formula(paste(status, "~", exposure,
                                        if (adjusted != "") paste("+", adjusted) else "", sep = ""))
          model_fit <- tryCatch(glm(f_formula, family = gaussian, data = current_data), error = function(e) NULL)
        } else {
          stop("\n Unsupported family_type type.")
        }

        if (is.null(model_fit)) return(data.frame())

        extract_exposure_rows(model_fit)
      }) %>%
      dplyr::ungroup()
    if (nrow(results) == 0L) next

    adjusted2 <- paste(unique(c(adjust_vars, sub)), collapse = "+")

    if (!is.null(time)) {
      f_formula <- as.formula(paste("Surv(", time, ",", status, ") ~ ", exposure, "+", adjusted2))
      model_fit2 <- coxph(f_formula, data = data_sub)
    } else if (family_type == "binomial") {
      f_formula <- as.formula(paste(status, "~", exposure, "+", adjusted2))
      model_fit2 <- glm(f_formula, family = binomial, data = data_sub)
    } else if (family_type == "poisson") {
      f_formula <- as.formula(paste(status, "~", exposure, "+", adjusted2))
      model_fit2 <- glm(f_formula, family = poisson, data = data_sub)
    } else if (family_type == "gaussian") {
      f_formula <- as.formula(paste(status, "~", exposure, "+", adjusted2))
      model_fit2 <- glm(f_formula, family = gaussian, data = data_sub)
    } else {
      stop("\n Unsupported family_type type.")
    }

    p_interaction <- if (!is.null(model_fit2)) {
      tryCatch(
        yyds_pforinteraction(model_fit2, exposure, sub, data = data_sub),
        error = function(e) "NA"
      )
    } else {
      "NA"
    }

    results$p_interaction[1L] <- p_interaction
    names(results)[1:2] <- c("Subgroup", exposure)
    results$Subgroup <- as.factor(results$Subgroup)
    final_results[[sub]] <- results
  }
  finish_results(final_results)
}
