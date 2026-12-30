#' Regression Results Table Structured
#' 回归结果表格化
#'
#' @description
#'   - Generates structured regression result tables for various model types.
#'   - 为多种回归模型生成结构化结果表格
#'
#' @param model A fitted regression model object. Supported types:
#'  - Cox proportional hazards model (coxph)
#'  - Survey-weighted Cox proportional hazards model (svycoxph)
#'  - Generalized linear model (glm) with binomial/quasibinomial,
#'    poisson/quasipoisson, or gaussian family.
#'  - Survey-weighted generalized linear model (svyglm) with
#'    binomial/quasibinomial, poisson/quasipoisson, or gaussian family.
#'  - Linear model (lm).
#'
#' @param effect_digits Number of decimal places for effect estimates. Default is 2.
#' @param p_digits Number of decimal places for p-values. Default is 3.
#' @param full Logical, whether to return full model details (estimate, CI bounds).
#'   Default is TRUE.
#' @param event Show the `Events, n/N` column (default `TRUE`). Setting
#'   `event = FALSE` hides only this column. Cox person-years and rates
#'   are independent of this setting.
#' @param time_unit Unit of the original Cox follow-up times. Choose
#'   `"months"` (default), `"days"` or `"years"`. Use `NULL` to omit both
#'   person-years and the rate, which requires person-years as its denominator.
#' @param rate_per Number of person-years used to express the event rate.
#'   The default is 1000. Use 10000 for events per 10,000 person-years.
#'   Set `rate_per = NULL` to omit just the rate.
#'
#' @details
#' `time_unit` and `rate_per` apply only to Cox models.
#' For Cox models, counts and person-time use the observations included in
#' the fit. Factor levels have separate summaries. Continuous predictors
#' show the entire fitted sample. `Events, n/N` always reports observed counts.
#' For `coxph`, person-years and crude event rates are unweighted.
#' For `svycoxph`, [survey::svytotal()] estimates weighted person-years and
#' [survey::svyratio()] estimates the crude rate as weighted events divided by
#' weighted person-years. Both use the survey design before model rescaling.
#' Multiplying all design weights by a constant scales the total person-years
#' by that constant and leaves the rate unchanged. Neither rate is adjusted
#' for model covariates.
#' A year is 12 months or 365.25 days. With start-stop data, N counts
#' intervals and follow-up is the sum of stop minus start.
#' Rates use unrounded person-years. A zero denominator gives `NA`.
#'
#' @return A data frame with formatted analysis results. The columns depend on model type:
#' - Cox models report HR (95% CI).
#' - Logistic models report OR (95% CI).
#' - Poisson models report RR (95% CI).
#' - Linear models report β (95% CI).
#'
#' Cox models include `Events, n/N`, `Person-years` and
#' `Events per 1,000 PY` by default. For `svycoxph` the last two are
#' `Weighted person-years` and `Weighted events per 1,000 PY`.
#' The rate label follows `rate_per`.
#'
#' @examples
#' # 示例1: 线性回归模型
#' \dontrun{
#' lm_model <- glm(CKM_stage ~ A_edu2 + A_age + A_sex, data = data)
#' yyds_table2(lm_model)
#' }
#' # 输出:
#' # # A tibble: 7 × 7
#' #   Variable               β (95% CI)      p-value Significance    β lower upper
#' #   <chr>                  <chr>          <chr>    <chr>        <dbl> <dbl> <dbl>
#' # 1 A_edu2                 NA             NA       NA           NA    NA    NA
#' # 2   Bachelor's degree o… Ref            -        ""            0     0     0
#' # 3   High school diploma… 0.44 (0.39-0.… <0.001   ***          0.44  0.39  0.5
#' # 4   Some college         0.23 (0.17-0.… <0.001   ***          0.23  0.17  0.29
#' # 5 A_age                  0.04 (0.03-0.… <0.001   ***          0.04  0.03  0.04
#' # 6 A_sex                  NA             NA       NA           NA    NA    NA
#' # 7   female               Ref            -        ""            0     0     0
#' # 8   male                 0.20 (0.15-0.… <0.001   ***          0.2   0.15  0.24
#'
#' # 示例2: Logistic回归
#' \dontrun{
#' glm_logit <- glm(Die_mortstat ~ A_edu2 + A_age + A_sex,
#'                 family = binomial, data = data)
#' yyds_table2(glm_logit, full = FALSE)
#' }
#' # 输出:
#' # # A tibble: 7 × 5
#' #   Variable               Events, n/N OR (95% CI)      p-value Significance
#' #   <chr>                  <chr>       <chr>            <chr>    <chr>
#' # 1 A_edu2                 NA          NA               NA       NA
#' # 2   Bachelor's degree o… 76/2020     Ref              -        ""
#' # 3   High school diploma… 273/3386    1.33 (0.98-1.79) 0.065    ""
#' # 4   Some college         118/2423    1.20 (0.87-1.65) 0.26     ""
#' # 5 A_age                  NA          1.09 (1.08-1.10) <0.001   ***
#' # 6 A_sex                  NA          NA               NA       NA
#' # 7   female               176/3971    Ref              -        ""
#' # 8   male                 291/3858    1.87 (1.52-2.30) <0.001   ***
#'
#' # 示例3  Cox 回归
#' lung <- survival::lung
#' cox_model <- survival::coxph(
#'   survival::Surv(time, status) ~ factor(sex) + age,
#'   data = lung
#' )
#' yyds_table2(
#'   cox_model,
#'   full = FALSE,
#'   event = TRUE,       # 显示事件数/总人数
#'   time_unit = "days", # lung 的原始随访时间以天计，按月记录时可省略
#'   rate_per = 1000     # 每 1,000 人年事件数
#' )
#' yyds_table2(cox_model, time_unit = "days", event = FALSE) # 保留人年和事件率
#' yyds_table2(cox_model, time_unit = "days", rate_per = NULL) # 保留人数和人年
#' yyds_table2(cox_model, time_unit = NULL) # 仅保留人数列和模型结果
#'
#' # 加权 Cox 回归。用示例权重演示，事件数和样本量仍为实际观察数。
#' lung$w <- rep(c(1, 2, 3), length.out = nrow(lung))
#' design <- survey::svydesign(ids = ~1, weights = ~w, data = lung)
#' fit <- survey::svycoxph(survival::Surv(time, status) ~ factor(sex) + age,
#'                          design = design)
#' yyds_table2(fit, full = FALSE, time_unit = "days")
#'
#' # 示例4: 泊松回归
#' \dontrun{
#' glm_pois <- glm(CKM_stage ~ A_edu2 + A_age, family = poisson, data = data)
#' yyds_table2(glm_pois, full = FALSE, event = FALSE)
#' }
#' # 输出:
#' # # A tibble: 3 × 4
#' #   Variable               RR (95% CI)      p-value Significance
#' #   <chr>                  <chr>            <chr>    <chr>
#' # 1 A_edu2                 NA               NA       NA
#' # 2   Bachelor's degree o… Ref              -        ""
#' # 3   High school diploma… 1.18 (1.13-1.22) <0.001   ***
#' # 4   Some college         1.15 (1.10-1.20) <0.001   ***
#' # 5 A_age                  1.02 (1.02-1.02) <0.001   ***
#'
#' @importFrom survival Surv coxph
#' @importFrom stats as.formula glm binomial poisson gaussian
#' @importFrom broom tidy
#' @importFrom purrr map_dfr
#' @importFrom tibble tibble
#' @importFrom dplyr case_when filter mutate transmute bind_rows
#' @export
yyds_table2 <- function(model,
                        effect_digits = 2,
                        p_digits = 3,
                        full = TRUE,
                        event = TRUE,
                        time_unit = "months",
                        rate_per = 1000) {

  # 1. 模型类型自动检测 -------------------------------------------------
  if (inherits(model, "svycoxph")) {
    model_type <- "svycox"
    effect_name <- "HR"
    original_data <- model[["model"]]
    if (is.null(original_data)) {
      # 重复权重设计可能只保存了响应和设计矩阵。
      original_data <- model.frame(
        model$terms, data = model.frame(model$survey.design),
        na.action = stats::na.pass, xlev = model$xlevels
      )
      original_data <- original_data[rownames(model$y), , drop = FALSE]
    }
    surv_obj <- model.response(original_data)
  } else if (inherits(model, "coxph")) {
    model_type <- "cox"
    effect_name <- "HR"
    original_data <- model.frame(model)
    surv_obj <- model.response(original_data)
  } else if (inherits(model, "svyglm") || inherits(model, "glm")) {
    fam <- family(model)
    if (fam$family %in% c("binomial", "quasibinomial") && fam$link == "logit") {
      model_type <- "logit"
      effect_name <- "OR"
    } else if (fam$family %in% c("poisson", "quasipoisson")) {
      model_type <- "poisson"
      effect_name <- "RR"
    } else if (fam$family == "gaussian") {
      model_type <- "linear"
      effect_name <- "β"
    } else {
      stop("Unsupported GLM family/link. Supported: binomial/quasibinomial(logit), poisson/quasipoisson, or gaussian.")
    }
    original_data <- model.frame(model)
    if (model_type %in% c("logit", "poisson")) {
      response_var <- model.response(original_data)
    }
  } else if (inherits(model, "lm") && !inherits(model, "glm")) {
    model_type <- "linear"
    effect_name <- "β"
    original_data <- model.frame(model)
  } else {
    stop("Unsupported model type. Supported: coxph, svycoxph, glm/svyglm (logit/poisson/linear), or lm.")
  }

  # 2. 初始化结果数据框 -------------------------------------------------
  result <- data.frame(
    Variable = character(),
    Effect = numeric(),
    Lower_CI = numeric(),
    Upper_CI = numeric(),
    p_value = character(),
    stringsAsFactors = FALSE
  )

  # 事件和随访时间均来自模型实际纳入的记录。
  show_py <- model_type %in% c("cox", "svycox") && !is.null(time_unit)
  show_rate <- show_py && !is.null(rate_per)
  show_summary <- event || show_py
  if (show_summary) {
    status <- NULL
    if (model_type %in% c("cox", "svycox")) {
      status <- surv_obj[, "status"]
    } else if (model_type == "logit") {
      status <- if (is.factor(response_var)) {
        response_var != levels(response_var)[1]
      } else {
        response_var
      }
    }
    if (show_py) {
      time_unit <- match.arg(time_unit, c("months", "days", "years"))
      units_per_year <- switch(time_unit, months = 12, days = 365.25, years = 1)
      if (show_rate && (!is.numeric(rate_per) || length(rate_per) != 1L ||
                        !is.finite(rate_per) || rate_per <= 0)) {
        stop("rate_per must be a positive, finite number.")
      }
      follow_up <- if (attr(surv_obj, "type") == "counting") {
        surv_obj[, "stop"] - surv_obj[, "start"]
      } else {
        surv_obj[, "time"]
      }
      if (model_type == "svycox") {
        # svycoxph 拟合时可缩放权重。按实际入模行匹配原调查设计。
        design <- model$survey.design
        design_rows <- rownames(model.frame(design))
        fitted_rows <- match(rownames(original_data), design_rows)
        if (anyNA(fitted_rows)) stop("无法将入模记录匹配到原调查设计。")
        years <- follow_up / units_per_year

        weighted_summary <- function(i) {
          # 组外记录对总量的贡献为零，保留完整的抽样分层与整群信息。
          py <- numeric(length(design_rows))
          py[fitted_rows[i]] <- years[i]
          total <- as.numeric(survey::svytotal(py, design))
          if (!show_rate || total <= 0) return(c(total, NA_real_))
          events <- numeric(length(design_rows))
          events[fitted_rows[i]] <- status[i]
          rate <- stats::coef(survey::svyratio(events, py, design))
          c(total, as.numeric(rate) * rate_per)
        }
      }
    }

    event_summary <- function(group = NULL) {
      sum_by_group <- function(x) {
        if (is.null(group)) return(sum(x))
        as.numeric(tapply(x, group, sum, default = 0))
      }
      n <- if (is.null(group)) nrow(original_data) else tabulate(group, nlevels(group))
      if (is.null(status)) return(data.frame(event_n = as.character(n)))
      events <- sum_by_group(status)
      out <- data.frame(event_n = paste0(events, "/", n))
      if (show_py && model_type == "svycox") {
        rows <- seq_along(status)
        groups <- if (is.null(group)) list(rows) else split(rows, group)
        estimates <- vapply(groups, weighted_summary, numeric(2))
        out$person_years <- round(estimates[1, ], 2)
        if (show_rate) out$event_rate <- round(estimates[2, ], 2)
      } else if (show_py) {
        py <- sum_by_group(follow_up) / units_per_year
        out$person_years <- round(py, 2)
        if (show_rate) {
          out$event_rate <- ifelse(py > 0, round(events * rate_per / py, 2), NA_real_)
        }
      }
      if (!event) out$event_n <- NULL
      out
    }
    totals <- event_summary()
    result[names(totals)] <- totals[0, , drop = FALSE]
  }

  z <- qnorm(0.975)  # 95% CI的z值
  terms_info <- attr(model$terms, "dataClasses")[-1]
  vars_in_model <- names(terms_info)
  vars_in_model <- vars_in_model[!vars_in_model %in% c("(weights)", "(offset)")]

  model_summary <- NULL
  invisible(capture.output(model_summary <- summary(model)))
  coef_table <- as.data.frame(model_summary$coefficients,
                              stringsAsFactors = FALSE,
                              check.names = FALSE)

  pick_coef_col <- function(candidates) {
    matched <- intersect(candidates, names(coef_table))
    if (length(matched) > 0) matched[1] else NA_character_
  }

  get_coef_info <- function(coef_name) {
    if (!coef_name %in% rownames(coef_table)) {
      return(NULL)
    }

    coef_summary <- coef_table[coef_name, , drop = FALSE]

    if (model_type %in% c("cox", "svycox")) {
      estimate_col <- "coef"
      se_col <- if (model_type == "svycox" && "robust se" %in% names(coef_table)) {
        "robust se"
      } else {
        "se(coef)"
      }
      p_col <- pick_coef_col(c("Pr(>|z|)", "Pr(>|t|)", "p"))
    } else {
      estimate_col <- "Estimate"
      se_col <- "Std. Error"
      p_col <- pick_coef_col(c("Pr(>|z|)", "Pr(>|t|)", "p"))
    }

    needed_cols <- c(estimate_col, se_col, p_col)
    if (any(is.na(needed_cols)) || !all(needed_cols %in% names(coef_table))) {
      return(NULL)
    }

    list(
      estimate = as.numeric(coef_summary[[estimate_col]]),
      se = as.numeric(coef_summary[[se_col]]),
      p_val = as.numeric(coef_summary[[p_col]])
    )
  }

  # 3. 处理每个变量 -----------------------------------------------------
  for (var in vars_in_model) {
    # 处理字符型变量 -> 因子
    if (is.character(original_data[[var]])) {
      original_data[[var]] <- factor(original_data[[var]])
    }

    # 处理因子变量
    if (is.factor(original_data[[var]])) {
      levels <- levels(original_data[[var]])
      if (show_summary) by_level <- event_summary(original_data[[var]])

      # 添加变量名行
      var_row <- data.frame(
        Variable = var,
        Effect = NA, Lower_CI = NA, Upper_CI = NA, p_value = NA,
        stringsAsFactors = FALSE
      )
      if (show_summary) var_row[names(totals)] <- NA
      result <- rbind(result, var_row)

      # 添加参考水平行（关键修改点：线性模型填充0，其他填充1）
      ref_value <- if (model_type == "linear") 0 else 1
      ref_row <- data.frame(
        Variable = paste0("  ", levels[1]),
        Effect = ref_value,
        Lower_CI = ref_value,
        Upper_CI = ref_value,
        p_value = "-",
        stringsAsFactors = FALSE
      )
      if (show_summary) ref_row[names(totals)] <- by_level[1, , drop = FALSE]
      result <- rbind(result, ref_row)

      # 添加其他水平行
      for (i in seq_along(levels[-1])) {
        lvl <- levels[-1][i]
        coef_name <- paste0(var, lvl)

        coef_info <- get_coef_info(coef_name)
        coef_available <- !is.null(coef_info)

        if (coef_available) {
          estimate <- coef_info$estimate
          se <- coef_info$se
          p_val <- coef_info$p_val

          # 计算效应量和CI
          if (model_type %in% c("cox", "svycox", "logit", "poisson")) {
            effect <- exp(estimate)
            lower <- exp(estimate - z * se)
            upper <- exp(estimate + z * se)
          } else {
            effect <- estimate
            lower <- estimate - z * se
            upper <- estimate + z * se
          }

          new_row <- data.frame(
            Variable = paste0("  ", lvl),
            Effect = round(effect, effect_digits),
            Lower_CI = round(lower, effect_digits),
            Upper_CI = round(upper, effect_digits),
            p_value = p_val,
            stringsAsFactors = FALSE
          )
          if (show_summary) new_row[names(totals)] <- by_level[i + 1L, , drop = FALSE]
          result <- rbind(result, new_row)
        }
      }
    } else {
      # 处理连续变量
      coef_info <- get_coef_info(var)
      if (is.null(coef_info)) {
        next
      }
      estimate <- coef_info$estimate
      se <- coef_info$se
      p_val <- coef_info$p_val

      # 计算效应量和CI
      if (model_type %in% c("cox", "svycox", "logit", "poisson")) {
        effect <- exp(estimate)
        lower <- exp(estimate - z * se)
        upper <- exp(estimate + z * se)
      } else {
        effect <- estimate
        lower <- estimate - z * se
        upper <- estimate + z * se
      }

      new_row <- data.frame(
        Variable = var,
        Effect = round(effect, effect_digits),
        Lower_CI = round(lower, effect_digits),
        Upper_CI = round(upper, effect_digits),
        p_value = p_val,
        stringsAsFactors = FALSE
      )
      if (show_summary) new_row[names(totals)] <- totals
      result <- rbind(result, new_row)
    }
  }

  # 4. 添加显著性星号 ---------------------------------------------------


  result$p_value <- ifelse(result$p_value == "-", "-",
                           sprintf(paste0("%.", p_digits, "f"), suppressWarnings(as.numeric(result$p_value))))
  result$p_num <- suppressWarnings(as.numeric(result$p_value))
  result$Significance <- ifelse(result$p_num < 0.001, "***",
                                ifelse(result$p_num < 0.01, "**",
                                       ifelse(result$p_num < 0.05, "*", ""))
  )
  result$p_value2 <- ifelse(result$p_num==0,
                            paste0("<", 10^(-p_digits)),
                            result$p_value)
  result$p_value <- coalesce(result$p_value2, result$p_value)

  # 5. 格式化输出列（动态判断参考组）-------------------------------------
  effect_format <- paste0("%.", effect_digits, "f")
  is_ref <- !is.na(result$p_value) & result$p_value == "-"

  result$Effect_CI <- ifelse(
    is.na(result$Effect), NA,
    ifelse(is_ref, "Ref",
           paste0(
             sprintf(effect_format, result$Effect),
             " (", sprintf(effect_format, result$Lower_CI),
             "-", sprintf(effect_format, result$Upper_CI), ")"
           ))
  )

  # 6. 选择输出列 ------------------------------------------------------
  output_cols <- c("Variable", if (show_summary) names(totals),
                   "Effect_CI", "p_value", "Significance")
  if (full) output_cols <- c(output_cols, "Effect", "Lower_CI", "Upper_CI")

  final_result <- result[, output_cols, drop = FALSE]

  # 7. 设置列名 --------------------------------------------------------
  py_label <- if (model_type == "svycox") "Weighted person-years" else "Person-years"
  rate_label <- if (model_type == "svycox") "Weighted events per" else "Events per"
  col_names <- c(
    "Variable",
    if (event) "Events, n/N",
    if (show_py) py_label,
    if (show_rate) paste(
      rate_label,
      format(rate_per, big.mark = ",", decimal.mark = ".", scientific = FALSE),
      "PY"
    ),
    paste0(effect_name, " (95% CI)"),
    "p-value", "sign",
    if (full) c(tolower(effect_name), "lower", "upper") else NULL
  )
  col_names <- col_names[!sapply(col_names, is.null)]
  names(final_result) <- col_names
  row.names(final_result) <- NULL
  return(final_result)
}
