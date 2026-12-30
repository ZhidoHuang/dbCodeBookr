#' 比较 Logistic 和 Cox 模型的预测能力
#'
#' 每个指标分别建模。提供基础变量后，先拟合基础模型，再逐个加入指标，
#' 比较预测能力的变化。各模型使用同一组完整记录和相同的验证分组。
#'
#' @param data 每行一名受试者的数据框。
#' @param time_var 随访时间列名。默认 `NULL` 拟合 Logistic 模型，提供时拟合 Cox 模型。
#' @param outcome 结局列名。1 表示事件，0 表示未发生事件或随访删失。
#' @param exposure 一个或多个预测指标的列名。每次只加入一个指标。
#'   可用命名向量设置显示名，例如 `c(TyG = "ZS_TyG")`。
#' @param base_vars 基础模型的变量名。默认 `NULL`，各指标单独建模。
#' @param times Cox 模型的预测时间点，与随访时间单位一致。按月记录时，
#'   `c(36, 60, 120)` 分别评价 3、5、10 年风险。可用命名向量指定图中标题，
#'   例如 `c("3 years" = 36, "5 years" = 60)`。
#' @param metrics 默认计算 `"roc"`、`"auc"`、`"cindex"`、`"calibration"`
#'   和 `"brier"`，有基础模型时还计算 `"increment"`。可指定其中任意组合，
#'   或增加 `"dca"` 和 `"reclassification"`。用 `"all"` 计算全部适用指标。
#'   `"increment"` 与 `"reclassification"` 都需要基础模型。
#' @param thresholds 决策曲线的风险阈值，取值在 0 与 1 之间。
#'   默认由 [dcurves::dca()] 提供。实际分析应按决策场景指定阈值。
#' @param validation `"apparent"` 在建模样本中评价，`"cv"` 用交叉验证的折外预测评价。
#' @param folds 交叉验证折数，默认 5。按事件状态分组随机分折。
#' @param seed 交叉验证随机种子，默认 123。
#'
#' @details
#' ROC、AUC 和 Brier 分数使用 [riskRegression::Score()]。Cox 模型以
#' 预测时点及之前的事件为病例，随访超过该时点者为对照，按删失概率加权。
#' 校准图按预测风险分组，Cox 模型的观察风险由 Kaplan-Meier 法估计。
#' 决策曲线直接使用同一批预测概率。
#'
#' Cox 模型的 Harrell C 由 [survival::concordance()] 按整个随访期计算。
#' 每个时点显示同一个 C。交叉验证时仅比较同一验证折内的受试者。
#' Logistic 模型的 C 等于 AUC。95% 置信区间以给定预测值为条件，
#' 不包含重新训练及重新分折带来的变异。
#'
#' 增量为扩展模型减去基础模型。连续型 NRI 采用完整尺度，风险不变计为零。
#' IDI 为事件组和非事件组平均风险变化之差。两者直接使用用于评价的预测值。
#' 本函数适用于普通二分类结局和单事件右删失资料。
#'
#' @return 返回一个列表。未选择的图和增量表为 `NULL`。
#' - `table` 每个模型的样本量、事件数和所选评价指标。
#' - `increment` 与基础模型比较的 AUC 变化、C 变化、连续型 NRI 及 IDI。
#' - `roc`、`calibration`、`dca` 可用 `ggplot2::ggsave()` 保存的图。
#' - `models` 全样本拟合的模型。交叉验证时这些模型不参与折外评分。
#' - `predictions` 各模型实际用于评价的概率，行顺序对应 `sample`。
#' - `sample` 原始行号和验证折编号。样本内评价时折编号为空。
#' - `validation` 实际使用的评价方式。
#'
#' @examples
#' # 二分类结局
#' a <- yyds_prediction(
#'   data = mtcars,
#'   outcome = "am",
#'   exposure = c("wt", "hp")
#' )
#' a$table
#' a$roc
#'
#' # 生存结局
#' d <- survival::lung
#' d$death <- as.integer(d$status == 2)
#' b <- yyds_prediction(
#'   data = d,
#'   time_var = "time",               # 随访天数
#'   outcome = "death",               # 死亡状态
#'   exposure = c("ph.ecog", "wt.loss"),
#'   base_vars = c("age", "sex"),     # 基础模型
#'   times = c("180 days" = 180, "365 days" = 365),
#'   metrics = "all",
#'   thresholds = seq(0.05, 0.5, 0.05),
#'   validation = "cv",               # 折外评价
#'   folds = 5,
#'   seed = 123
#' )
#' b$increment
#' b$calibration
#' b$dca
#'
#' @importFrom survival Surv strata
#' @export
yyds_prediction <- function(
  data,
  time_var = NULL,
  outcome,
  exposure,
  base_vars = NULL,
  times = NULL,
  metrics = NULL,
  thresholds = NULL,
  validation = c("apparent", "cv"),
  folds = 5,
  seed = 123
) {
  validation <- match.arg(validation)
  is_cox <- !is.null(time_var)
  has_base <- length(base_vars) > 0L
  metrics <- prediction_metrics(metrics, has_base)
  if ("dca" %in% metrics && !is.null(thresholds)) {
    if (!is.numeric(thresholds) || !length(thresholds) ||
        any(!is.finite(thresholds) | thresholds < 0 | thresholds >= 1)) {
      stop("thresholds 应为大于等于 0 且小于 1 的风险概率。")
    }
    thresholds <- sort(unique(thresholds))
  }

  # 各模型共用分析样本。
  columns <- c(outcome, time_var, exposure, base_vars)
  if (!is.character(outcome) || length(outcome) != 1L ||
      (is_cox && (!is.character(time_var) || length(time_var) != 1L)) ||
      !is.character(exposure) || !length(exposure) ||
      (has_base && !is.character(base_vars)) || anyDuplicated(columns)) {
    stop("请指定一个结局和至少一个预测指标。时间、结局、预测指标及基础变量不能重复。")
  }
  missing <- setdiff(columns, names(data))
  if (length(missing)) stop("数据中没有这些变量：", paste(missing, collapse = ", "))
  d <- as.data.frame(data)[columns]
  rows <- which(stats::complete.cases(d))
  d <- droplevels(d[rows, , drop = FALSE])
  y <- d[[outcome]]
  if (is.logical(y)) y <- as.integer(y)
  if (!setequal(as.character(y), c("0", "1"))) {
    stop("请将结局编码为 0 和 1，完整样本中需同时包含两种取值。")
  }
  y <- d[[outcome]] <- as.integer(as.character(y))
  if (is_cox) {
    follow <- d[[time_var]]
    if (!is.numeric(follow) || any(!is.finite(follow) | follow < 0)) {
      stop("随访时间必须是有限的非负数。")
    }
    if (!is.numeric(times) || !length(times) || any(!is.finite(times) | times <= 0) ||
        min(times) < min(follow[y == 1]) || max(times) >= max(follow)) {
      stop("请指定正的 times。每个时点须已有事件，且仍有随访超过该时点的受试者。")
    }
    times <- sort(times)
    times <- times[!duplicated(times)]
  } else if (!is.null(times)) {
    stop("请提供 time_var，或在 Logistic 分析时省略 times。")
  }

  fold <- rep(NA_integer_, nrow(d))
  if (validation == "cv") {
    if (length(folds) != 1L || !is.numeric(folds) || !is.finite(folds) ||
        folds < 2 || folds != floor(folds) || folds > nrow(d) || min(table(y)) < 2) {
      stop("请设置可用的交叉验证折数，并确保两类结局各至少有两人。")
    }
    fold <- withr::with_seed(seed, {
      order_y <- order(y, stats::runif(nrow(d)))
      id <- integer(nrow(d))
      id[order_y] <- rep_len(seq_len(folds), nrow(d))
      id
    })
  }

  labels <- prediction_labels(exposure, unname(exposure))
  model_names <- if (has_base) c("Base", paste("Base +", labels)) else labels
  sets <- lapply(exposure, function(x) c(base_vars, x))
  if (has_base) sets <- c(list(base_vars), sets)
  names(sets) <- model_names
  quote_var <- function(x) paste0("`", x, "`")
  response <- quote_var(outcome)
  if (is_cox) response <- paste0("Surv(", quote_var(time_var), ", ", response, ")")
  fits <- lapply(sets, function(vars) {
    formula <- stats::reformulate(quote_var(vars), response, env = environment(yyds_prediction))
    prediction_fit(formula, d, times, fold)
  })
  predictions <- lapply(fits, `[[`, "risk")
  endpoint <- data.frame(status = y)
  if (is_cox) endpoint$time <- follow
  result <- prediction_score(endpoint, fits, times, metrics, fold)
  result$models <- lapply(fits, `[[`, "model")
  result$predictions <- predictions
  result$sample <- data.frame(row = rows, fold = fold)
  result$validation <- validation
  info <- list(type = "prediction", outcome = outcome, exposure = unname(exposure), base = base_vars,
               folds = if (validation == "cv") folds)
  result$table$Validation <- validation
  attr(result$table, "yyds") <- info
  if (!is.null(result$increment)) {
    result$increment$Validation <- validation
    attr(result$increment, "yyds") <- info
  }
  if ("dca" %in% metrics) {
    result$dca <- prediction_dca(endpoint, predictions, times, thresholds)
  }
  result
}

prediction_labels <- function(x, fallback) {
  labelled <- which(nzchar(names(x), keepNA = FALSE))
  fallback[labelled] <- names(x)[labelled]
  if (anyDuplicated(fallback)) stop("请使用不同的显示名称。")
  fallback
}

prediction_metrics <- function(metrics, has_base) {
  standard <- c("roc", "auc", "cindex", "calibration", "brier")
  extra <- c("increment", "reclassification")
  if (is.null(metrics)) return(c(standard, if (has_base) "increment"))
  if (identical(metrics, "all")) return(c(standard, "dca", if (has_base) extra))
  if (!length(metrics) || !all(metrics %in% c(standard, extra, "dca"))) {
    stop("请用 metrics 指定帮助页列出的指标，或使用 'all'。")
  }
  if (!has_base && any(metrics %in% extra)) {
    stop("比较增量预测价值时请提供 base_vars。")
  }
  unique(metrics)
}

prediction_fit <- function(formula, d, times, fold) {
  is_cox <- !is.null(times)
  fit <- function(train) {
    if (is_cox) {
      survival::coxph(formula, data = train, x = TRUE, y = TRUE, model = TRUE)
    } else {
      stats::glm(formula, data = train, family = stats::binomial())
    }
  }
  model <- fit(d)
  cv <- !all(is.na(fold))
  risk <- matrix(NA_real_, nrow(d), max(1L, length(times)))
  lp <- if (is_cox) numeric(nrow(d)) else NULL
  for (k in if (cv) unique(fold) else 1L) {
    index <- if (cv) fold == k else rep(TRUE, nrow(d))
    current <- if (cv) fit(d[!index, , drop = FALSE]) else model
    test <- d[index, , drop = FALSE]
    if (is_cox) {
      risk[index, ] <- riskRegression::predictRisk(current, newdata = test, times = times)
      lp[index] <- stats::predict(current, newdata = test, type = "lp")
    } else {
      risk[index, ] <- stats::predict(current, newdata = test, type = "response")
    }
  }
  if (any(!is.finite(risk))) {
    stop("模型未能为全部受试者生成预测概率，请检查预测时点及各折的变量取值。")
  }
  if (is_cox) colnames(risk) <- as.character(times) else risk <- as.vector(risk)
  list(model = model, risk = risk, lp = lp)
}
