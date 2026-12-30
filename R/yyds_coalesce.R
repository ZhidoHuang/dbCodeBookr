#' 快速合并多列数据
#'
#' 根据指定的列名模式合并数据框中的多列，使用dplyr::coalesce函数优先选择非NA值。
#'
#' @param data 要处理的数据框
#' @param key_chr 按取值优先级排列的列名标记。默认依次取 `"_a"`、`"_b"`、`"_c"`。
#' @param pattern 匹配模式，可选："ends_with"（后缀匹配）、"starts_with"（前缀匹配）或"contains"（包含匹配），默认为"ends_with"
#' @param new_suffix 新列名的后缀，如果为NULL则使用基础名
#' @param valid_var 可选的分组变量名。指定时分组打印合并前后的非缺失数，省略时只合并数据。
#' @param remove_original 是否移除原始列，默认为TRUE
#'
#' @return 返回处理后的数据框，包含合并后的新列（可能已移除原始列）
#'
#' @details
#' 该函数主要用于处理具有相同变量但来自不同来源的数据（如调查数据中的多波次测量）。
#' 它会自动识别具有相同基础变量名但不同后缀/前缀的列，并使用dplyr::coalesce合并它们。
#' 每行按 `key_chr` 的顺序取第一个非缺失值。例如 `c("_1", "_2")` 优先取
#' `_1` 列，缺失时才取 `_2` 列。指定 `valid_var` 时，统计表也按此顺序展示。
#' 合并列仍放在原数据框中最靠前的来源列之前。
#'
#' @examples
#' \dontrun{
#' # 示例数据
#' df <- data.frame(
#'   id = 1:5,
#'   score_a = c(1, NA, 3, NA, 5),
#'   score_b = c(NA, 2, 8, 4, NA),
#'   value_x = c(10, NA, 30, NA, NA),
#'   value_y = c(NA, 20, NA, 40, 50)
#' )
#'
#' # 第三行两个来源都有值，优先取 score_a 得到 3，优先取 score_b 得到 8。
#' yyds_coalesce(df, key_chr = c("_a", "_b"))
#' yyds_coalesce(df, key_chr = c("_b", "_a"))
#'
#' # 合并并保留原始列，添加"_merged"后缀
#' yyds_coalesce(df, key_chr = c("_a", "_b"), pattern = "ends_with",
#'               new_suffix = "_merged", remove_original = FALSE)
#'
#' # 合并并验证结果（使用id列作为验证变量）
#' yyds_coalesce(df, key_chr = c("_a", "_b"), pattern = "ends_with",
#'               valid_var = "id")
#' }
#'
#' @importFrom dplyr coalesce
#' @importFrom crayon red
#' @export
yyds_coalesce <- function(data,
                          key_chr = c("_a", "_b", "_c"),
                          pattern = c("ends_with", "starts_with", "contains"),
                          new_suffix = NULL,
                          valid_var  = NULL,
                          remove_original = TRUE) {

  # -------- 参数检查 --------
  if (!is.data.frame(data))           stop("data must be a data frame")
  if (length(key_chr) < 2)            stop("key_chr must have ≥2 elements")
  pattern <- match.arg(pattern)
  if (!is.null(valid_var) && !valid_var %in% names(data))
    stop(paste("Validation variable", valid_var, "not found in data"))

  # 前后缀重叠时沿用最长匹配，包含匹配沿用 key_chr 中最先命中的标记。
  cols <- names(data)
  base_names <- rep(NA_character_, length(cols))
  priority <- rep(NA_integer_, length(cols))
  keys <- seq_along(key_chr)
  if (pattern != "contains") keys <- order(nchar(key_chr), decreasing = TRUE)

  for (i in keys) {
    key <- key_chr[[i]]
    hit <- switch(pattern,
      ends_with = endsWith(cols, key),
      starts_with = startsWith(cols, key),
      contains = grepl(key, cols, fixed = TRUE)
    )
    idx <- which(hit & is.na(priority))
    if (!length(idx)) next
    priority[idx] <- i
    base_names[idx] <- switch(pattern,
      ends_with = substr(cols[idx], 1L, nchar(cols[idx]) - nchar(key)),
      starts_with = substring(cols[idx], nchar(key) + 1L),
      contains = sub(key, "", cols[idx], fixed = TRUE)
    )
  }

  # 列位置按原表确定，取值顺序按 key_chr 确定。
  for (base in unique(base_names[!is.na(base_names) & duplicated(base_names)])) {
    idx <- which(base_names == base)
    first_subcol <- cols[idx[1L]]
    cols_to_merge <- cols[idx[order(priority[idx])]]
    new_col       <- if (!is.null(new_suffix)) paste0(base, new_suffix) else base

    # 1) 生成新列
    data <- dplyr::mutate(
      data,
      !!new_col := dplyr::coalesce(!!!rlang::syms(cols_to_merge))
    )

    # 2) 把新列挪到第一子列前
    data <- dplyr::relocate(data, !!new_col, .before = dplyr::all_of(first_subcol))

    # 3) 打印验证信息（仅打印，不写回 data）
    if (!is.null(valid_var)) {
      new_col2 <- paste0("  -→ ", new_col)
      validation <- data %>%
        dplyr::group_by(.data[[valid_var]]) %>%
        dplyr::summarise(
          dplyr::across(all_of(cols_to_merge), ~ sum(!is.na(.x))),
          "{new_col2}" := sum(!is.na(.data[[new_col]])),
          .groups = "drop"
        )
      cat(crayon::red("\n", new_col, "\n"))
      print(as.data.frame(validation))
    }

    # 4) 删除旧列
    if (remove_original) {
      cols_to_remove <- setdiff(cols_to_merge, new_col)
      data <- dplyr::select(data, -dplyr::all_of(cols_to_remove))
    }
  }

  data
}
