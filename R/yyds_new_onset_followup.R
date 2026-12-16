#' 将长表转换为每人一行的疾病随访结局
#'
#' 用实际访谈年月计算随访月数，保留基线对应的调查年，方便匹配同一期的协变量。
#'
#' @param data 长格式数据框，每行一名受访者的一次访谈。
#' @param disease_cols 疾病列名组成的字符向量。1 表示报告患病，0 表示未报告患病，
#'   NA 表示本次状态未知。
#' @param id_col 受访者编号列名。
#' @param visit_year_col 实际访谈年列名，按公历年记录。
#' @param visit_month_col 实际访谈月列名，取值为 1 至 12。
#' @param keep_year_col 调查年或波次列名。跨年访谈仍保留原调查期。
#' @param baseline 新分析建议显式指定 \code{"first_valid"}，各病以首次有
#'   0 或 1 的访谈为基线。\code{"first_visit"} 则统一使用个人首次访谈。
#'   省略或传入 \code{NULL} 时保留旧版算法和输出列，见下文。
#'
#' @details
#' 仅使用有编号且访谈年月完整的记录确定时间。每人至少有一次可定位的访谈
#' 才进入宽表。若同月有多条记录，保留相应记录中顺序最早的调查期，
#' 该月出现过 1 即视为报告患病。
#'
#' 指定基线方式时，只有基线为 0，且之后至少一个月有该病的有效回答，
#' 才计算该病的随访结局。基线为 1 时，即使后来回答 0，也不重新入组。
#' 例如记录为 NA、0、1 时，\code{"first_valid"} 从第二次访谈算起，
#' \code{"first_visit"} 因首次状态未知而不计算该病结局。
#'
#' 首次有完整年月的阳性访谈为事件终点，始终未报告患病时用末次有效回答
#' 作为删失终点。随访月数等于年差乘 12 加月差。事件时间表示访谈报告时间。
#' 如果只有缺年月的记录报告患病，无法确定事件时间，该病结局和月数均为 NA。
#'
#' @return 每人一行的 tibble。指定 \code{baseline} 时，编号后按输入顺序
#'   为每种疾病（以 stroke 为例）返回三列：
#'   \itemize{
#'     \item \code{stroke_year}：基线对应的调查期，取自 \code{keep_year_col}。
#'     \item \code{stroke}：基线后首次报告患病为 1，随访期间未报告为 0。
#'     \item \code{stroke_followup}：基线至事件或删失的月数。
#'   }
#'   不能入组或没有有效随访时，结局和月数均为 NA。能确定的基线调查期仍保留。
#'
#' @section 旧版兼容:
#' 未指定 \code{baseline} 时，保留个人首次访谈的调查期列和各病原列、
#' \code{_followup} 列。原列表示是否曾报告患病，包含基线患病者。
#' 基线状态未知也从首次访谈起算。基线患病者月数为 NA，仅基线报告 0 时为
#' 0 个月。该模式忽略缺年月记录。
#'
#' @examples
#' visits <- data.frame(
#'   id = c("01", "01", "01"),
#'   year = c(2011, 2013, 2015),
#'   iyear = c(2012, 2013, 2015),
#'   imonth = c(1, 9, 7),
#'   stroke = c(NA, 0, 1),
#'   heart = c(0, 0, 0)
#' )
#' yyds_new_onset_followup(visits, c("stroke", "heart"), baseline = "first_valid")
#' yyds_new_onset_followup(visits, c("stroke", "heart"), baseline = "first_visit")
#'
#' @importFrom dplyr %>%
#' @importFrom dplyr across all_of arrange case_when filter group_by
#' @importFrom dplyr left_join mutate rename_with row_number select summarise
#' @importFrom tidyr pivot_longer pivot_wider
#' @importFrom rlang .data
#'
#' @export
yyds_new_onset_followup <- function(
  data,
  disease_cols,
  id_col = "id",
  visit_year_col = "iyear",
  visit_month_col = "imonth",
  keep_year_col = "year",
  baseline = NULL
) {
  required <- c(
    id_col,
    visit_year_col,
    visit_month_col,
    keep_year_col,
    disease_cols
  )
  missing_cols <- setdiff(required, names(data))
  if (length(missing_cols) > 0) {
    stop("以下变量不存在：", paste(missing_cols, collapse = ", "))
  }
  if (length(disease_cols) == 0) {
    stop("disease_cols 不能为空。")
  }
  if (anyDuplicated(disease_cols) > 0) {
    stop("disease_cols 中存在重复变量名。")
  }

  legacy <- is.null(baseline)
  if (!legacy) {
    baseline <- match.arg(baseline, c("first_valid", "first_visit"))
    columns <- c(
      id_col,
      disease_cols,
      paste0(disease_cols, "_year"),
      paste0(disease_cols, "_followup")
    )
    if (anyDuplicated(columns) > 0) stop("基线、结局或随访列名重复。")
  }

  # 时间用实际年月，基线调查期从同一行另取。
  id <- data[[id_col]]
  year <- data[[visit_year_col]]
  month <- data[[visit_month_col]]
  period <- data[[keep_year_col]]
  if (!legacy) {
    if (any(!is.na(month) & !month %in% 1:12)) {
      stop("访谈月应为 1 至 12 或 NA。")
    }
    if (any(!is.na(year) & (!is.finite(year) | year != floor(year)))) {
      stop("访谈年应为整数或 NA。")
    }
  }

  time <- year * 12 + month
  dated <- which(!is.na(id) & !is.na(time))
  ordered <- dated[order(time[dated], dated)]
  people <- unique(id[dated])

  # 按年月排序一次。对每个人查找符合条件的首行或末行，未命中返回 NA。
  visit <- function(index) {
    index[match(people, id[index])]
  }
  first <- visit(ordered)
  result <- tibble::tibble(people)
  names(result) <- id_col
  if (legacy) {
    result[[keep_year_col]] <- period[first]
  }

  for (disease in disease_cols) {
    status <- data[[disease]]
    if (!legacy && any(!is.na(status) & !status %in% c(0, 1))) {
      stop(disease, " 只能包含 0、1 和 NA。")
    }

    observed <- ordered[!is.na(status[ordered])]
    positive <- observed[status[observed] == 1]
    start <- visit(observed)
    last <- visit(rev(observed))
    event <- visit(positive)
    has_event <- !is.na(event)
    end <- last
    end[has_event] <- event[has_event]

    if (legacy) {
      # 保留原来的“曾患病”标记和统一起点，包括 0 月删失。
      outcome <- as.integer(has_event)
      outcome[is.na(start)] <- NA_integer_
      months <- time[end] - time[first]
      months[has_event & months == 0] <- NA_real_
    } else {
      if (baseline == "first_visit") {
        start <- first
      }
      result[[paste0(disease, "_year")]] <- period[start]

      # 基线阳性或未知者不随访。仅有缺年月的阳性记录时，不能当作无事件。
      undated <- id[which(is.na(time) & status == 1)]
      months <- time[end] - time[start]
      eligible <- status[start] %in%
        0 &
        !is.na(months) &
        months > 0 &
        (has_event | !people %in% undated)
      outcome <- as.integer(has_event)
      outcome[!eligible] <- NA_integer_
      months[!eligible] <- NA_real_
    }

    result[[disease]] <- outcome
    result[[paste0(disease, "_followup")]] <- months
  }

  # 与旧版一致，按首次访谈所在调查期排列，同期保持原始出现顺序。
  result[order(period[first], seq_along(people)), ]
}
