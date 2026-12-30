# 模型按输入顺序排列，每个模型的各预测时点连续展示。
prediction_score <- function(endpoint, fits, times, metrics, fold) {
  risks <- lapply(fits, `[[`, "risk")
  is_cox <- !is.null(times)
  n_times <- max(1L, length(times))
  model <- rep(seq_along(fits), each = n_times)
  tab <- data.frame(Model = names(fits)[model], N = nrow(endpoint))
  if (is_cox) {
    tab$Time <- unname(rep(times, length(fits)))
    tab$Events <- vapply(tab$Time, function(t) {
      sum(endpoint$status == 1 & endpoint$time <= t)
    }, integer(1))
  } else {
    tab$Events <- sum(endpoint$status)
  }

  need_c <- any(c("cindex", "increment") %in% metrics)
  need_auc <- any(c("roc", "auc", "increment") %in% metrics) || (!is_cox && need_c)
  need_brier <- "brier" %in% metrics
  roc <- calibration <- increment <- NULL
  if (need_auc || need_brier) {
    # 传入已计算的概率，交叉验证时不在验证折重新拟合。
    ids <- paste0("M", seq_along(fits))
    names(risks) <- ids
    score <- riskRegression::Score(
      object = risks,
      formula = if (is_cox) Surv(time, status) ~ 1 else status ~ 1,
      data = endpoint,
      metrics = c(if (need_auc) "auc", if (need_brier) "brier"),
      plots = if ("roc" %in% metrics) "ROC",
      times = unname(times),
      null.model = FALSE,
      contrasts = FALSE,
      cens.model = "marginal",
      censoring.save.memory = TRUE,
      verbose = 0
    )
    ordered <- function(x) {
      x <- as.data.frame(x)
      key <- if (is_cox) paste(x$model, x$times) else as.character(x$model)
      wanted <- if (is_cox) paste(ids[model], tab$Time) else ids[model]
      x[match(wanted, key), , drop = FALSE]
    }
    if (need_auc) auc <- ordered(score$AUC$score)
    if ("auc" %in% metrics) {
      tab$AUC <- auc$AUC
      tab$AUC_lower <- auc$lower
      tab$AUC_upper <- auc$upper
    }
    if (need_brier) tab$Brier <- ordered(score$Brier$score)$Brier
    if ("roc" %in% metrics) {
      frame <- as.data.frame(score$ROC$plotframe)
      frame$Model <- factor(frame$model, levels = ids, labels = names(fits))
      roc <- prediction_roc(frame, times)
    }
    names(risks) <- names(fits)
  }

  if (need_c) {
    if (is_cox) {
      concordance <- lapply(fits, function(fit) {
        eta <- fit$lp
        formula <- if (all(is.na(fold))) {
          Surv(time, status) ~ eta
        } else {
          Surv(time, status) ~ eta + strata(fold)
        }
        survival::concordance(formula, data = endpoint, reverse = TRUE)
      })
      c_stat <- vapply(concordance, `[[`, numeric(1), "concordance")[model]
      se <- sqrt(vapply(concordance, `[[`, numeric(1), "var")[model])
      lower <- pmax(0, c_stat - stats::qnorm(0.975) * se)
      upper <- pmin(1, c_stat + stats::qnorm(0.975) * se)
    } else {
      c_stat <- auc$AUC
      lower <- auc$lower
      upper <- auc$upper
    }
    if ("cindex" %in% metrics) {
      tab$C_index <- c_stat
      tab$C_lower <- lower
      tab$C_upper <- upper
    }
  }

  if (any(c("increment", "reclassification") %in% metrics)) {
    added <- which(model > 1L)
    base <- rep(seq_len(n_times), length(fits) - 1L)
    increment <- tab[added, intersect(c("Model", "Time"), names(tab)), drop = FALSE]
    row.names(increment) <- NULL
    if ("increment" %in% metrics) {
      increment$Delta_AUC <- auc$AUC[added] - auc$AUC[base]
      increment$Delta_C <- c_stat[added] - c_stat[base]
    }
    if ("reclassification" %in% metrics) {
      changes <- prediction_changes(endpoint, risks, times)
      increment$NRI <- changes[, "NRI"]
      increment$IDI <- changes[, "IDI"]
    }
  }
  if ("calibration" %in% metrics) {
    calibration <- prediction_calibration(endpoint, risks, times)
  }
  list(table = tab, increment = increment, roc = roc, calibration = calibration, dca = NULL)
}

# 同一组预测用于样本内和折外评价。连续 NRI 计入风险升降方向，IDI 计入变化量。
prediction_changes <- function(endpoint, risks, times) {
  is_cox <- !is.null(times)
  if (is_cox) {
    # ipcw 要求按随访时间排序，同一时间事件先于删失。
    idx <- order(endpoint$time, -endpoint$status)
    censor <- riskRegression::ipcw(
      Surv(time, status) ~ 1, data = endpoint[idx, ],
      method = "marginal", times = times, subject.times = endpoint$time[idx],
      lag = 1, keep = NULL
    )
    weights <- 1 / censor$IPCW.subject.times[order(idx)]
  } else {
    weights <- rep(1, nrow(endpoint))
  }
  shifts <- lapply(risks[-1], function(p) {
    delta <- as.matrix(p - risks[[1]])
    t(vapply(seq_len(ncol(delta)), function(j) {
      cases <- endpoint$status == 1L
      if (is_cox) {
        cases <- cases & endpoint$time <= times[j]
        controls <- endpoint$time > times[j]
      } else {
        controls <- !cases
      }
      # 同一时点的对照具有相同删失权重。
      difference <- function(x) {
        stats::weighted.mean(x[cases], weights[cases]) - mean(x[controls])
      }
      c(NRI = difference(sign(delta[, j])), IDI = difference(delta[, j]))
    }, c(NRI = 0, IDI = 0)))
  })
  do.call(rbind, shifts)
}
