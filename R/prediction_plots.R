# 每个预测时点一幅图，三个图沿用同一模型顺序和配色。
prediction_plot <- function(frame, times, x_title, y_title, decision = FALSE) {
  if (length(times)) {
    labels <- prediction_labels(times, paste("Time =", times))
    frame$Time <- factor(frame$Time, levels = times, labels = labels)
  }
  n <- nlevels(frame$Model) - if (decision) 2L else 0L
  palette <- c("#263D55", "#007E73", "#C2561A", "#7352A0", "#1475AC")
  colours <- if (n <= length(palette)) palette[seq_len(n)] else grDevices::hcl.colors(n, "Dark 3")
  if (decision) colours <- c(colours, "#777777", "#333333")
  p <- ggplot2::ggplot(frame, ggplot2::aes(.data$x, .data$y, colour = .data$Model)) +
    ggplot2::scale_colour_manual(values = colours) +
    ggplot2::labs(x = x_title, y = y_title, colour = NULL) +
    ggplot2::theme_classic(base_size = 11) +
    ggplot2::theme(
      legend.position = if (nlevels(frame$Model) > 1L) "bottom" else "none",
      panel.spacing = grid::unit(1.2, "lines"),
      strip.background = ggplot2::element_blank(),
      strip.text = ggplot2::element_text(face = "bold"),
      axis.line = ggplot2::element_line(linewidth = 0.35, colour = "#55616B"),
      axis.ticks = ggplot2::element_line(linewidth = 0.35, colour = "#55616B")
    )
  if (length(times)) p <- p + ggplot2::facet_wrap(~Time, ncol = min(3L, length(times)))
  if (!decision) {
    p <- p + ggplot2::geom_abline(slope = 1, intercept = 0, linetype = 2, colour = "grey65")
  }
  p
}

prediction_roc <- function(frame, times) {
  df <- data.frame(Model = frame$Model, x = frame$FPR, y = frame$TPR)
  if (length(times)) df$Time <- frame$times
  ends <- unique(df[intersect(c("Model", "Time"), names(df))])
  df <- rbind(cbind(ends, x = 0, y = 0), df, cbind(ends, x = 1, y = 1))
  df <- df[order(df$x, df$y), ]
  prediction_plot(df, times, "1 - Specificity", "Sensitivity") +
    ggplot2::geom_path(linewidth = 0.75) +
    ggplot2::coord_fixed(xlim = c(0, 1), ylim = c(0, 1))
}

prediction_calibration <- function(endpoint, risks, times) {
  frames <- lapply(seq_along(risks), function(i) {
    risk <- as.matrix(risks[[i]])
    by_time <- lapply(seq_len(ncol(risk)), function(j) {
      # 风险相同者保持在同一组，离散指标最多展示实际存在的分组。
      p <- risk[, j]
      group <- if (length(unique(p)) <= 10L) {
        factor(p)
      } else {
        breaks <- unique(stats::quantile(p, seq(0, 1, 0.1)))
        droplevels(cut(p, breaks, include.lowest = TRUE))
      }
      predicted <- as.numeric(tapply(p, group, mean))
      if (length(times)) {
        fit <- survival::survfit(Surv(time, status) ~ group, data = endpoint)
        km <- summary(fit, times = times[j], extend = TRUE)
        observed <- 1 - km$surv
        observed[km$n.risk == 0 & km$surv > 0] <- NA_real_
      } else {
        observed <- as.numeric(tapply(endpoint$status, group, mean))
      }
      out <- data.frame(Model = names(risks)[i], x = predicted, y = observed)
      if (length(times)) out$Time <- times[j]
      out
    })
    do.call(rbind, by_time)
  })
  df <- do.call(rbind, frames)
  df$Model <- factor(df$Model, levels = names(risks))
  limit <- min(1, max(df$x, df$y, na.rm = TRUE) * 1.04)
  prediction_plot(df, times, "Predicted risk", "Observed risk") +
    ggplot2::geom_line(linewidth = 0.65, na.rm = TRUE) +
    ggplot2::geom_point(size = 1.6, na.rm = TRUE) +
    ggplot2::coord_fixed(xlim = c(0, limit), ylim = c(0, limit))
}

prediction_dca <- function(endpoint, risks, times, thresholds) {
  ids <- paste0("M", seq_along(risks))
  frames <- lapply(seq_len(max(1L, length(times))), function(j) {
    d <- endpoint
    d[ids] <- lapply(risks, function(p) as.matrix(p)[, j])
    if (!length(times)) d$status <- as.logical(d$status)
    response <- if (length(times)) "Surv(time, status)" else "status"
    args <- list(formula = stats::reformulate(ids, response), data = d)
    if (length(times)) args$time <- unname(times[j])
    if (!is.null(thresholds)) args$thresholds <- thresholds
    curve <- do.call(dcurves::dca, args)$dca
    out <- data.frame(
      Model = factor(curve$variable, c(ids, "all", "none"), c(names(risks), "Treat all", "Treat none")),
      x = curve$threshold, y = curve$net_benefit
    )
    if (length(times)) out$Time <- times[j]
    out
  })
  df <- do.call(rbind, frames)
  upper <- max(df$y, na.rm = TRUE)
  prediction_plot(df, times, "Threshold probability", "Net benefit", decision = TRUE) +
    ggplot2::geom_line(ggplot2::aes(linetype = .data$Model), linewidth = 0.75, na.rm = TRUE) +
    ggplot2::scale_linetype_manual(name = NULL, values = c(rep(1, length(ids)), 2, 3)) +
    ggplot2::coord_cartesian(ylim = c(-max(upper / 5, 0.005), upper))
}
