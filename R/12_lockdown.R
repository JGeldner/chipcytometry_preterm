############################################################
# 12_lockdown.R - sourced by run_pipeline.R
# Cumulative lockdown exposure and ITJ-3: GLM-derived cutoff and event rates (Extended Data Fig. 10a, b).
############################################################

# Cutoff of the cumulative lockdown exposure (months) with the highest weighted sensitivity for ITJ-3 versus ITJ-1/2, from a
# binomial GLM adjusted for gestational age. ITJ-3 infants are weighted 10 : 1.
lockdown_cutoff <- function(d) {
  d$ga_c <- d$ga - mean(d$ga)
  d$lockdown_c <- d$lockdown - mean(d$lockdown)
  d$w <- ifelse(d$itj3 == 1, 10, 1)
  model <- glmmTMB::glmmTMB(itj3 ~ ga_c * lockdown_c, data = d, family = "binomial", weights = w)
  d$probability <- stats::predict(model, type = "response")
  roc <- pROC::roc(response = d$itj3, predictor = d$probability, quiet = TRUE)
  threshold <- pROC::coords(roc, "best", best.weights = c(10, mean(d$itj3)))$threshold[1]
  b <- glmmTMB::fixef(model)$cond
  ga_c <- 0   # mean gestational age
  lockdown_c <- (stats::qlogis(threshold) - b["(Intercept)"] - b["ga_c"] * ga_c) /
    (b["lockdown_c"] + b["ga_c:lockdown_c"] * ga_c)
  list(model = model, data = d, cutoff = unname(lockdown_c + mean(d$lockdown)), auc = as.numeric(roc$auc))
}

plot_cutoff <- function(d, cutoff, file) {
  smooth <- ggplot_build(ggplot(d, aes(lockdown, probability)) + geom_smooth(se = TRUE))$data[[1]]
  smooth <- data.frame(x = smooth$x, y = smooth$y, ymin = smooth$ymin, ymax = smooth$ymax)
  p <- ggplot() +
    geom_area(data = subset(smooth, x <= cutoff), aes(x, y), fill = "#CCCCFE") +
    geom_area(data = subset(smooth, x > cutoff), aes(x, y), fill = "#FFEDCC") +
    geom_ribbon(data = smooth, aes(x = x, ymin = ymin, ymax = ymax), fill = "grey") +
    geom_line(data = smooth, aes(x, y), color = "blue", linewidth = 2) +
    geom_point(data = d, aes(x = lockdown, y = probability, fill = itj), alpha = 0.5, size = 5, shape = 21) +
    scale_fill_manual(name = "ITJ", values = stats::setNames(ITJ_COLORS, 1:3)) +
    geom_vline(xintercept = cutoff, color = "red", linetype = 2, linewidth = 2) +
    scale_x_continuous(n.breaks = 10) +
    geom_rect(aes(xmin = -0.6, ymax = 0.88, ymin = 0.76, xmax = 9), fill = "grey", alpha = 0.5, color = "grey") +
    geom_text(aes(x = 5, y = 0.85), label = "Predicted probability", size = 10) +
    geom_segment(aes(x = -0.5, xend = 1, y = 0.84, yend = 0.84), linewidth = 2, color = "blue") +
    geom_text(aes(x = 3.55, y = 0.79), label = paste("Cutoff =", round(cutoff, 2)), size = 10) +
    geom_segment(aes(x = -0.5, xend = 1, y = 0.79, yend = 0.79), linewidth = 2, color = "red", linetype = 2) +
    labs(title = "GLM-derived cutoff", x = "Cumulative exposure to lockdown-associated\nrestrictions (months)",
         y = "Predicted probability") +
    theme_bw() +
    theme(text = element_text(size = 40), axis.title.x = element_text(margin = margin(20, 0, 0, 0)),
          axis.title.y = element_text(margin = margin(0, 10, 0, 0)))
  ggsave(file, p, width = 15, height = 11, compression = "lzw")
}

plot_event_rate <- function(d, file) {
  tab <- as.data.frame(table(exposure = factor(d$high, levels = 0:1), itj = d$itj))
  tab <- tab %>% dplyr::group_by(itj) %>% dplyr::mutate(freq = Freq / sum(Freq))
  p <- ggplot(tab, aes(fill = exposure, y = freq * 100, x = itj)) +
    geom_bar(position = "stack", stat = "identity", alpha = 0.6) +
    scale_fill_manual("Environmental\nexposure", values = c("#103f91", "red"),
                      labels = c("Low restriction\n(LR)", "High restriction\n(HR)")) +
    xlab("ITJ") + ylab("Event rate (%)") +
    theme_classic() +
    theme(legend.text = element_text(size = 60), legend.title = element_text(size = 60, vjust = 2),
          axis.title = element_text(size = 60, color = "black"), axis.text = element_text(size = 60, color = "black"),
          aspect.ratio = 1.4, legend.key.size = unit(2, "cm"), axis.title.x = element_text(margin = margin(20, 0, 0, 0)),
          legend.key.spacing.y = unit(1, "cm"))
  ggsave(file, p, width = 20, height = 15, compression = "lzw")
}

step_lockdown <- function() {
  step_banner("lockdown exposure and ITJ-3")
  itj <- load_obj("itj")$assignment
  tab <- load_metadata()$patients
  tab <- tab[match(itj$patient, tab$MHH_PatID), ]
  d <- data.frame(patient = itj$patient, itj = factor(sub("^ITJ-", "", itj$ITJ), levels = 1:3),
                  ga = as.numeric(tab[[LOCKDOWN_COLS[["ga"]]]]), lockdown = as.numeric(tab[[LOCKDOWN_COLS[["lockdown"]]]]))
  d$itj3 <- as.integer(d$itj == 3)
  stopifnot(!anyNA(d$ga), !anyNA(d$lockdown))
  fig <- mk(DIR$fig, "lockdown")

  res <- lockdown_cutoff(d)
  message("GLM-derived cutoff: ", round(res$cutoff, 2), " months (AUC ", round(res$auc, 3), "); cutoff used for the groups: ",
          LOCKDOWN_CUTOFF, " months")
  plot_cutoff(res$data, res$cutoff, file.path(fig, "ed10a_glm_cutoff.tiff"))

  d$high <- as.integer(d$lockdown >= LOCKDOWN_CUTOFF)
  plot_event_rate(d, file.path(fig, "ed10b_event_rate.tiff"))
  write_tbl(d[c("patient", "itj", "ga", "lockdown", "high")], "lockdown_groups_chipcytometry_cohort")
  write_tbl(data.frame(model_cutoff = res$cutoff, auc = res$auc, used_cutoff = LOCKDOWN_CUTOFF), "lockdown_cutoff")
}
