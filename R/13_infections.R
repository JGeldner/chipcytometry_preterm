############################################################
# 13_infections.R - sourced by run_pipeline.R
# Post-discharge infections by environmental restriction exposure group (Extended Data Fig. 11b-e).
# Poisson GLM adjusted for gestational age, estimated marginal rates per 365 days, pairwise contrasts with FDR correction.
############################################################

EXPOSURE_GROUPS <- c("NR_pre", "LR", "CR", "ER", "NR_post")
EXPOSURE_COLORS <- c(NR_pre = "#103f91", LR = "#ff866b", CR = "#fb0207", ER = "#861513", NR_post = "#333241")

infection_cohort <- function() {
  tab <- as.data.frame(readxl::read_excel(INFECTION_TABLE))
  colnames(tab) <- trimws(colnames(tab))
  flag <- tab[[INFECTION_COHORT_COL]]
  tab <- tab[!is.na(flag) & flag == "x", ]
  g <- as.character(tab[[INFECTION_COLS[["group"]]]])
  hit <- g %in% names(INFECTION_GROUP_MAP)
  g[hit] <- INFECTION_GROUP_MAP[g[hit]]
  stopifnot(all(g %in% EXPOSURE_GROUPS))
  tab$group <- factor(g, levels = EXPOSURE_GROUPS)
  tab$ga <- as.numeric(tab[[INFECTION_COLS[["ga"]]]])
  tab
}

# Poisson model for one outcome; returns the rates per group and the pairwise rate ratios
infection_model <- function(tab, outcome) {
  d <- data.frame(count = suppressWarnings(as.numeric(tab[[INFECTION_COLS[[outcome]]]])), group = tab$group, ga = tab$ga)
  d <- d[!is.na(d$count), ]
  fit <- stats::glm(count ~ group + ga, family = stats::poisson(link = "log"), data = d)
  dispersion <- sum(stats::residuals(fit, type = "pearson")^2) / stats::df.residual(fit)
  emm <- emmeans::emmeans(fit, "group", offset = log(365))
  rates <- as.data.frame(emm, type = "response")
  colnames(rates)[2] <- "rate"
  pairs <- emmeans::contrast(emm, method = "pairwise", adjust = "fdr")
  ratios <- as.data.frame(summary(pairs, type = "response", infer = TRUE, adjust = "none"))
  ratios$p.unadj <- ratios$p.value
  ratios$p.fdr <- as.data.frame(pairs)$p.value
  list(data = d, dispersion = dispersion, rates = rates,
       ratios = ratios[c("contrast", "ratio", "SE", "asymp.LCL", "asymp.UCL", "p.unadj", "p.fdr")])
}

# Rows of the brackets: compared groups, label and height (brackets that overlap are placed on separate levels)
bracket_data <- function(ratios, top) {
  parts <- strsplit(gsub("[()]", "", as.character(ratios$contrast)), " / ")
  b <- data.frame(group1 = vapply(parts, `[`, "", 1), group2 = vapply(parts, `[`, "", 2), p = ratios$p.fdr)
  b$x1 <- pmin(match(b$group1, EXPOSURE_GROUPS), match(b$group2, EXPOSURE_GROUPS))
  b$x2 <- pmax(match(b$group1, EXPOSURE_GROUPS), match(b$group2, EXPOSURE_GROUPS))
  b <- b[order(b$x2 - b$x1, b$x1), ]
  b$level <- 0L
  for (i in seq_len(nrow(b))) {
    level <- 1L
    while (any(b$level[seq_len(i - 1)] == level & b$x1[seq_len(i - 1)] < b$x2[i] & b$x1[i] < b$x2[seq_len(i - 1)])) level <- level + 1L
    b$level[i] <- level
  }
  b$label <- ifelse(b$p < 0.001, "***", ifelse(b$p < 0.01, "**", ifelse(b$p < 0.05, "*", "ns")))
  b$y.position <- top * (1 + 0.12 * b$level)
  b
}

# mean and SEM of the observed counts per group with the significance brackets of the model
infection_plot <- function(d, ratios, title, file) {
  m <- d %>% dplyr::group_by(group) %>%
    dplyr::summarise(mean_count = mean(count), sem_count = stats::sd(count) / sqrt(dplyr::n()), .groups = "drop")
  p <- ggplot(m, aes(x = group, y = mean_count, fill = group, color = group)) +
    geom_col(width = 0.6) +
    geom_linerange(aes(ymin = mean_count, ymax = mean_count + sem_count), linewidth = 0.8) +
    geom_crossbar(aes(y = mean_count + sem_count, ymin = mean_count + sem_count, ymax = mean_count + sem_count),
                  width = 0.2, linewidth = 0.4) +
    ggprism::add_pvalue(bracket_data(ratios, max(m$mean_count + m$sem_count)), xmin = "group1", xmax = "group2",
                        label = "label", y.position = "y.position", tip.length = 0.01, colour = "black") +
    scale_fill_manual(values = EXPOSURE_COLORS, guide = "none") +
    scale_color_manual(values = EXPOSURE_COLORS, guide = "none") +
    labs(title = title, y = "Number of events") +
    ggprism::theme_prism(axis_text_angle = 45) +
    theme(axis.title.x = element_blank(), plot.title = element_text(hjust = 0.5), aspect.ratio = 1)
  ggsave(file, p, width = 6, height = 6, compression = "lzw")
}

step_infections <- function() {
  step_banner("post-discharge infections")
  tab <- infection_cohort()
  fig <- mk(DIR$fig, "infections")
  outcomes <- c(URTI = "URTI", LRTI = "LRTI", fever = "Fever episodes", GE = "GE")
  letters_ed11 <- c(URTI = "b", LRTI = "c", fever = "d", GE = "e")

  results <- lapply(names(outcomes), function(o) {
    res <- infection_model(tab, o)
    infection_plot(res$data, res$ratios, outcomes[[o]], file.path(fig, paste0("ed11", letters_ed11[[o]], "_", o, ".tiff")))
    res
  })
  names(results) <- names(outcomes)
  write_tbl(do.call(rbind, Map(function(r, o) cbind(outcome = outcomes[[o]], r$ratios), results, names(results))),
            "infections_rate_ratios")
  write_tbl(do.call(rbind, Map(function(r, o) cbind(outcome = outcomes[[o]], r$rates), results, names(results))),
            "infections_estimated_rates")
  write_tbl(data.frame(outcome = outcomes, dispersion = vapply(results, function(r) r$dispersion, numeric(1))),
            "infections_dispersion")
  write_tbl(as.data.frame(table(group = tab$group)), "infections_group_sizes")
}
