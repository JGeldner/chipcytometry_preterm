############################################################
# 07_effects.R - sourced by run_pipeline.R
# Effect sizes: Cliff's delta heatmaps (Fig. 2, 3, 4) and the effect size plot of clinical variables (Fig. 5).
############################################################

# Cliff's delta (group 1 vs group 0) with Wilcoxon p-value of one feature
binary_effect <- function(feature, outcome) {
  res <- c(Ds = NA_real_, Ps = NA_real_, intLow = NA_real_, intHigh = NA_real_)
  ok <- stats::complete.cases(feature, outcome)
  if (sum(ok) <= 2 || length(unique(feature[ok])) < 2 || length(unique(outcome[ok])) < 2) return(res)
  f0 <- feature[ok & outcome == 0]; f1 <- feature[ok & outcome == 1]
  cd <- effsize::cliff.delta(f = f0, d = f1)
  res[] <- c(cd$estimate, suppressWarnings(stats::wilcox.test(f0, f1)$p.value), cd$conf.int[1], cd$conf.int[2])
  res
}

# contrasts: list(label = list(x = feature table, y = 0/1 outcome))
effect_table <- function(contrasts) {
  do.call(rbind, lapply(names(contrasts), function(k) {
    x <- contrasts[[k]]$x; y <- contrasts[[k]]$y
    r <- t(vapply(x, binary_effect, numeric(4), outcome = y))
    data.frame(metavariable = colnames(x), timepoint = k, r, row.names = NULL, check.names = FALSE)
  }))
}

effect_theme <- function(label_angle = 0, hjust = 0.5, vjust = 0.3) {
  theme_minimal() +
    theme(axis.text.y = element_text(size = 80, hjust = 1, vjust = 0.35),
          plot.title = element_blank(), axis.title = element_blank(),
          legend.text = element_text(size = 50), legend.key.size = unit(4, "cm"),
          legend.title = element_text(size = 60, margin = margin(b = 20)),
          plot.background = element_blank(), panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(), panel.border = element_blank(), strip.text = element_blank())
}

# Heatmap of the effect sizes; the features are arranged in groups.
#   style "trajectory": groups = trajectory groups, rows sorted by the mean absolute effect size (Fig. 2, 3)
#   style "manual":     groups = predefined groups, rows in the given order (Fig. 4)
effect_heatmap <- function(res, order, groups, group_colors, file, style = c("trajectory", "manual"),
                           signif_only = FALSE, q_cutoff = NA, label_angle = 0, hjust = 0.5, vjust = 0.3,
                           width = 17, title = NULL) {
  style <- match.arg(style)
  all_res <- res
  dat <- stats::na.omit(res)
  dat <- dat[dat$metavariable != "MN", ]
  if (signif_only) dat <- dat %>% group_by(metavariable) %>% filter(any(Ps < 0.05)) %>% ungroup()
  if (!is.na(q_cutoff)) dat <- dat %>% group_by(metavariable) %>% filter(any(abs(Ds) > q_cutoff)) %>% ungroup()
  dat <- as.data.frame(dat)
  features <- unique(dat$metavariable)

  # contrasts without a value for a feature are drawn as empty tiles
  full <- expand.grid(metavariable = features, timepoint = order, stringsAsFactors = FALSE)
  dat <- merge(full, dat, by = c("metavariable", "timepoint"), all.x = TRUE)
  stopifnot(all(features %in% unlist(groups)))
  dat$group <- rep(names(groups), lengths(groups))[match(dat$metavariable, unlist(groups))]
  dat$group <- factor(dat$group, levels = names(groups))
  dat$timepoint <- factor(dat$timepoint, levels = c(order, " ", "  "))
  dat$tile_size <- ifelse(dat$Ps < 0.05, 6, 0)
  n_tp <- length(order)

  if (style == "trajectory") {
    dat <- dat %>% group_by(metavariable) %>% mutate(eff_sum = mean(abs(stats::na.omit(Ds)))) %>% ungroup() %>%
      as.data.frame()
    lv <- dat %>% distinct(group, metavariable, eff_sum) %>% arrange(group, eff_sum) %>% pull(metavariable)
    dat$metavariable <- factor(dat$metavariable, levels = lv)
    p <- ggplot(dat, aes(x = timepoint, y = metavariable)) +
      geom_tile(aes(fill = Ds), color = "black", linewidth = 2) +
      scale_fill_gradient2(name = "Effect\nsize", low = "blue", mid = "white", high = "red", midpoint = 0,
                           na.value = "white", guide = guide_colorbar(display = "gradient", order = 1)) +
      geom_point(data = dat[dat$Ps < 0.05 & !is.na(dat$Ps), ], aes(size = tile_size), shape = 8, color = "black",
                 stroke = 3, alpha = 0.75) +
      scale_size_continuous(name = "P-value\n<0.05", range = c(6, 6), labels = c("")) +
      guides(size = guide_legend(order = 2, keywidth = unit(4, "cm"), keyheight = unit(2, "cm"),
                                 override.aes = list(size = 10))) +
      ggnewscale::new_scale_fill() +
      geom_tile(aes(fill = eff_sum, x = n_tp + 1, width = 0.5)) +
      viridis::scale_fill_viridis(name = "Cum.\neffect\nsize", guide = guide_colorbar(order = 3)) +
      ggnewscale::new_scale_fill() +
      geom_tile(aes(fill = group, x = n_tp + 1.6, width = 0.5)) +
      scale_fill_manual(name = "Trajectory\ngroup", values = group_colors, labels = NULL, guide = guide_legend(order = 4)) +
      facet_grid(rows = vars(group), scales = "free_y", space = "free_y") +
      effect_theme() +
      theme(axis.text.x = element_text(size = 80, hjust = hjust, vjust = vjust, angle = label_angle),
            legend.box.margin = margin(t = 0, r = 0, b = 0, l = 60), legend.spacing.y = unit(4, "cm"))
  } else {
    dat$group_metavariable <- paste(dat$group, dat$metavariable, sep = "_")
    lv <- unlist(lapply(names(groups), function(k) paste(k, rev(groups[[k]]), sep = "_")))
    dat$group_metavariable <- factor(dat$group_metavariable, levels = lv[lv %in% dat$group_metavariable])
    labels <- ifelse(order == "TP1c", "TP1<sub>C</sub>", ifelse(order == "TP1p", "TP1<sub>P</sub>", order))
    keep <- unique(dat[, c("group", "metavariable")])
    group_labels <- data.frame(group = names(groups),
                               y = (as.numeric(table(factor(keep$group, levels = names(groups)))) + 1) / 2)
    dat$tile_size <- ifelse(dat$Ps < 0.05, 6, 2)
    p <- ggplot(dat, aes(x = timepoint, y = group_metavariable)) +
      geom_tile(aes(fill = Ds), color = "black", linewidth = 2) +
      scale_fill_gradient2(name = "Effect\nsize", low = "blue", mid = "white", high = "red", midpoint = 0,
                           na.value = "white", guide = guide_colorbar(display = "gradient", order = 1)) +
      geom_point(data = dat[dat$Ps < 0.05 & !is.na(dat$Ps), ], aes(size = tile_size), shape = 8, color = "black",
                 stroke = 3) +
      scale_size_continuous(name = "P-value\n<0.05", range = c(6, 6), labels = c("")) +
      guides(size = guide_legend(order = 2, keywidth = unit(4, "cm"), keyheight = unit(2, "cm"),
                                 override.aes = list(size = 10))) +
      ggnewscale::new_scale_fill() +
      geom_tile(aes(fill = group, x = n_tp + 0.7, width = 0.25)) +
      scale_fill_manual(values = group_colors, labels = NULL, guide = "none") +
      scale_y_discrete(labels = function(x) gsub(".*_", "", x)) +
      scale_x_discrete(labels = labels) +
      geom_text(data = group_labels, aes(x = n_tp + 0.7, y = y, label = group), size = 16, color = "white",
                angle = 90, vjust = 0.5, inherit.aes = FALSE) +
      facet_grid(rows = vars(group), scales = "free_y", space = "free_y") +
      labs(title = title) +
      effect_theme() +
      theme(axis.text.x = ggtext::element_markdown(size = 80, hjust = 1, vjust = 1),
            plot.title = element_text(size = 80, hjust = 0.5), legend.justification = c(1, 0.9))
  }
  ggsave(file, p, width = width, height = 3 + length(features))
  all_res
}

############################################################
# Fig. 2 and 3: timepoint and group contrasts of the cell frequencies
############################################################

step_effects <- function() {
  step_banner("effect sizes of Fig. 2 and 3")
  tabs <- load_obj("freq_tables")
  fig <- mk(DIR$fig, "effects")
  traj_colors <- TRAJECTORY_COLORS

  for (set in c("pbmc", "mct")) {
    freq <- if (set == "pbmc") tabs$freq else tabs$freq_mct
    feat <- setdiff(colnames(freq), c("chip", "timepoint", "group"))
    tag <- if (set == "pbmc") "" else "b"

    # Fig. 2: term (CB) vs preterm (TP1c) and adult (AB) vs term
    pta <- freq[freq$timepoint %in% c("TP1c", "CB", "AB"), ]
    contr <- list("T vs P" = list(x = pta[pta$timepoint %in% c("TP1c", "CB"), feat],
                                  y = as.numeric(pta$timepoint[pta$timepoint %in% c("TP1c", "CB")] == "CB")),
                  "A vs T" = list(x = pta[pta$timepoint %in% c("CB", "AB"), feat],
                                  y = as.numeric(pta$timepoint[pta$timepoint %in% c("CB", "AB")] == "AB")))
    res <- effect_table(contr)
    effect_heatmap(res, c("T vs P", "A vs T"), EFFECT_GROUPS[[paste0("fig2", tag)]], traj_colors,
                   file.path(fig, paste0(if (set == "pbmc") "Fig2" else "ED2g", "_effsizes_heatmap_scale_mean.tiff")), "trajectory",
                   label_angle = 45, hjust = 1, vjust = 1, width = 13) -> out
    write_tbl(out, paste0("effect_sizes_fig2", tag))

    # Fig. 3: consecutive timepoints of the preterm infants
    tp <- freq[freq$timepoint %in% TP_LEVELS, ]
    pair <- function(a, b) {
      s <- tp[tp$timepoint %in% c(a, b), ]
      list(x = s[feat], y = as.numeric(s$timepoint == b))
    }
    lab <- c("TP1p\nvs\nTP1c", "TP2\nvs\nTP1p", "TP3\nvs\nTP2")
    contr <- stats::setNames(list(pair("TP1c", "TP1p"), pair("TP1p", "TP2"), pair("TP2", "TP3")), lab)
    res <- effect_table(contr)
    effect_heatmap(res, lab, EFFECT_GROUPS[[paste0("fig3", tag)]], traj_colors,
                   file.path(fig, paste0(if (set == "pbmc") "Fig3" else "ED5g", "_effsizes_heatmap_scale_mean.tiff")), "trajectory",
                   label_angle = 0, width = 17) -> out
    write_tbl(out, paste0("effect_sizes_fig3", tag))
  }
}
