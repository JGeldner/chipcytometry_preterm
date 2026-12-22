############################################################
# 07_effects.R - sourced by run_pipeline.R
# Effect sizes: Cliff's delta heatmaps (Fig. 2, 3, 4) and the effect size plot of clinical variables (Fig. 5).
############################################################

# Infant of every chip (random intercept of the GLMM); every term (CB) and adult (AB) control is a separate individual
child_id <- function(tab) {
  meta <- load_metadata()$chips
  id <- meta$MHH_PatID[match(tab$chip, meta[[CLINICAL_COLS$chip]])]
  control <- is.na(id) & tab$timepoint %in% c("CB", "AB")
  id[control] <- tab$chip[control]
  if (anyNA(id)) stop("No infant ID for chip(s): ", paste(tab$chip[is.na(id)], collapse = ", "))
  id
}

# Suffix of the output files; empty for the final analysis (GLM(M), BH), so that other settings do not overwrite its files
effect_tag <- function() if (EFFECT_TEST == "glm" && EFFECT_P_ADJUST == "BH") "" else paste0("_", EFFECT_TEST, "_", EFFECT_P_ADJUST)
effect_file <- function(file) sub("\\.tiff$", paste0(effect_tag(), ".tiff"), file)

# P value of the contrast of one feature (d: columns y = feature, g = outcome 0/1, id = infant)
#   "glm":      likelihood-ratio test of the outcome in a Gaussian model of the frequency; random intercept per infant (GLMM, ML)
#               if an infant has several samples in the contrast, otherwise GLM
#   "wilcoxon": Wilcoxon rank-sum test
contrast_test <- function(d, test) {
  tryCatch({
    if (test == "wilcoxon") {
      list(p = suppressWarnings(stats::wilcox.test(d$y[d$g == 0], d$y[d$g == 1])$p.value), model = "Wilcoxon", singular = NA)
    } else if (anyDuplicated(d$id) > 0 && length(unique(d$id)) > 1) {
      m0 <- suppressMessages(lme4::lmer(y ~ 1 + (1 | id), data = d, REML = FALSE))
      m1 <- suppressMessages(lme4::lmer(y ~ g + (1 | id), data = d, REML = FALSE))
      list(p = stats::anova(m0, m1)[["Pr(>Chisq)"]][2], model = "GLMM", singular = lme4::isSingular(m1))
    } else {
      m0 <- stats::glm(y ~ 1, data = d, family = stats::gaussian())
      m1 <- stats::glm(y ~ g, data = d, family = stats::gaussian())
      list(p = lmtest::lrtest(m0, m1)[["Pr(>Chisq)"]][2], model = "GLM", singular = NA)
    }
  }, error = function(e) list(p = NA_real_, model = "failed", singular = NA))
}

# Cliff's delta (group 1 vs group 0) of one feature, calculated on the observed values, and the P value of the contrast
binary_effect <- function(feature, outcome, id, test = EFFECT_TEST) {
  res <- data.frame(Ds = NA_real_, Ps = NA_real_, intLow = NA_real_, intHigh = NA_real_,
                    model = NA_character_, singular = NA, stringsAsFactors = FALSE)
  d <- data.frame(y = feature, g = outcome, id = id)
  d <- d[stats::complete.cases(d), , drop = FALSE]
  if (nrow(d) <= 2 || length(unique(d$y)) < 2 || length(unique(d$g)) < 2) return(res)
  cd <- effsize::cliff.delta(f = d$y[d$g == 0], d = d$y[d$g == 1])
  fit <- contrast_test(d, test)
  data.frame(Ds = unname(cd$estimate), Ps = fit$p, intLow = cd$conf.int[[1]], intHigh = cd$conf.int[[2]],
             model = fit$model, singular = fit$singular, stringsAsFactors = FALSE)
}

# Contrast of the timepoint / group b against a: feature table, 0/1 outcome (1 = b) and infant of every sample
contrast_of <- function(tab, features, a, b) {
  s <- tab[tab$timepoint %in% c(a, b), ]
  list(x = s[features], y = as.numeric(s$timepoint == b), id = child_id(s))
}

# contrasts: list(label = list(x = feature table, y = 0/1 outcome, id = infant)); Qs: P values adjusted across all
# subclusters of a contrast (EFFECT_P_ADJUST; "none": Qs = Ps)
effect_table <- function(contrasts) {
  res <- do.call(rbind, lapply(names(contrasts), function(k) {
    x <- contrasts[[k]]$x
    r <- do.call(rbind, lapply(x, binary_effect, outcome = contrasts[[k]]$y, id = contrasts[[k]]$id))
    data.frame(metavariable = colnames(x), timepoint = k, r, row.names = NULL, check.names = FALSE)
  }))
  res$Qs <- stats::ave(res$Ps, res$timepoint, FUN = function(p) stats::p.adjust(p, method = EFFECT_P_ADJUST))
  res$test <- EFFECT_TEST
  res$p_adjust <- EFFECT_P_ADJUST
  res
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

# Heatmap of the effect sizes; the features are arranged in groups. A star marks Qs < EFFECT_ALPHA.
#   style "trajectory": groups = trajectory groups, rows sorted by the mean absolute effect size (Fig. 2, 3)
#   style "manual":     groups = predefined groups, rows in the given order (Fig. 4). All listed features are drawn. Features
#                       that pass signif_only / q_cutoff but are not listed are added at the end without a group, the strongest
#                       positive effect on top.
effect_heatmap <- function(res, order, groups, group_colors, file, style = c("trajectory", "manual"),
                           signif_only = FALSE, q_cutoff = NA, label_angle = 0, hjust = 0.5, vjust = 0.3,
                           width = 17, title = NULL) {
  style <- match.arg(style)
  alpha <- EFFECT_ALPHA
  all_res <- res
  dat <- res[stats::complete.cases(res[c("Ds", "Ps", "Qs", "intLow", "intHigh")]), ]
  dat <- dat[dat$metavariable != "MN", ]
  dat <- dat %>% group_by(metavariable) %>%
    mutate(pass = (!signif_only | any(Qs < alpha)) & (is.na(q_cutoff) | any(abs(Ds) > q_cutoff))) %>%
    ungroup() %>% as.data.frame()

  listed <- if (style == "manual") setdiff(unique(unlist(groups)), "MN") else character(0)
  if (style == "manual") {
    not_found <- setdiff(listed, dat$metavariable)
    if (length(not_found))
      warning("No result for the listed subclusters: ", paste(not_found, collapse = ", "), call. = FALSE)
    added <- sort(setdiff(unique(dat$metavariable[dat$pass]), listed))
    message(length(added), " subcluster(s) pass the filters and are not in the groups; drawn at the end: ",
            if (length(added)) paste(added, collapse = ", ") else "none")
  }
  dat <- dat[dat$pass | dat$metavariable %in% listed, ]
  dat$pass <- NULL
  if (nrow(dat) == 0) stop("No subcluster is left after the filters (signif_only = ", signif_only, ", q_cutoff = ", q_cutoff, ").")
  features <- unique(dat$metavariable)

  # contrasts without a value for a feature are drawn as empty tiles
  full <- expand.grid(metavariable = features, timepoint = order, stringsAsFactors = FALSE)
  dat <- merge(full, dat, by = c("metavariable", "timepoint"), all.x = TRUE)
  dat$timepoint <- factor(dat$timepoint, levels = c(order, " ", "  "))
  n_tp <- length(order)
  star_label <- if (EFFECT_P_ADJUST == "none") paste0("P-value\n<", alpha) else paste0("q-value\n<", alpha)

  if (style == "trajectory") {
    stopifnot(all(features %in% unlist(groups)))
    dat$group <- rep(names(groups), lengths(groups))[match(dat$metavariable, unlist(groups))]
    dat$group <- factor(dat$group, levels = names(groups))
    dat$tile_size <- ifelse(dat$Qs < alpha, 6, 0)
    dat <- dat %>% group_by(metavariable) %>% mutate(eff_sum = mean(abs(stats::na.omit(Ds)))) %>% ungroup() %>%
      as.data.frame()
    lv <- dat %>% distinct(group, metavariable, eff_sum) %>% arrange(group, eff_sum) %>% pull(metavariable)
    dat$metavariable <- factor(dat$metavariable, levels = lv)
    p <- ggplot(dat, aes(x = timepoint, y = metavariable)) +
      geom_tile(aes(fill = Ds), color = "black", linewidth = 2) +
      scale_fill_gradient2(name = "Effect\nsize", low = "blue", mid = "white", high = "red", midpoint = 0,
                           na.value = "white", guide = guide_colorbar(display = "gradient", order = 1)) +
      geom_point(data = dat[dat$Qs < alpha & !is.na(dat$Qs), ], aes(size = tile_size), shape = 8, color = "black",
                 stroke = 3, alpha = 0.75) +
      scale_size_continuous(name = star_label, range = c(6, 6), labels = c("")) +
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
    # a subcluster listed in two groups is drawn once in each group
    group_df <- data.frame(metavariable = unname(unlist(groups)), group = rep(names(groups), lengths(groups)),
                           stringsAsFactors = FALSE)
    dat <- merge(dat, group_df, by = "metavariable", all.x = TRUE, sort = FALSE)
    if (is.null(names(group_colors))) names(group_colors) <- names(groups)

    # features without a group: last panel, strongest significant effect (positive first) on top, ties alphabetically
    new_pops <- sort(unique(dat$metavariable[is.na(dat$group)]))
    strongest <- vapply(new_pops, function(m) {
      d <- dat[dat$metavariable == m, ]
      s <- which(d$Qs < alpha)
      if (length(s)) d$Ds[s][which.max(abs(d$Ds[s]))] else 0
    }, numeric(1))
    new_pops <- new_pops[order(strongest, rev(seq_along(new_pops)))]

    dat$group_metavariable <- paste(ifelse(is.na(dat$group), ".new", as.character(dat$group)), dat$metavariable, sep = "_")
    lv <- unique(unlist(lapply(names(groups), function(k) paste(k, rev(groups[[k]]), sep = "_"))))
    lv <- c(lv[lv %in% dat$group_metavariable], paste0(".new_", new_pops))
    dat$group_metavariable <- factor(dat$group_metavariable, levels = lv)
    dat$group <- factor(dat$group, levels = names(groups))
    labels <- ifelse(order == "TP1c", "TP1<sub>C</sub>", ifelse(order == "TP1p", "TP1<sub>P</sub>", order))
    keep <- unique(dat[!is.na(dat$group), c("group", "metavariable")])
    n_rows <- as.numeric(table(factor(keep$group, levels = names(groups))))
    group_labels <- data.frame(group = names(groups), y = (n_rows + 1) / 2)[n_rows > 0, ]
    group_labels$group <- factor(group_labels$group, levels = names(groups))
    dat$tile_size <- ifelse(dat$Qs < alpha, 6, 2)
    p <- ggplot(dat, aes(x = timepoint, y = group_metavariable)) +
      geom_tile(aes(fill = Ds), color = "black", linewidth = 2) +
      scale_fill_gradient2(name = "Effect\nsize", low = "blue", mid = "white", high = "red", midpoint = 0,
                           na.value = "white", guide = guide_colorbar(display = "gradient", order = 1)) +
      geom_point(data = dat[dat$Qs < alpha & !is.na(dat$Qs), ], aes(size = tile_size), shape = 8, color = "black",
                 stroke = 3) +
      scale_size_continuous(name = star_label, range = c(6, 6), labels = c("")) +
      guides(size = guide_legend(order = 2, keywidth = unit(4, "cm"), keyheight = unit(2, "cm"),
                                 override.aes = list(size = 10))) +
      ggnewscale::new_scale_fill() +
      geom_tile(aes(fill = group, x = n_tp + 0.7, width = 0.25)) +
      scale_fill_manual(values = group_colors, labels = NULL, guide = "none", na.value = NA) +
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
  ggsave(effect_file(file), p, width = width, height = 3 + length(features))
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
    contr <- list("T vs P" = contrast_of(freq, feat, "TP1c", "CB"), "A vs T" = contrast_of(freq, feat, "CB", "AB"))
    res <- effect_table(contr)
    effect_heatmap(res, c("T vs P", "A vs T"), EFFECT_GROUPS[[paste0("fig2", tag)]], traj_colors,
                   file.path(fig, paste0(if (set == "pbmc") "Fig2" else "ED2g", "_effsizes_heatmap_scale_mean.tiff")), "trajectory",
                   label_angle = 45, hjust = 1, vjust = 1, width = 13) -> out
    write_tbl(out, paste0("effect_sizes_fig2", tag, effect_tag()))

    # Fig. 3: consecutive timepoints of the preterm infants
    lab <- c("TP1p\nvs\nTP1c", "TP2\nvs\nTP1p", "TP3\nvs\nTP2")
    contr <- stats::setNames(list(contrast_of(freq, feat, "TP1c", "TP1p"), contrast_of(freq, feat, "TP1p", "TP2"),
                                  contrast_of(freq, feat, "TP2", "TP3")), lab)
    res <- effect_table(contr)
    effect_heatmap(res, lab, EFFECT_GROUPS[[paste0("fig3", tag)]], traj_colors,
                   file.path(fig, paste0(if (set == "pbmc") "Fig3" else "ED5g", "_effsizes_heatmap_scale_mean.tiff")), "trajectory",
                   label_angle = 0, width = 17) -> out
    write_tbl(out, paste0("effect_sizes_fig3", tag, effect_tag()))
  }
}
