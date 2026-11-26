############################################################
# 09_trajectories.R - sourced by run_pipeline.R
# k-means clustering of the mean frequency profiles of the subclusters (kml): Fig. 2, 3 and Extended Data Fig. 2f, 5f.
############################################################

# z-scored mean profile of every subcluster over the given timepoints
mean_profiles <- function(freq, features, timepoints) {
  d <- freq[freq$timepoint %in% timepoints, ]
  m <- t(vapply(features, function(f) tapply(d[[f]], factor(d$timepoint, levels = timepoints), mean), numeric(length(timepoints))))
  colnames(m) <- timepoints
  (m - rowMeans(m)) / apply(m, 1, stats::sd)
}

# number of clusters: fixed, or the maximum of the mean Calinski-Harabatz criterion (2 - 6 clusters)
trajectory_clusters <- function(profiles, k = NA) {
  cld <- kml::clusterLongData(profiles, idAll = rownames(profiles))
  set.seed(SEED)
  kml::kml(cld, nbRedrawing = 1000, toPlot = "none", parAlgo = kml::parALGO(startingCond = "kmeans++", imputationMethod = "copyMean",
                                                          scale = TRUE, saveFreq = Inf))
  if (is.na(k)) {
    crit <- vapply(2:6, function(n) mean(unlist(lapply(methods::slot(cld, paste0("c", n)),
                                                       function(x) x@criterionValues[["Calinski.Harabatz"]]))), numeric(1))
    k <- which.max(crit) + 1
  }
  paste("Group", as.character(kml::getClusters(cld, nbCluster = k)))
}

trajectory_plot <- function(profiles, groups, order, file, x_levels, x_labels = ggplot2::waiver()) {
  d <- as.data.frame(profiles)
  d$celltype <- rownames(profiles)
  d$clusters <- factor(groups, levels = order)
  d <- tidyr::pivot_longer(d, cols = all_of(x_levels))
  d$name <- factor(d$name, levels = x_levels)
  p <- ggplot(d, aes(x = name, y = value, group = celltype, color = clusters)) +
    geom_smooth(se = FALSE, linewidth = 3) +
    scale_color_manual(values = TRAJECTORY_COLORS) +
    theme_bw() +
    scale_x_discrete(expand = c(0.1, 0.1), labels = x_labels) +
    scale_y_continuous(expand = c(0.1, 0.1), breaks = c(-1, 0, 1)) +
    facet_wrap(~clusters, ncol = 1) +
    theme(axis.title = element_blank(), aspect.ratio = 0.6, axis.text.y = element_text(size = 70),
          axis.text.x = element_text(size = 80, angle = 0, vjust = 0.5), axis.ticks.x = element_line(),
          panel.spacing = unit(2, "lines"), strip.text = element_blank())
  save_px(p, file, 1150, 2000)
}

step_trajectories <- function() {
  step_banner("clustered mean trajectories")
  tabs <- load_obj("freq_tables")
  fig <- mk(DIR$fig, "trajectories")
  members <- list()

  for (set in c("pbmc", "mct")) {
    freq <- if (set == "pbmc") tabs$freq else tabs$freq_mct
    features <- sort(setdiff(colnames(freq), c("chip", "timepoint", "group")), method = "radix")   # row order = order of the kml input
    freq[features][is.na(freq[features])] <- 0
    ids <- if (set == "pbmc") c("fig3", "fig2") else c("ed5f", "ed2f")

    # preterm timepoints
    prof <- mean_profiles(freq, features, TP_LEVELS)
    g <- trajectory_clusters(prof, TRAJECTORY_K[[ids[1]]])
    trajectory_plot(prof, g, TRAJECTORY_ORDER[[ids[1]]], file.path(fig, paste0(ids[1], "_clustered_trajectories.tiff")),
                    TP_LEVELS, tp_labels_expr(TP_LEVELS))
    members[[ids[1]]] <- data.frame(subcluster = features, group = g)

    # preterm (TP1c), term (CB) and adult (AB)
    prof <- mean_profiles(freq, features, c("TP1c", "CB", "AB"))
    colnames(prof) <- c("P", "T", "A")
    g <- trajectory_clusters(prof, TRAJECTORY_K[[ids[2]]])
    trajectory_plot(prof, g, TRAJECTORY_ORDER[[ids[2]]], file.path(fig, paste0(ids[2], "_clustered_trajectories.tiff")),
                    c("P", "T", "A"))
    members[[ids[2]]] <- data.frame(subcluster = features, group = g)
  }
  writexl::write_xlsx(members, file.path(DIR$tab, "trajectory_groups.xlsx"))
  save_obj(members, "trajectory_groups")
}
