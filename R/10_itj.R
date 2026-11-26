############################################################
# 10_itj.R - sourced by run_pipeline.R
# Immune trajectory groups (ITJ-1 to ITJ-3): imputation, longitudinal clustering of every subcluster (kml),
# PCA / kNN graph / Leiden clustering of the infants, and the associated figures.
# Fig. 5b, 5c, 5g and Extended Data Fig. 8, 9a, 9b, 9e, 9f.
############################################################

ITJ_TIMEPOINTS <- c("TP1", "TP2", "TP3")
ROMAN <- c(A = "I", B = "II", C = "III", D = "IV", E = "V", F = "VI")

############################################################
# 1. IMPUTATION
############################################################

# Frequencies of the subclusters as infant x timepoint tables (t1, t2, t3), infants in the order of the metadata
patient_table <- function(freq, features) {
  meta <- load_metadata()$chips
  d <- freq[freq$chip %in% meta$chip_id, ]
  m <- match(d$chip, meta$chip_id)
  d$patient <- meta$MHH_PatID[m]
  d$tp <- meta$timepoint_cat[m]
  stopifnot(!anyDuplicated(d[c("patient", "tp")]))
  patients <- unique(meta$MHH_PatID)
  rows <- match(d$patient, patients)
  wide <- lapply(stats::setNames(features, features), function(f) {
    w <- matrix(NA_real_, length(patients), 3, dimnames = list(patients, c("t1", "t2", "t3")))
    w[cbind(rows, d$tp)] <- d[[f]]
    as.data.frame(w)
  })
  list(patients = patients, wide = wide)
}

# Random forest multiple imputation (mice, method "rf"): the mean of the imputed datasets is used; the imputation is repeated
# on the averaged table while values are missing.
impute_rf <- function(w) {
  while (anyNA(w)) {
    imp <- mice::mice(w, method = "rf", m = ITJ_IMPUTATIONS, maxit = ITJ_IMPUTE_ITER, seed = ITJ_IMPUTE_SEED,
                      printFlag = FALSE)
    sets <- mice::complete(imp, "all")
    w <- as.data.frame(Reduce("+", sets) / length(sets), row.names = rownames(w))
  }
  w
}
impute_safely <- function(w) tryCatch(impute_rf(w), error = function(e) NULL)

imputed_trajectories <- function(freq, features) {
  wide <- patient_table(freq, features)$wide
  if (N_WORKERS > 1) {
    cl <- parallel::makeCluster(N_WORKERS)
    on.exit(parallel::stopCluster(cl))
    parallel::clusterExport(cl, c("impute_rf", "impute_safely", "ITJ_IMPUTATIONS", "ITJ_IMPUTE_ITER", "ITJ_IMPUTE_SEED"))
    out <- parallel::parLapply(cl, wide, impute_safely)
  } else {
    out <- lapply(wide, impute_safely)
  }
  failed <- names(out)[vapply(out, is.null, logical(1))]
  if (length(failed)) message("Imputation failed for: ", paste(failed, collapse = ", "))
  out[!vapply(out, is.null, logical(1))]
}

############################################################
# 2. LONGITUDINAL CLUSTERING OF EVERY SUBCLUSTER
############################################################

# kml with k-means++ starts (1000 redrawings) for two to six clusters
kml_feature <- function(w) {
  set.seed(SEED)
  cld <- kml::clusterLongData(w, idAll = rownames(w), maxNA = 2)
  cld["initializationMethod"] <- "kmeans++"
  res <- kml::kml(cld, nbClusters = 2:6, nbRedrawing = 1000, toPlot = "none",
                  parAlgo = kml::parALGO(startingCond = "kmeans++", imputationMethod = "copyMean", scale = TRUE, saveFreq = Inf))
  if (methods::is(res, "ClusterLongData")) cld <- res      # kml stores the result in cld; the return value is the fallback
  stopifnot(length(cld@c2) > 0)
  cld
}

# number of clusters with the highest mean Calinski-Harabatz criterion; reduced until every cluster has at least
# ITJ_MIN_GROUP infants. NULL if no solution with two or more clusters remains.
select_partition <- function(cld) {
  crit <- vapply(2:6, function(n) mean(unlist(lapply(methods::slot(cld, paste0("c", n)),
                                                     function(x) x@criterionValues[["Calinski.Harabatz"]]))), numeric(1))
  k <- which.max(crit) + 1
  repeat {
    groups <- methods::slot(cld, paste0("c", k))[[1]]@clusters
    if (min(table(groups)) >= ITJ_MIN_GROUP) return(list(k = k, groups = groups))
    if (k == 2) return(NULL)
    k <- k - 1
  }
}

# Cluster assignment probabilities (CAP): for every infant, the fraction of the redrawings in which it was assigned
# to each cluster of the selected partition.
cluster_probabilities <- function(cld, k) {
  parts <- methods::slot(cld, paste0("c", k))
  letters_k <- LETTERS[seq_len(k)]
  m <- t(vapply(seq_along(cld@idAll), function(i) {
    a <- vapply(parts, function(p) as.character(p@clusters[i]), character(1))
    table(factor(a, levels = letters_k)) / length(parts)
  }, numeric(k)))
  rownames(m) <- cld@idAll
  m[, colSums(m) > 0, drop = FALSE]
}

# Clustering of all subclusters, selection of the partitions and the matrix of cluster assignment probabilities
trajectory_probabilities <- function(slds) {
  partitions <- lapply(slds, select_partition)
  kept <- names(partitions)[!vapply(partitions, is.null, logical(1))]
  message(length(kept), " of ", length(slds), " subclusters have a stable longitudinal clustering.")
  proba <- do.call(cbind, lapply(kept, function(f) {
    p <- cluster_probabilities(slds[[f]], partitions[[f]]$k)
    colnames(p) <- paste0(f, "_", colnames(p))
    p
  }))
  list(proba = proba, partitions = partitions)
}

# PCA, kNN graph and Leiden clustering of the infants
cluster_infants <- function(proba) {
  set.seed(42)
  pca <- stats::prcomp(proba)
  pcs <- pca$x[, seq_len(min(ITJ_N_PCS, ncol(pca$x)))]
  set.seed(42)
  knn <- bluster::makeKNNGraph(pcs, k = ITJ_KNN)
  leiden <- igraph::cluster_leiden(knn, n_iterations = 10000, resolution_parameter = ITJ_RESOLUTION,
                                   objective_function = "CPM")
  list(pca = pca, pcs = pcs, knn = knn, membership = leiden$membership)
}

############################################################
# 3. PLOTS
############################################################

plot_elbow <- function(pca) {
  ev <- data.frame(pcs = seq_along(pca$sdev), variance = pca$sdev^2 / sum(pca$sdev^2))
  ev$cumulative <- cumsum(ev$variance)
  ev <- ev[1:30, ]
  elbow <- ggplot(ev, aes(pcs, variance)) +
    geom_bar(stat = "identity") +
    geom_line(linewidth = 2) + geom_point(size = 6) +
    geom_line(aes(y = cumulative), colour = "grey", linewidth = 2) +
    geom_point(aes(y = cumulative), colour = "grey", size = 6) +
    scale_x_continuous(breaks = 1:nrow(ev)) +
    geom_vline(xintercept = ITJ_N_PCS, linewidth = 3) +
    xlab("PCs") + ylab("Percentage of explained variances") +
    theme_bw() +
    theme(axis.text = element_text(size = 50), axis.title = element_text(size = 50), aspect.ratio = 7.16 / 13.4)
  legend <- ggplot() +
    geom_segment(aes(x = 0.07, xend = 0.27, y = 2.13, yend = 2.13), color = "grey", linewidth = 4) +
    geom_point(aes(x = 0.17, y = 2.13), size = 10, color = "grey") +
    geom_text(aes(x = 0.17, y = 2.4), label = "Cumulative\nexplained\nvariance", size = 15, hjust = 0.5) +
    geom_segment(aes(x = 0.07, xend = 0.27, y = 1.5, yend = 1.5), color = "black", linewidth = 4) +
    geom_text(aes(x = 0.17, y = 1.7), label = "Selected\ncutoff", size = 15, hjust = 0.5) +
    xlim(0, 0.5) + ylim(0.5, 3) + theme_void()
  cowplot::plot_grid(elbow, legend, ncol = 2, rel_widths = c(3, 0.4))
}

plot_knn_graph <- function(knn, membership, file) {
  grDevices::tiff(file, width = 4000, height = 4000, compression = "lzw")
  set.seed(SEED)
  igraph::plot.igraph(knn, vertex.color = ITJ_COLORS[membership], vertex.size = 10, loop.size = 1, edge.width = 8,
                      vertex.label = NA)
  graphics::legend("bottomright", legend = paste0("ITJ-", seq_along(ITJ_COLORS)), col = ITJ_COLORS, pch = 16,
                   pt.cex = 25, cex = 20, bty = "n")
  grDevices::dev.off()
}

plot_itj_umap <- function(embedding, membership, file) {
  d <- data.frame(UMAP1 = embedding[, 1], UMAP2 = embedding[, 2], cluster = factor(membership, levels = 1:3))
  p <- ggplot(d, aes(UMAP1, UMAP2, color = cluster)) +
    geom_point(size = 15) +
    scale_color_manual(values = ITJ_COLORS) +
    theme_classic() +
    guides(color = guide_legend(override.aes = list(size = 20), title = "ITJ")) +
    theme(aspect.ratio = 1, legend.title = element_text(size = 60), axis.text = element_text(size = 50),
          axis.title = element_text(size = 60), legend.text = element_text(size = 60),
          axis.line = element_line(linewidth = 2))
  save_px(p, file, 1200, 1200)
}

# Eta squared (Kruskal-Wallis) of every cluster assignment probability between the ITJs
itj_effect_sizes <- function(proba, membership) {
  d <- data.frame(proba, cluster = factor(membership), check.names = FALSE)
  set.seed(SEED)
  res <- do.call(rbind, lapply(colnames(proba), function(v) {
    ef <- rstatix::kruskal_effsize(d, stats::as.formula(paste0("`", v, "` ~ cluster")), ci = TRUE)
    data.frame(trait = v, p.value = stats::kruskal.test(d[[v]], d$cluster)$p.value, effsize = ef$effsize,
               conf.low = ef$conf.low, conf.high = ef$conf.high)
  }))
  res <- res[order(res$effsize), ]
  res$trait <- factor(res$trait, levels = res$trait)
  res
}

plot_effect_sizes <- function(eff, file) {
  p <- ggplot(eff) +
    geom_segment(aes(y = trait, x = effsize, xend = conf.high), linewidth = 2) +
    geom_segment(aes(y = trait, x = conf.low, xend = effsize), linewidth = 2) +
    geom_vline(xintercept = 0, linetype = "longdash") +
    geom_point(aes(y = trait, x = effsize, fill = effsize), color = "black", size = 20, stroke = 3, shape = 21,
               show.legend = FALSE) +
    scale_fill_viridis_c() +
    theme_minimal() +
    labs(x = "Effect size") +
    theme(axis.title = element_text(size = 80), axis.title.y = element_blank(), axis.text = element_text(size = 80),
          aspect.ratio = 4)
  save_px(p, file, 1000, 1800)
}

roman_profile <- function(x) paste0(sub("_[A-F]$", "", x), "_", ROMAN[sub("^.*_", "", x)])

plot_profile_heatmap <- function(aggregated, traits, file) {
  m <- as.matrix(aggregated[rownames(aggregated) %in% traits, ])
  rownames(m) <- roman_profile(rownames(m))
  h <- ComplexHeatmap::Heatmap(m, rect_gp = grid::gpar(col = "grey", lwd = 0.1),
                               column_labels = paste0("ITJ-", 1:3), column_names_rot = 45,
                               row_names_gp = grid::gpar(fontsize = 60), column_names_gp = grid::gpar(fontsize = 60),
                               row_names_max_width = grid::unit(12, "cm"), row_dend_width = grid::unit(4, "cm"),
                               row_dend_gp = grid::gpar(lwd = 3), column_dend_gp = grid::gpar(lwd = 3),
                               heatmap_legend_param = list(title = "Mean\ntrajectory\nprobability\n",
                                                           title_gp = grid::gpar(fontsize = 50),
                                                           labels_gp = grid::gpar(fontsize = 50),
                                                           legend_height = grid::unit(10, "cm"),
                                                           grid_width = grid::unit(2, "cm")))
  grDevices::tiff(file, width = 900, height = 2200, compression = "lzw")
  ComplexHeatmap::draw(h, heatmap_legend_side = "right")
  grDevices::dev.off()
}

# long table of the imputed trajectories: subcluster, infant, ITJ, timepoint, value
trajectory_data <- function(imputed, membership, patients) {
  itj <- stats::setNames(membership, patients)
  do.call(rbind, lapply(names(imputed), function(f) {
    w <- imputed[[f]]
    data.frame(subcluster = f, patient = rownames(w), ITJ = factor(itj[rownames(w)]),
               timepoint = rep(ITJ_TIMEPOINTS, each = nrow(w)), value = unlist(w, use.names = FALSE))
  }))
}

# Extended Data Fig. 8: imputed trajectories of every infant (grey) and mean trajectories of the kml clusters
plot_kml_overview <- function(imputed, partitions, file) {
  dat <- do.call(rbind, lapply(names(imputed), function(f) {
    w <- imputed[[f]]
    g <- partitions[[f]]$groups
    data.frame(subcluster = f, patient = rownames(w), timepoint = rep(ITJ_TIMEPOINTS, each = nrow(w)),
               value = unlist(w, use.names = FALSE),
               cluster = if (is.null(g)) NA_character_ else rep(unname(ROMAN[as.character(g)]), 3))
  }))
  dat$subcluster <- factor(dat$subcluster, levels = c(intersect(SUBCLUSTER_ORDER, unique(dat$subcluster)),
                                                    setdiff(unique(dat$subcluster), SUBCLUSTER_ORDER)))
  p <- ggplot(dat, aes(timepoint, value, group = patient)) +
    geom_line(alpha = 0.2) +
    geom_smooth(data = dat[!is.na(dat$cluster), ], aes(group = cluster, color = cluster), se = FALSE, linewidth = 4) +
    facet_wrap(~subcluster, scales = "free") +
    labs(x = "Timepoint", y = "% of MNC", color = "Cluster") +
    theme_minimal() +
    theme(axis.text = element_text(size = 80), legend.text = element_text(size = 80),
          axis.title = element_text(size = 80), strip.text = element_text(size = 80),
          legend.title = element_text(size = 80), legend.key.size = unit(2, "cm"))
  save_px(p, file, 5000, 5000)
}

# strip of a facet: background in the colour of an ITJ, text black on the yellow ITJ-2 and white otherwise
strip_theme <- function(itj_of_panel, bold = TRUE) {
  fill <- ITJ_COLORS[itj_of_panel]
  text_color <- ifelse(itj_of_panel == 2, "black", "white")
  list(fill = fill, text_color = text_color,
       strip = ggh4x::strip_themed(
         background_x = ggh4x::elem_list_rect(fill = fill),
         text_x = lapply(text_color, function(col) ggtext::element_markdown(color = col, padding = margin(t = 10, b = 0),
                                                                            face = if (bold) "bold" else "plain"))))
}

# Fig. 5c: mean trajectories of the subclusters with the largest differences between the ITJs. The panels are ordered by effect
# size; the size of the circle in the strip follows the rank of the effect size.
plot_top_trajectories <- function(traj, eff, file) {
  top <- utils::tail(eff, ITJ_N_FIG5C)
  features <- rev(unique(sub("_[A-F]$", "", top$trait)))
  n <- length(features)
  stopifnot(length(ITJ_STRIP_FIG5C) == n)
  d <- traj[traj$subcluster %in% features, ]
  d$subcluster <- factor(d$subcluster, levels = features)
  d$timepoint <- factor(d$timepoint, levels = ITJ_TIMEPOINTS)
  strips <- strip_theme(ITJ_STRIP_FIG5C)
  legend_df <- data.frame(x = rep(Inf, 2), y = rep(Inf, 2), effsize = range(top$effsize))
  p <- ggplot(d, aes(timepoint, value, group = ITJ)) +
    geom_smooth(aes(color = ITJ), se = TRUE, linewidth = 4, alpha = 0.2) +
    ggh4x::facet_wrap2(~subcluster, scales = "free", ncol = 6, strip = strips$strip) +
    scale_color_manual(values = ITJ_COLORS, name = "ITJ") +
    scale_x_discrete(expand = c(0.05, 0.05)) +
    scale_y_continuous(expand = c(0.05, 0.05)) +
    labs(x = "Timepoint") +
    geom_point(data = legend_df, aes(x = x, y = y, size = effsize), alpha = 0, inherit.aes = FALSE, pch = 21, stroke = 6) +
    scale_size_continuous(name = "Effect\nsize", limits = range(top$effsize), range = c(5, 35)) +
    guides(size = guide_legend(reverse = TRUE, override.aes = list(alpha = 1, color = "black"))) +
    theme_minimal() +
    theme(text = element_text(size = 80), aspect.ratio = 1, axis.title.y = element_blank(),
          panel.spacing = unit(3, "cm"), axis.text.x = element_text(vjust = -1),
          axis.title.x = element_text(vjust = -1, color = "white"),
          legend.box.margin = margin(0, 0, 0, 2, "cm"), legend.key.size = unit(7, "lines"),
          legend.justification = c("left", "center"),
          panel.grid.major = element_blank(), panel.grid.minor = element_blank())
  # the first legend (ITJ) is moved up
  g <- ggplotGrob(p)
  box <- which(g$layout$name == "guide-box-right")
  legends <- g$grobs[[box]]
  legends$grobs[[1]]$vp$y <- unit(1.15, "npc")
  legends$grobs[[1]]$vp$justification <- c(0.5, 0.5)
  g$grobs[[box]] <- legends
  # circles in the strips
  size_mm <- rev(seq(from = 15, to = 32, length.out = n))
  for (i in seq_along(grep("strip-t", g$layout$name))) {
    id <- grep("strip-t", g$layout$name)[i]
    strip <- g$grobs[[id]]
    circle <- grid::pointsGrob(x = grid::unit(0.1, "npc"), y = grid::unit(0.5, "npc"), pch = 21, size = grid::unit(size_mm[i], "mm"),
                               gp = grid::gpar(col = ifelse(ITJ_STRIP_FIG5C[i] == 2, "black", "white"), lwd = 10,
                                               fill = strips$fill[i]))
    strip$grobs[[1]] <- grid::gTree(children = grid::gList(strip$grobs[[1]], circle))
    g$grobs[[id]] <- strip
  }
  save_px(ggplotify::as.ggplot(g), file, 4500, 1600)
}

############################################################
# 4. ASSOCIATIONS WITH CLINICAL AND ENVIRONMENTAL VARIABLES
############################################################

# variables of the infants in the order of the ITJ table (names as made by make.names, as used for the metadeconfoundR analysis)
patient_metadata <- function(patients) {
  tab <- load_metadata()$patients
  tab <- tab[match(patients, tab$MHH_PatID), ]
  tab <- tab[!colnames(tab) %in% c("MHH_PatID", "chip_id", "timepoint_cat")]
  colnames(tab) <- make.names(colnames(tab), unique = TRUE)
  rownames(tab) <- seq_along(patients)
  tab
}

# new names for the metadeconfoundR output (variables and the confounders listed in the status); variables without a new name
# keep their name
rename_metadeconfound <- function(res, names_old_new) {
  new_name <- function(x) {
    m <- unname(names_old_new[as.character(x)])
    ifelse(is.na(m), as.character(x), m)
  }
  res$metaVariable <- new_name(res$metaVariable)
  res$status <- vapply(strsplit(as.character(res$status), ": "), function(s) {
    if (length(s) == 1) return(s)
    paste(s[1], paste(new_name(strsplit(s[2], ", ")[[1]]), collapse = ", "), sep = ": ")
  }, character(1))
  res
}

# Fig. 5g: effect sizes of the most informative subclusters on the associated variables at every timepoint
plot_dotplot <- function(res, file) {
  stopifnot(length(ITJ_STRIP_FIG5G) == length(unique(res$feature)))
  tmp_meta <- tidyr::pivot_wider(res[c("feature", "metaVariable", "Ds", "timepoint")], id_cols = "metaVariable",
                                 names_from = c("feature", "timepoint"), values_from = "Ds")
  tmp_subset <- tidyr::pivot_wider(res[c("feature", "metaVariable", "Ds", "timepoint")], id_cols = "feature",
                                   names_from = c("metaVariable", "timepoint"), values_from = "Ds")
  meta_clust <- stats::hclust(stats::dist(as.data.frame(tmp_meta[2:ncol(tmp_meta)])))
  subset_clust <- stats::hclust(stats::dist(as.data.frame(tmp_subset[2:ncol(tmp_meta)])))
  res$feature <- factor(as.character(res$feature), levels = tmp_subset$feature[subset_clust$order])
  res$metaVariable <- factor(as.character(res$metaVariable), levels = tmp_meta$metaVariable[meta_clust$order])

  p <- ggplot(res, aes(x = timepoint, y = metaVariable)) +
    geom_point(aes(fill = Ds, size = abs(Ds), stroke = signif, shape = significance), alpha = 0.8, color = "black") +
    scale_fill_gradient2(low = "blue", mid = "white", high = "red", midpoint = 0, name = "Effect size") +
    ggh4x::facet_wrap2(~feature, ncol = 12, strip = strip_theme(ITJ_STRIP_FIG5G, bold = FALSE)$strip) +
    scale_size_continuous(range = c(5, 17)) +
    scale_shape_manual(name = "P-value\n<0.05", values = c(Significant = 21, "Not significant" = 21),
                       breaks = "Significant", labels = "") +
    guides(shape = guide_legend(override.aes = list(stroke = 6, size = 10, fill = "white", color = "black"), order = 2),
           size = guide_legend(order = 3), fill = guide_colorbar(order = 1)) +
    labs(x = "Timepoint", y = "Metadata Variable", color = "Effect Size", size = "Magnitude") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 90, vjust = 0.5, size = 50, color = "black"),
          strip.text = element_text(face = "bold", size = 60), axis.text.y = element_text(size = 50, color = "black"),
          legend.text = element_text(size = 50), legend.title = element_text(size = 50, hjust = 0.5),
          axis.title = element_blank(), legend.key.size = unit(4, "cm"), panel.spacing.x = unit(1, "cm"),
          legend.position = "bottom", legend.spacing.x = unit(3, "cm"), legend.title.position = "top",
          legend.direction = "horizontal", plot.margin = margin(0, 1, 0, 0))

  dendrogram <- function(hc, flip) {
    s <- ggdendro::dendro_data(stats::as.dendrogram(hc), type = "rectangle")$segments
    g <- ggplot() + geom_segment(data = s, aes(x = x, y = y, xend = xend, yend = yend), linewidth = 2) + theme_void()
    if (flip) g + coord_flip() else g
  }
  design <- c(patchwork::area(t = 1, l = 1, b = 1, r = 1), patchwork::area(t = 1, l = 2, b = 1, r = 2),
              patchwork::area(t = 2, l = 1, b = 2, r = 1), patchwork::area(t = 2, l = 2, b = 2, r = 2))
  final <- dendrogram(subset_clust, FALSE) + (ggplot() + theme_void()) + p + patchwork::free(dendrogram(meta_clust, TRUE)) +
    patchwork::plot_layout(design = design, widths = c(7, 0.5), heights = c(0.5, 7))
  ggsave(file, final, bg = "transparent", width = 33.5, height = 26, limitsize = FALSE, compression = "lzw")
}

############################################################
# 5. STEP
############################################################

step_itj <- function() {
  step_banner("immune trajectory groups (ITJ)")
  tabs <- load_obj("freq_tables")
  fig <- mk(DIR$fig, "itj")

  # imputation and kml clustering of every subcluster, or the saved clusterings of an earlier run
  if (is.null(ITJ_TRAJECTORIES_FILE)) {
    imputed <- imputed_trajectories(tabs$freq, ITJ_FEATURES)
    slds <- lapply(imputed, kml_feature)
  } else {
    slds <- lapply(readRDS(ITJ_TRAJECTORIES_FILE), `[[`, "cld")
    imputed <- lapply(slds, function(cld) stats::setNames(as.data.frame(cld@traj, row.names = cld@idAll), c("t1", "t2", "t3")))
  }
  save_obj(list(imputed = imputed, kml = slds), "itj_trajectories")
  tp <- trajectory_probabilities(slds)
  proba <- tp$proba
  patients <- rownames(proba)
  plot_kml_overview(imputed, tp$partitions, file.path(fig, "ed8_kml_trajectories.tiff"))

  # PCA, kNN graph, Leiden clustering (ITJ-1 to ITJ-3 are numbered by their position in the figures) and UMAP
  cl <- cluster_infants(proba)
  stopifnot(length(unique(cl$membership)) == 3)
  membership <- ITJ_RENUMBER[cl$membership]
  set.seed(42)
  embedding <- uwot::umap(cl$pcs, n_neighbors = ITJ_KNN)
  save_px(plot_elbow(cl$pca), file.path(fig, "ed9a_pca_elbow.tiff"), 2700, 1200)
  plot_knn_graph(cl$knn, membership, file.path(fig, "ed9b_knn_graph.tiff"))
  plot_itj_umap(embedding, membership, file.path(fig, "fig5b_umap.tiff"))
  assignment <- data.frame(patient = patients, ITJ = paste0("ITJ-", membership))
  write_tbl(assignment, "itj_assignment")
  save_obj(list(assignment = assignment, proba = proba, pca = cl$pca, pcs = cl$pcs, umap = embedding), "itj")

  # profiles that differ between the ITJs
  aggregated <- as.data.frame(t(stats::aggregate(proba, by = list(cluster = membership), FUN = mean)))
  colnames(aggregated) <- aggregated[1, ]
  aggregated <- aggregated[-1, ]
  eff <- itj_effect_sizes(proba, membership)
  write_tbl(eff, "itj_profile_effect_sizes")
  plot_effect_sizes(utils::tail(eff, ITJ_N_PROFILES), file.path(fig, "ed9f_effect_sizes.tiff"))
  plot_profile_heatmap(aggregated, as.character(utils::tail(eff$trait, ITJ_N_PROFILES)),
                       file.path(fig, "ed9e_profile_heatmap.tiff"))
  plot_top_trajectories(trajectory_data(imputed, membership, patients), eff,
                        file.path(fig, "fig5c_top_trajectories.tiff"))

  # associations of the ITJs with clinical and environmental variables (Fig. 5d-f)
  meta <- patient_metadata(patients)
  types <- load_metadata()
  feature_mat <- data.frame(ITJ1 = as.integer(membership == 1), ITJ2 = as.integer(membership == 2),
                            ITJ3 = as.integer(membership == 3))
  assoc <- metadeconfoundR::MetaDeconfound(featureMat = feature_mat, metaMat = meta, robustCutoff = 1,
                                           typeCategorical = make.names(types$categorical),
                                           typeContinuous = make.names(types$continuous),
                                           collectMods = TRUE, logistic = TRUE, returnLong = TRUE, logLevel = "ERROR",
                                           doConfs = -1)
  std <- assoc$stdOutput
  write_tbl(std, "itj_metadeconfound")

  plain <- stats::setNames(as.character(types$rename$new_name), make.names(types$rename$old_name))
  circos_names <- plain
  hit <- circos_names %in% names(CIRCOS_LINEBREAKS)
  circos_names[hit] <- unname(CIRCOS_LINEBREAKS[circos_names[hit]])
  circ <- rename_metadeconfound(std, circos_names)
  circ$feature <- factor(sub("^ITJ(\\d)$", "ITJ-\\1", as.character(circ$feature)), levels = paste0("ITJ-", 1:3))
  plots <- circle_graph(circ, linewidth = 3, size_text = 18, size_nodepoint = 60, stroke_sig = 10, backbone = ITJ_COLORS)
  for (i in seq_along(plots))
    if (inherits(plots[[i]], "ggplot"))
      ggsave(file.path(fig, paste0("fig5", c("d", "e", "f")[i], "_circos_ITJ", i, ".tiff")), plots[[i]],
             bg = "transparent", width = 35, height = 36, compression = "lzw")

  # effect sizes of the most informative subclusters at every timepoint (Fig. 5g)
  per_tp <- lapply(seq_along(ITJ_TIMEPOINTS), function(k) {
    fm <- data.frame(do.call(cbind, lapply(imputed, function(w) w[[k]])), row.names = seq_along(patients))
    out <- metadeconfoundR::MetaDeconfound(featureMat = fm, metaMat = meta, logistic = FALSE, returnLong = TRUE,
                                           robustCutoff = 5)
    out$timepoint <- ITJ_TIMEPOINTS[k]
    out
  })
  dots <- do.call(rbind, per_tp)
  dots <- dots[dots$metaVariable %in% std$metaVariable[std$status != "NS"] & dots$feature %in% ITJ_DOT_FEATURES, ]
  dots <- rename_metadeconfound(dots, plain)
  dots$metaVariable <- sub("^Influenza vaccine maternal$", "Influenza vacc.\nmaternal", dots$metaVariable)
  dots <- na.omit(dots)
  dots$signif <- ifelse(dots$Ps < 0.05, 6, 0)
  dots$significance <- ifelse(dots$Ps < 0.05, "Significant", "Not significant")
  write_tbl(dots, "itj_subset_effect_sizes_by_timepoint")
  plot_dotplot(dots, file.path(fig, "fig5g_subset_effect_sizes.tiff"))
}
