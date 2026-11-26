############################################################
# 15_itj_robustness.R - sourced by run_pipeline.R
# Stability of the ITJs: bootstrap consensus of the Leiden clustering (Extended Data Fig. 9c) and clustering after
# adjustment for late-onset sepsis (LONS) (Extended Data Fig. 9d).
############################################################

############################################################
# 1. BOOTSTRAP CONSENSUS
############################################################

# Leiden clustering of random subsamples of the infants (original PCs, new kNN graph). For every pair of infants, the proportion
# of the subsamples containing both in which both are in the same cluster.
bootstrap_consensus <- function(pcs) {
  n <- nrow(pcs)
  n_sample <- floor(n * ITJ_BOOT_FRACTION)
  set.seed(42)
  seeds <- sample.int(.Machine$integer.max, ITJ_BOOTSTRAPS)
  if (N_WORKERS > 1) future::plan(future::multisession, workers = N_WORKERS) else future::plan(future::sequential)
  on.exit(future::plan(future::sequential))
  runs <- future.apply::future_lapply(seq_len(ITJ_BOOTSTRAPS), function(i) {
    set.seed(seeds[i])
    idx <- sample(n, n_sample, replace = FALSE)
    knn <- bluster::makeKNNGraph(pcs[idx, , drop = FALSE], k = ITJ_KNN)
    clusters <- igraph::cluster_leiden(knn, n_iterations = 10000, resolution_parameter = ITJ_RESOLUTION,
                                       objective_function = "CPM")$membership
    list(idx = idx, clusters = clusters)
  }, future.seed = TRUE)
  together <- sampled <- matrix(0, n, n, dimnames = list(rownames(pcs), rownames(pcs)))
  for (r in runs) {
    together[r$idx, r$idx] <- together[r$idx, r$idx] + outer(r$clusters, r$clusters, "==")
    sampled[r$idx, r$idx] <- sampled[r$idx, r$idx] + 1
  }
  consensus <- together / pmax(sampled, 1)
  diag(consensus) <- 1
  consensus
}

# mean consensus of the pairs of infants within every ITJ (self-pairs excluded)
consensus_by_itj <- function(consensus, membership) {
  data.frame(ITJ = paste0("ITJ-", 1:3), n_infants = as.integer(table(factor(membership, levels = 1:3))),
             mean_consensus = vapply(1:3, function(g) {
               m <- consensus[membership == g, membership == g, drop = FALSE]
               mean(m[lower.tri(m)])
             }, numeric(1)))
}

# Extended Data Fig. 9c: infants are split by ITJ and clustered within each ITJ
plot_consensus <- function(consensus, membership, file) {
  clusters <- factor(membership, levels = 1:3)
  colors <- stats::setNames(ITJ_COLORS, 1:3)
  block <- function(...) ComplexHeatmap::anno_block(gp = grid::gpar(fill = colors), labels = paste0("ITJ-", 1:3),
                                                    labels_gp = grid::gpar(fontsize = 40, fontface = "bold"))
  h <- ComplexHeatmap::Heatmap(
    unname(consensus), name = "Consensus",
    col = circlize::colorRamp2(c(0, 0.5, 1), c("#2166AC", "white", "#B2182B")),
    top_annotation = ComplexHeatmap::HeatmapAnnotation(Cluster = block(), height = grid::unit(20, "mm")),
    left_annotation = ComplexHeatmap::rowAnnotation(Cluster = block(), width = grid::unit(20, "mm")),
    row_split = clusters, column_split = clusters,
    show_row_names = FALSE, show_column_names = FALSE, column_title = NULL, row_title = NULL,
    rect_gp = grid::gpar(col = NA),
    cluster_rows = TRUE, cluster_columns = TRUE, cluster_row_slices = FALSE, cluster_column_slices = FALSE,
    row_dend_width = grid::unit(2, "cm"), row_dend_gp = grid::gpar(lwd = 3),
    column_dend_height = grid::unit(3, "cm"), column_dend_gp = grid::gpar(lwd = 2),
    use_raster = TRUE, show_parent_dend_line = FALSE,
    heatmap_legend_param = list(title = "Consensus\nIndex\n", title_gp = grid::gpar(fontsize = 35, fontface = "bold"),
                                labels_gp = grid::gpar(fontsize = 35), labels_padding = grid::unit(5, "mm"),
                                legend_height = grid::unit(6, "cm"), grid_width = grid::unit(2, "cm"), at = c(0, 0.5, 1)))
  ggplot2::ggsave(file, ggplotify::as.ggplot(h), width = 15, height = 20, compression = "lzw")
}

# mean consensus between and within the ITJs (the diagonal contains the pairs within an ITJ, self-pairs included)
consensus_between_itj <- function(consensus, membership) {
  groups <- paste0("ITJ-", 1:3)
  out <- vapply(1:3, function(i) vapply(1:3, function(j) mean(consensus[membership == i, membership == j, drop = FALSE]),
                                        numeric(1)), numeric(3))
  dimnames(out) <- list(groups, groups)
  data.frame(ITJ = groups, out, check.names = FALSE)
}

############################################################
# 2. CLUSTERING AFTER ADJUSTMENT FOR LONS
############################################################

# abundance at every timepoint: residuals of a linear model on LONS plus the mean
adjust_for_lons <- function(w, lons) {
  for (j in colnames(w)) w[[j]] <- stats::residuals(stats::lm(w[[j]] ~ lons)) + mean(w[[j]])
  w
}

adjusted_rand_index <- function(a, b) {
  tab <- table(a, b)
  n <- sum(tab)
  pairs <- function(x) sum(x * (x - 1) / 2)
  sum_ij <- pairs(tab); sum_a <- pairs(rowSums(tab)); sum_b <- pairs(colSums(tab))
  expected <- sum_a * sum_b / (n * (n - 1) / 2)
  max_index <- (sum_a + sum_b) / 2
  if (max_index == expected) return(1)
  (sum_ij - expected) / (max_index - expected)
}

# New clusters are assigned one by one to the original ITJ with the largest overlap; every ITJ is used once.
match_clusters <- function(ref, new) {
  tab <- table(as.character(new), as.character(ref))
  tab <- matrix(as.integer(tab), nrow = nrow(tab), dimnames = dimnames(tab))
  map <- stats::setNames(rep(NA_character_, nrow(tab)), rownames(tab))
  used <- character(0)
  for (i in seq_len(min(nrow(tab), ncol(tab)))) {
    t2 <- tab
    done <- names(map)[!is.na(map)]
    if (length(done)) t2[done, ] <- -1L
    if (length(used)) t2[, used] <- -1L
    ij <- which(t2 == max(t2), arr.ind = TRUE)[1, ]
    map[rownames(tab)[ij[1]]] <- colnames(tab)[ij[2]]
    used <- c(used, colnames(tab)[ij[2]])
  }
  map
}

compare_clusterings <- function(ref, new) {
  ids <- intersect(names(new), names(ref))
  r <- ref[ids]
  n <- new[ids]
  matched <- unname(match_clusters(r, n)[as.character(n)])
  list(ids = ids, ref = r, new = n, matched = matched, ari = adjusted_rand_index(r, n),
       concordance = mean(!is.na(matched) & matched == as.character(r)))
}

# Extended Data Fig. 9d: UMAP of the original ITJs and of the clusters after adjustment (same coordinates), circles: no LONS,
# triangles: LONS
plot_lons_umap <- function(embedding, membership, lons, cmp, file) {
  lv <- c("1", "2", "3", "other")
  base <- data.frame(id = rownames(embedding), UMAP1 = embedding[, 1], UMAP2 = embedding[, 2])
  prepare <- function(d, itj) {
    d$ITJ <- factor(itj, levels = lv)
    d$LONS <- factor(ifelse(lons[d$id] == 1, "sepsis", "no sepsis"), levels = c("no sepsis", "sepsis"))
    d <- d[!is.na(lons[d$id]), ]
    d[order(d$LONS), ]                                      # triangles on top
  }
  left <- prepare(base, as.character(membership[base$id]))
  right <- base[base$id %in% cmp$ids, ]
  adjusted <- cmp$matched[match(right$id, cmp$ids)]
  adjusted[is.na(adjusted)] <- "other"
  right <- prepare(right, adjusted)

  pad <- function(v) range(v) + c(-1, 1) * 0.04 * diff(range(v))
  xl <- pad(c(left$UMAP1, right$UMAP1)); yl <- pad(c(left$UMAP2, right$UMAP2))
  itj_present <- lv[lv %in% unique(c(as.character(left$ITJ), as.character(right$ITJ)))]
  fs <- 40
  panel <- function(d, title)
    ggplot(d, aes(UMAP1, UMAP2, colour = ITJ, shape = LONS)) +
      geom_point(size = 7.5) +
      scale_color_manual(values = c(stats::setNames(ITJ_COLORS, 1:3), other = "grey60"), limits = itj_present, name = NULL,
                         labels = function(x) ifelse(x %in% c("1", "2", "3"), paste0("ITJ-", x), x)) +
      scale_shape_manual(values = c("no sepsis" = 16, sepsis = 17), name = "LONS") +
      coord_cartesian(xlim = xl, ylim = yl, expand = FALSE) +
      labs(title = title, x = "UMAP1", y = "UMAP2") +
      theme_classic(base_size = fs) +
      theme(plot.title = element_text(hjust = 0.5, size = fs * 1.25), axis.title = element_text(size = fs),
            axis.text = element_text(size = fs * 0.85), legend.title = element_text(size = fs),
            legend.text = element_text(size = fs * 0.9), legend.key.size = grid::unit(1.1, "lines"), aspect.ratio = 1)
  p_left <- panel(left, "Original ITJ assignments")
  p_right <- panel(right, "After sepsis adjustment")
  legend <- cowplot::get_legend(p_left + guides(
    colour = guide_legend(order = 1, override.aes = list(size = 7.5, shape = 16)),
    shape = guide_legend(order = 2, override.aes = list(size = 7.5, colour = "black"))))
  caption <- sprintf("%.1f%% assignment concordance, ARI = %.3f", 100 * cmp$concordance, cmp$ari)
  final <- cowplot::plot_grid(
    cowplot::plot_grid(p_left + theme(legend.position = "none"), p_right + theme(legend.position = "none"), legend,
                       nrow = 1, rel_widths = c(1, 1, 0.4)),
    cowplot::ggdraw() + cowplot::draw_label(caption, size = fs * 1.1),
    ncol = 1, rel_heights = c(1, 0.09))
  ggsave(file, final, width = 20, height = 9, bg = "white", compression = "lzw")
}

############################################################
# 3. STEP
############################################################

step_itj_robustness <- function() {
  step_banner("robustness of the ITJs")
  itj <- load_obj("itj")
  trajectories <- load_obj("itj_trajectories")$imputed
  patients <- itj$assignment$patient
  membership <- stats::setNames(as.integer(sub("^ITJ-", "", itj$assignment$ITJ)), patients)
  fig <- mk(DIR$fig, "itj")

  # bootstrap consensus (Extended Data Fig. 9c)
  consensus <- bootstrap_consensus(itj$pcs)
  by_itj <- consensus_by_itj(consensus, membership)
  print(by_itj)
  write_tbl(by_itj, "itj_bootstrap_consensus")
  write_tbl(consensus_between_itj(consensus, membership), "itj_bootstrap_consensus_between_itj")
  plot_consensus(consensus, membership, file.path(fig, "ed9c_consensus_matrix.tiff"))

  # clustering after adjustment of all subclusters for LONS at every timepoint (Extended Data Fig. 9d); the clusterings are
  # saved and reused, delete itj_lons_adjusted.rds to compute them again
  meta <- load_metadata()$patients
  lons <- stats::setNames(meta[[ITJ_LONS_COLUMN]][match(patients, meta$MHH_PatID)], patients)
  known <- patients[!is.na(lons)]
  if (file.exists(obj_file("itj_lons_adjusted"))) {
    slds <- load_obj("itj_lons_adjusted")
  } else {
    slds <- lapply(trajectories, function(w) kml_feature(adjust_for_lons(w[known, ], lons[known])))
    save_obj(slds, "itj_lons_adjusted")
  }
  proba <- trajectory_probabilities(slds)$proba
  cmp <- compare_clusterings(membership, stats::setNames(cluster_infants(proba)$membership, rownames(proba)))
  message(sprintf("After LONS adjustment: %.1f%% of the infants keep their ITJ, ARI = %.3f", 100 * cmp$concordance, cmp$ari))

  adjusted <- ifelse(is.na(cmp$matched), "unmatched", paste0("ITJ-", cmp$matched))
  write_tbl(data.frame(n_infants = length(cmp$ids), n_lons = sum(lons[cmp$ids] == 1), n_clusters = length(unique(cmp$new)),
                       ARI = cmp$ari, concordance_percent = 100 * cmp$concordance), "itj_lons_adjustment_summary")
  write_tbl(as.data.frame(table(ITJ_original = paste0("ITJ-", cmp$ref), ITJ_adjusted = adjusted), responseName = "n_infants"),
            "itj_lons_adjustment_confusion")
  write_tbl(data.frame(patient = cmp$ids, LONS = unname(lons[cmp$ids]), ITJ_original = paste0("ITJ-", cmp$ref),
                       ITJ_adjusted = adjusted), "itj_lons_adjustment_assignments")
  embedding <- itj$umap
  rownames(embedding) <- patients
  plot_lons_umap(embedding, membership, lons, cmp, file.path(fig, "ed9d_lons_adjustment_umap.tiff"))
}
