############################################################
# 05_fig1.R - sourced by run_pipeline.R
# Fig. 1 (UMAPs of the main cell types and of the subclusters) and Extended Data Fig. 1 (marker heatmaps).
############################################################

# subclusters ordered by their number (labels without a number, e.g. ILC2 and MN, last)
order_labels <- function(x) {
  u <- unique(x)
  u[order(suppressWarnings(as.numeric(sub("^[A-Z]+", "", u))), u)]
}

umap_plot <- function(embedding, groups, colors, point_size = 0.05, ylim = NULL) {
  p <- ggplot(as.data.frame(embedding), aes(x = V1, y = V2, color = groups)) +
    geom_point(size = point_size) +
    theme_void() +
    scale_color_manual(values = colors) +
    labs(x = "UMAP1", y = "UMAP2") +
    guides(color = guide_legend(override.aes = list(size = 10))) +
    theme(aspect.ratio = 1, legend.position = "none")
  if (!is.null(ylim)) p <- p + scale_y_continuous(limits = ylim)
  p
}

marker_heatmap <- function(d, groups, colors, file, cluster_rows = TRUE) {
  m <- stats::aggregate(d[seq_len(N_MARKERS)], by = list(groups), FUN = mean)
  rownames(m) <- m$Group.1
  m <- m[-1]
  colnames(m) <- sub("^HLA_DR$", "HLA-DR", sub("^IL_17A$", "IL-17A", sub("^gd_TCR$", "\u03b3\u03b4-TCR", colnames(m))))
  annotation_row <- data.frame(`cell type` = rownames(m), row.names = rownames(m), check.names = FALSE)
  annotation_colors <- list(`cell type` = stats::setNames(colors[seq_len(nrow(m))], rownames(m)))
  pheatmap::pheatmap(m, cluster_rows = if (cluster_rows) stats::hclust(stats::dist(m)) else FALSE,
                     cluster_cols = stats::hclust(stats::dist(t(m))),
                     fontsize = 20, annotation_row = annotation_row, annotation_colors = annotation_colors,
                     annotation_legend = FALSE, annotation_names_row = FALSE, treeheight_col = 0,
                     cellwidth = 17, cellheight = (17 * N_MARKERS) / nrow(m), width = 11,
                     filename = file)
}

step_fig1 <- function() {
  step_banner("Fig. 1 and Extended Data Fig. 1")
  cells <- load_obj("cells_final")
  fin <- load_obj("cells_compartments_final")
  umaps <- load_obj("compartments_umap")
  stem_umap <- load_obj("stem")$umap
  main <- load_obj("main_annotation_cells")
  main_umap <- load_obj("main_annotation_umap")
  fig <- mk(DIR$fig, "fig1")

  # main cell types (seven classes of the final labels)
  main$cluster <- cells$cluster[match(cell_key(main), cell_key(cells))]
  p <- umap_plot(main_umap$embedding, main$cluster, unname(MAIN_COLORS))
  save_px(p, file.path(fig, "fig1_umap_maincells.tiff"), 1600, 1296)

  # subclusters of the compartments
  for (type in names(fin$compartments)) {
    d <- fin$compartments[[type]]
    lv <- order_labels(d$subcluster)
    ylim <- if (type == "Myeloid cells") c(NA, MYELOID_UMAP_YMAX) else NULL
    p <- umap_plot(umaps[[type]]$embedding, factor(d$subcluster, levels = lv), CLUSTER_COLORS, ylim = ylim)
    save_px(p, file.path(fig, paste0("fig1_umap_", gsub(" ", "", tolower(type)), ".tiff")), 1600, 1296)
    marker_heatmap(d, factor(d$subcluster, levels = lv), CLUSTER_COLORS,
                   file.path(fig, paste0("figS1_heatmap_", gsub(" ", "", tolower(type)), ".tiff")))
  }
  d <- fin$stem
  lv <- order_labels(d$subcluster)
  p <- umap_plot(stem_umap$embedding, factor(d$subcluster, levels = lv), CLUSTER_COLORS, point_size = 0.2)
  save_px(p, file.path(fig, "fig1_umap_stemcells.tiff"), 1600, 1296)
  marker_heatmap(d, factor(d$subcluster, levels = lv), CLUSTER_COLORS, file.path(fig, "figS1_heatmap_stemcells.tiff"))

  # main cell types: mean marker expression, fixed order, no row clustering
  marker_heatmap(main, main$cluster, unname(MAIN_COLORS), file.path(fig, "figS1_heatmap_maincells.tiff"),
                 cluster_rows = FALSE)
}
