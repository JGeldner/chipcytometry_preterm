############################################################
# 06_composition.R - sourced by run_pipeline.R
# Stacked bar plots (Fig. 2, 3) and UMAP density plots (Fig. 2, 3) of the main cell types and subclusters.
############################################################

stacked_bar <- function(groups, timepoints, order, colors, ylab, title, file, denominators = NULL,
                        subscript = FALSE, width = 1000, height = 1000) {
  d <- data.frame(group = groups, timepoint = timepoints)
  d <- stats::na.omit(d)
  tab <- as.data.frame(dplyr::count(d, group, timepoint, name = "freq"))
  total <- if (is.null(denominators)) table(d$timepoint) else denominators
  tab$freq <- tab$freq / total[as.character(tab$timepoint)] * 100
  short <- c(Preterm = "P", Term = "T", Adult = "A")
  tab$timepoint <- ifelse(tab$timepoint %in% names(short), short[as.character(tab$timepoint)], as.character(tab$timepoint))
  p <- ggplot(tab, aes(fill = group, y = freq, x = factor(timepoint, levels = order))) +
    geom_bar(position = "stack", stat = "identity") +
    scale_fill_manual("Celltype", values = colors) +
    labs(title = title) + ylab(ylab) +
    theme_classic() +
    theme(legend.text = element_text(size = 60), legend.title = element_blank(),
          axis.title = element_text(size = 60), axis.text = element_text(size = 60),
          plot.title = element_text(size = 70), axis.title.x = element_blank(), aspect.ratio = 1.5)
  if (subscript) p <- p + scale_x_discrete(labels = tp_labels_expr(order))
  save_px(p, file, width, height)
}

# one set of bar plots: % of the main cell type (b) and % of all mononuclear cells
composition_plots <- function(cells, fig) {
  tp_levels <- TP_LEVELS
  pta <- c(CB = "Term", TP1c = "Preterm", AB = "Adult")
  n_all <- table(cells$timepoint)
  is_tp <- cells$timepoint %in% tp_levels
  is_pta <- cells$timepoint %in% names(pta)
  pta_tp <- unname(pta[as.character(cells$timepoint)])

  # main cell types (Fig. 2 and 3)
  stacked_bar(cells$cluster[is_pta], pta_tp[is_pta], c("P", "T", "A"), unname(MAIN_COLORS), "% of MNC",
              "Main cell types", file.path(fig, "Fig2_maincells_PTA_stackedplot.tiff"))
  stacked_bar(cells$cluster[is_tp], cells$timepoint[is_tp], tp_levels, unname(MAIN_COLORS), "% of MNC",
              "Main cell types", file.path(fig, "Fig3_maincells_TP1cTP1TP2TP3_stackedplot.tiff"), subscript = TRUE)

  # subclusters of every compartment
  for (m in c("TC", "BC", "NKC", "MC", "SC")) {
    nm <- c(TC = "T cells", BC = "B cells", NKC = "NK cells", MC = "Myeloid cells", SC = "Stem cells")[[m]]
    short <- c(TC = "Tcells", BC = "Bcells", NKC = "NKcells", MC = "myeloidcells", SC = "stemcells")[[m]]
    d <- cells[cells$cluster == m, ]
    d$subcluster <- factor(d$subcluster, levels = order_labels(d$subcluster))
    tp <- d$timepoint %in% tp_levels; pt <- d$timepoint %in% names(pta)
    ylab <- paste("% of", nm)
    panel <- c(TC = "a", BC = "b", MC = "c", NKC = "d", SC = "e")[[m]]
    stacked_bar(d$subcluster[tp], d$timepoint[tp], tp_levels, CLUSTER_COLORS, ylab, nm,
                file.path(fig, paste0("ED5", panel, "_", short, "_stackedplot_TP1c.tiff")), subscript = TRUE)
    stacked_bar(d$subcluster[tp], d$timepoint[tp], tp_levels, CLUSTER_COLORS, "% of MNC", nm,
                file.path(fig, paste0("Fig3_", short, "_stackedplot_TP1c.tiff")),
                denominators = n_all[tp_levels], subscript = TRUE)
    stacked_bar(d$subcluster[pt], unname(pta[as.character(d$timepoint[pt])]), c("P", "T", "A"), CLUSTER_COLORS, ylab, nm,
                file.path(fig, paste0("ED2", panel, "_", short, "_stackedplot.tiff")))
    stacked_bar(d$subcluster[pt], unname(pta[as.character(d$timepoint[pt])]), c("P", "T", "A"), CLUSTER_COLORS, "% of MNC", nm,
                file.path(fig, paste0("Fig2_", short, "_stackedplot.tiff")),
                denominators = c(Term = n_all[["CB"]], Preterm = n_all[["TP1c"]], Adult = n_all[["AB"]]))
  }
}

# density of the cells in the UMAP, per timepoint (Fig. 2: P, T, A; Fig. 3: TP1c, TP1p, TP2, TP3)
DENSITY_LABELS <- c(CB = "T", TP1c = "TP1[C]", TP1p = "TP1[P]", TP2 = "TP2", TP3 = "TP3", AB = "A")

density_plots <- function(embedding, timepoint, name, fig) {
  umap <- as.data.frame(embedding)
  umap$timepoint <- factor(unname(DENSITY_LABELS[as.character(timepoint)]), levels = unname(DENSITY_LABELS))
  umap <- umap %>% dplyr::group_by(timepoint) %>% dplyr::mutate(density = get_density_scaled(V1, V2, n = 1000)) %>%
    dplyr::ungroup()
  scale_fun <- function(x) sprintf("%.1f", x)

  draw <- function(data, labels, file, width, parsed) {
    data$timepoint <- factor(as.character(data$timepoint), levels = labels)
    set.seed(SEED)
    data <- data %>% dplyr::group_by(timepoint) %>% dplyr::slice_sample(n = min(table(data$timepoint)))
    p <- ggplot(data, aes(x = V1, y = V2, color = density)) +
      geom_point(size = 0.2) +
      theme_classic() +
      labs(color = "Density") +
      scale_color_viridis_c() +
      facet_wrap(~timepoint, labeller = if (parsed) label_parsed else label_value, nrow = 1) +
      xlab("UMAP1") + ylab("UMAP2") +
      scale_y_continuous(labels = scale_fun) +
      theme(strip.text = element_text(size = 30), legend.text = element_text(size = 20),
            legend.title = element_text(size = 20, vjust = 2), axis.text = element_text(size = 23),
            strip.background = element_blank(), axis.title = element_text(size = 25))
    ggsave(file, p, width = width, height = 14, units = "cm", dpi = 216, compression = "lzw")
  }
  draw(umap[umap$timepoint %in% c("TP1[C]", "TP1[P]", "TP2", "TP3"), ], c("TP1[C]", "TP1[P]", "TP2", "TP3"),
       file.path(fig, paste0("Fig3_", name, "_density.tiff")), 36, TRUE)
  pta <- umap[umap$timepoint %in% c("TP1[C]", "T", "A"), ]
  pta$timepoint <- as.character(pta$timepoint)
  pta$timepoint[pta$timepoint == "TP1[C]"] <- "P"
  draw(pta, c("P", "T", "A"), file.path(fig, paste0("Fig2_", name, "_density.tiff")), 32, FALSE)
}

step_composition <- function() {
  step_banner("composition and density plots")
  cells <- load_obj("cells_final")
  fig <- mk(DIR$fig, "composition")
  composition_plots(cells, fig)

  info <- load_obj("chip_info")
  main <- load_obj("main_annotation_cells")
  main_umap <- load_obj("main_annotation_umap")
  density_plots(main_umap$embedding, info$timepoint[match(main$chip, info$chip)], "MCT", fig)
  fin <- load_obj("cells_compartments_final")
  umaps <- load_obj("compartments_umap")
  for (type in names(fin$compartments))
    density_plots(umaps[[type]]$embedding, fin$compartments[[type]]$timepoint,
                  c("T cells" = "tcells", "B cells" = "bcells", "NK cells" = "nkcells", "Myeloid cells" = "myeloidcells")[[type]], fig)
  density_plots(load_obj("stem")$umap$embedding, fin$stem$timepoint, "stemcells", fig)
}
