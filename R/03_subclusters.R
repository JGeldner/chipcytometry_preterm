############################################################
# 03_subclusters.R - sourced by run_pipeline.R
# Subclusters of the T, B, NK, myeloid and stem cell compartments and transfer of the labels to all cells.
############################################################

COMPARTMENTS <- c("T cells", "B cells", "NK cells", "Myeloid cells")

# Cells of a subset of a compartment are re-clustered and part of them receive a new label.
# split: data.frame(compartment, from = "grouped" / "initial", cluster, resolution, member, label)
apply_splits <- function(d, grouped, initial, splits) {
  for (i in seq_len(nrow(splits))) {
    s <- splits[i, ]
    ids <- if (s$from == "grouped") grouped else initial
    if (!any(ids == s$cluster))
      stop("SUBCLUSTER_SPLITS: cluster ", s$cluster, " of the '", s$from, "' clustering of ", s$compartment, " does not exist.")
    sub <- d[ids == s$cluster, ]
    members <- igraph::membership(leiden_cpm(snn_graph(sub), s$resolution))
    if (!any(members == s$member))
      stop("SUBCLUSTER_SPLITS: the re-clustering of cluster ", s$cluster, " of ", s$compartment, " has no cluster ", s$member, ".")
    d$subcluster[cell_key(d) %in% cell_key(sub[members == s$member, ])] <- s$label
  }
  d
}

# merges: list of list(from = c(...), to = "...")
merge_labels <- function(labels, merges) {
  for (m in merges) labels[labels %in% m$from] <- m$to
  labels
}

subcluster_compartment <- function(cells, type) {
  all_x <- cells[cells$cluster == type, ]
  x_equal <- equal_sample(all_x, "timepoint_raw")
  snn <- snn_graph(x_equal)
  initial <- igraph::membership(leiden_cpm(snn, COMPARTMENT_RESOLUTION[[type]]))
  grouped <- group_small_clusters(initial, snn, min_cell = COMPARTMENT_MIN_CLUSTER)
  x_equal$subcluster <- as.character(grouped)

  splits <- SUBCLUSTER_SPLITS[SUBCLUSTER_SPLITS$compartment == type, , drop = FALSE]
  if (nrow(splits)) x_equal <- apply_splits(x_equal, grouped, initial, splits)
  for (a in SUBCLUSTER_ADD[SUBCLUSTER_ADD$compartment == type, "cluster"]) {
    if (!any(initial == a)) stop("SUBCLUSTER_ADD: cluster ", a, " of the 'initial' clustering of ", type, " does not exist.")
    x_equal$subcluster[initial == a] <- SUBCLUSTER_ADD$label[SUBCLUSTER_ADD$compartment == type & SUBCLUSTER_ADD$cluster == a]
  }
  x_equal$subcluster <- merge_labels(x_equal$subcluster, SUBCLUSTER_MERGES[[type]])

  set.seed(SEED)
  umap <- uwot::umap(x_equal[seq_len(N_MARKERS)], ret_model = TRUE)
  list(cells = x_equal, umap = umap)
}

subcluster_stem <- function(cells) {
  all_stem <- cells[cells$cluster == "Stem cells", ]
  snn <- snn_graph(all_stem)
  members <- factor(igraph::membership(leiden_cpm(snn, STEM_RESOLUTION)))
  all_stem$subcluster <- as.character(group_small_clusters(members, snn, min_cell = STEM_MIN_CLUSTER))
  set.seed(SEED)
  list(cells = all_stem, umap = uwot::umap(all_stem[seq_len(N_MARKERS)], ret_model = TRUE))
}

step_subclusters <- function() {
  step_banner("subclusters")
  cells <- load_obj("cells_main")
  info <- load_obj("chip_info")
  cells <- cbind(cells, info[match(cells$chip, info$chip), c("timepoint_raw", "timepoint", "group")])
  cells$cluster <- as.character(cells$cluster)
  chip_order <- match(cells$chip, info$chip)
  cells <- cells[order(match(cells$group, c("ipop", "primal", "AB", "CB")), chip_order), ]   # order of the sampling
  rownames(cells) <- NULL

  comp <- lapply(stats::setNames(COMPARTMENTS, COMPARTMENTS), function(t) subcluster_compartment(cells, t))
  stem <- subcluster_stem(cells)

  # all other cells receive the label of their nearest neighbours (k = 10) in the equally sampled compartment
  labelled <- do.call(rbind, c(lapply(comp, `[[`, "cells"), list(stem$cells)))
  cells$subcluster <- NA_character_
  cells$subcluster[match(cell_key(labelled), cell_key(cells))] <- labelled$subcluster
  for (chip in unique(cells$chip)) {
    idx <- which(cells$chip == chip & is.na(cells$subcluster))
    for (t in COMPARTMENTS) {
      j <- idx[cells$cluster[idx] == t]
      if (length(j))
        cells$subcluster[j] <- knn_transfer(comp[[t]]$cells, cells[j, ], comp[[t]]$cells$subcluster)
    }
  }
  stopifnot(!anyNA(cells$subcluster))
  cells$subcluster <- paste(cells$cluster, cells$subcluster, sep = "_")

  save_obj(lapply(comp, `[[`, "cells"), "compartments_equal")
  save_obj(lapply(comp, `[[`, "umap"), "compartments_umap")
  save_obj(stem, "stem")
  save_obj(cells, "cells_subclustered")
}
