############################################################
# 02_main_celltypes.R - sourced by run_pipeline.R
# Chip information, subsampling, annotation of the main cell types (T, B, NK, myeloid, stem cells).
############################################################

# Timepoint and group of every chip. Preterm chips are taken from the clinical metadata, controls from the chip name.
# timepoint_raw: TP1, TP2, TP3, CB, AB (used for equal sampling); timepoint distinguishes TP1c (cord blood) and TP1p.
build_chip_info <- function(chips) {
  meta <- load_metadata()$chips
  m <- match(chips, meta$chip_id)
  is_cb <- grepl("_CB$", chips); is_ab <- grepl("_AB$", chips)
  info <- data.frame(chip = chips, stringsAsFactors = FALSE)
  info$timepoint_raw <- ifelse(is_cb, "CB", ifelse(is_ab, "AB", paste0("TP", meta$timepoint_cat[m])))
  info$ga_days <- meta[[LOCKDOWN_COLS[["ga"]]]][m]
  info$cord_blood_at_tp1 <- meta$blood_type_d0[m] %in% 0
  info$timepoint <- info$timepoint_raw
  info$timepoint[info$timepoint %in% "TP1" & info$cord_blood_at_tp1] <- "TP1c"
  info$timepoint[info$timepoint %in% "TP1"] <- "TP1p"
  info$group <- ifelse(is_cb, "CB", ifelse(is_ab, "AB", ifelse(info$ga_days < IPOP_MAX_GA_DAYS, "ipop", "primal")))
  stopifnot(info$timepoint %in% c(TP_LEVELS, "CB", "AB"), !anyNA(info$group))
  info
}

step_main_types <- function() {
  step_banner("main cell types")
  chips <- load_obj("chips_scaled")
  meta_ids <- load_metadata()$chips$chip_id

  # The two chips that are listed twice in the metadata (M835045_1/_2, M835057_1/_2) were measured once. The data object
  # may carry them without the suffix; they are renamed to the measured entry (_2) used in DUPLICATED_CHIPS.
  alias <- stats::setNames(unname(DUPLICATED_CHIPS), sub("_[12]$", "", unname(DUPLICATED_CHIPS)))
  hit <- names(chips) %in% names(alias) & !names(chips) %in% meta_ids
  if (any(hit)) {
    message("Chips renamed to the metadata ids: ",
            paste(names(chips)[hit], "->", alias[names(chips)[hit]], collapse = ", "))
    names(chips)[hit] <- unname(alias[names(chips)[hit]])
  }

  keep <- grepl("_CB$|_AB$", names(chips)) | names(chips) %in% meta_ids
  if (any(!keep))
    message(sum(!keep), " chips are not in the clinical metadata and are excluded: ",
            paste(names(chips)[!keep], collapse = ", "))
  chips <- chips[keep]
  missing_chips <- setdiff(meta_ids, c(names(chips), names(DUPLICATED_CHIPS)))
  if (length(missing_chips))
    message(length(missing_chips), " chips of the clinical metadata are not in the data: ",
            paste(missing_chips, collapse = ", "))
  info <- build_chip_info(names(chips))
  save_obj(info, "chip_info")

  # preterm chips: at most MAX_CELLS_PER_CHIP cells; controls: all cells
  for (n in names(chips)) {
    d <- chips[[n]]
    if (!grepl("_CB$|_AB$", n) && nrow(d) > MAX_CELLS_PER_CHIP) {
      set.seed(SEED)
      d <- dplyr::sample_n(d, MAX_CELLS_PER_CHIP)
    }
    d$chip <- n
    chips[[n]] <- d
  }

  # annotation set: the same number of cells from every chip
  data <- do.call(rbind, lapply(chips, function(d) { set.seed(SEED); dplyr::sample_n(d, ANNOTATION_CELLS_PER_CHIP) }))
  rownames(data) <- NULL

  set.seed(SEED)
  umap <- uwot::umap(data[seq_len(N_MARKERS)], ret_model = TRUE, min_dist = 0, spread = 1.5)

  snn <- snn_graph(data, k = MAIN_SNN_K)
  members <- factor(igraph::membership(leiden_cpm(snn, MAIN_RESOLUTION)))
  members <- factor(as.numeric(group_small_clusters(members, snn, min_cell = MAIN_MIN_CLUSTER)))
  data$cluster <- as.character(members)

  # the cluster numbers of MAIN_CLUSTER_MAP belong to the clustering of the manuscript (see the note at MAIN_CLUSTER_MAP)
  if (!setequal(levels(members), as.character(unlist(MAIN_CLUSTER_MAP))))
    stop("The clusters of the annotation cells (", paste(levels(members), collapse = ", "),
         ") are not the clusters assigned in MAIN_CLUSTER_MAP (", paste(sort(unlist(MAIN_CLUSTER_MAP)), collapse = ", "), ").")

  for (type in names(MAIN_CLUSTER_MAP)) data$cluster[data$cluster %in% MAIN_CLUSTER_MAP[[type]]] <- type
  stopifnot(all(data$cluster %in% MAIN_TYPES))

  # plasma cells are found among the stem cells and are counted as B cells
  stem <- data[data$cluster == "Stem cells", ]
  stem_members <- igraph::membership(leiden_cpm(snn_graph(stem), PLASMA_RESOLUTION))
  plasma <- stem[stem_members == PLASMA_CLUSTER, ]
  data$cluster[cell_key(data) %in% cell_key(plasma)] <- "B cells"

  # remaining cells of every chip receive the label of their nearest annotated cells
  data$cluster <- factor(data$cluster, levels = MAIN_TYPES)
  cells <- lapply(chips, function(d) {
    done <- data[data$chip == d$chip[1], ]
    rest <- d[!d$ID %in% done$ID, ]
    rest$cluster <- factor(knn_transfer(data, rest, data$cluster), levels = MAIN_TYPES)
    rbind(done, rest)
  })
  cells <- do.call(rbind, cells)
  rownames(cells) <- NULL
  save_obj(data, "main_annotation_cells")
  save_obj(umap, "main_annotation_umap")
  save_obj(cells, "cells_main")
  write_tbl(as.data.frame(table(cells$cluster, dnn = "main cell type")), "main_cell_type_counts")
}
