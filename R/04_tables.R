############################################################
# 04_tables.R - sourced by run_pipeline.R
# Final subcluster labels and the frequency tables used in all later steps.
############################################################

MAIN_LEVELS <- c("TC", "BC", "ILC2", "MC", "NKC", "SC", "MN")

main_type_of <- function(label) {
  prefix <- sub("[0-9]+$", "", label)
  unname(ifelse(label %in% c("ILC2", "MN"), label,
                c(T = "TC", B = "BC", NK = "NKC", M = "MC", ST = "SC")[prefix]))
}

# Final names of subclusters. The names of the clustering ("<main cell type>_<number>", e.g. "T cells_18") are translated with
# SUBCLUSTER_LABELS to the numbering of the clustering ("T10"); FINAL_LABELS merges and renumbers these (T10 -> T9, ...).
final_labels <- function(old) {
  lab <- resolve_input(SUBCLUSTER_LABELS, "SUBCLUSTER_LABELS")
  key <- trimws(as.character(lab[[LABEL_COLS[["old"]]]]))
  clustering <- trimws(as.character(lab[[LABEL_COLS[["new"]]]]))
  type <- sub("_[^_]*$", "", old)
  stopifnot(type %in% names(OLD_NAME_PREFIX))
  name <- paste(OLD_NAME_PREFIX[type], sub("^.*_", "", old))
  step1 <- clustering[match(name, key)]
  step2 <- ifelse(step1 %in% names(FINAL_LABELS), FINAL_LABELS[step1], step1)
  unmatched <- unique(old[is.na(step2)])
  if (length(unmatched)) stop("No label for the subclusters: ", paste(unmatched, collapse = ", "))
  unname(step2)
}

apply_final_labels <- function(cells) {
  cells$subcluster <- final_labels(cells$subcluster)
  cells$cluster <- factor(main_type_of(cells$subcluster), levels = MAIN_LEVELS)
  stopifnot(!anyNA(cells$cluster), all(cells$subcluster %in% c(SUBCLUSTER_ORDER, "MN")))
  cells
}

# Two chips are listed twice in the metadata (M835045_1/_2, M835057_1/_2) but were measured once; the frequencies of the
# measured chip are used for both.
expand_duplicated_chips <- function(tab) {
  for (new in names(DUPLICATED_CHIPS)) {
    i <- which(tab$chip == DUPLICATED_CHIPS[[new]])
    if (length(i) != 1)
      stop("Chip ", DUPLICATED_CHIPS[[new]], " must occur exactly once in the frequency table (found ", length(i), ").")
    d <- tab[i, , drop = FALSE]
    d$chip <- new
    tab <- rbind(tab[seq_len(i - 1), , drop = FALSE], d, tab[i:nrow(tab), , drop = FALSE])   # the _1 row precedes the _2 row
  }
  rownames(tab) <- NULL
  tab
}

step_tables <- function() {
  step_banner("frequency tables")
  cells <- apply_final_labels(load_obj("cells_subclustered"))
  info <- load_obj("chip_info")
  cells$timepoint <- factor(cells$timepoint, levels = c(TP_LEVELS, "CB", "AB"))
  save_obj(cells, "cells_final")

  # equally sampled compartments and stem cells with the final labels (UMAPs and heatmaps of Fig. 1 / Extended Data Fig. 1)
  relabel <- function(d, type) {
    d$subcluster <- final_labels(paste(type, d$subcluster, sep = "_"))
    d
  }
  comp <- load_obj("compartments_equal")
  comp <- Map(relabel, comp, names(comp))
  stem <- load_obj("stem")
  stem$cells <- relabel(stem$cells, "Stem cells")
  save_obj(list(compartments = comp, stem = stem$cells), "cells_compartments_final")

  chips <- info$chip
  add_meta <- function(tab) {
    tab$timepoint <- as.character(info$timepoint[match(tab$chip, info$chip)])
    tab$group <- info$group[match(tab$chip, info$chip)]
    tab
  }

  # subclusters as percent of all mononuclear cells / counts
  freq <- add_meta(chip_table(cells, "subcluster", "percent", levels = SUBCLUSTER_ORDER, chips = chips))
  freq_count <- add_meta(chip_table(cells, "subcluster", "count", levels = SUBCLUSTER_ORDER, chips = chips))
  # main cell types
  freq_main <- add_meta(chip_table(cells, "cluster", "percent", levels = MAIN_LEVELS, chips = chips))
  # subclusters as percent of their main cell type (ILC2 and MN are not part of a compartment)
  within <- lapply(setdiff(MAIN_LEVELS, c("ILC2", "MN")), function(m) {
    d <- cells[cells$cluster == m, ]
    lv <- SUBCLUSTER_ORDER[main_type_of(SUBCLUSTER_ORDER) == m]
    chip_table(d, "subcluster", "percent", levels = lv, chips = chips)[lv]
  })
  freq_mct <- add_meta(cbind(do.call(cbind, within), chip = chips))

  freq <- expand_duplicated_chips(freq)
  freq_count <- expand_duplicated_chips(freq_count)
  freq_main <- expand_duplicated_chips(freq_main)
  freq_mct <- expand_duplicated_chips(freq_mct)

  save_obj(list(freq = freq, freq_count = freq_count, freq_main = freq_main, freq_mct = freq_mct), "freq_tables")
  write_tbl(freq, "freq_subclusters_of_mnc")
  write_tbl(freq_count, "count_subclusters_of_mnc")
  write_tbl(freq_main, "freq_main_cell_types_of_mnc")
  write_tbl(freq_mct, "freq_subclusters_of_main_cell_type")
}
