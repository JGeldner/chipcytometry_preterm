############################################################
# 01_preprocessing.R - sourced by run_pipeline.R
# Chip tables (granulocytes already removed) -> quantile-scaled tables without negative cells (one table per chip).
# The tables are either taken from a saved list of samples (CHIP_OBJECT) or built from the exported chip tables.
############################################################

# column names of the exported chip tables -> marker names (applied in this order)
RENAME_PATTERNS <- c("-FITC" = "", "-PerCP-Cy5.5" = "", "-PE" = "", "CD371/" = "", ".FITC" = "",
                     ".PerCP.Cy5.5" = "", ".PE" = "", "CD371." = "", "HLA.DR" = "HLA_DR", "IL.17A" = "IL_17A",
                     "gd.TCR" = "gd_TCR", "IL.17F" = "IL_17F", "CD45RO.2" = "CD45RO", "CD45RA.2" = "CD45RA",
                     "CD11c.2" = "CD11c")
DROP_COLUMNS <- c("CellID", "Position", "XPos", "YPos", "Size", "IL_17F", "CD62L")

read_raw_chips <- function(dir, control = FALSE) {
  files <- list.files(dir, full.names = TRUE)
  part <- sub("_completed.*$", "", basename(files))
  nm <- sub("_.*$", "", part)
  if (control) {
    nm <- ifelse(grepl("CB", part), paste0(nm, "_CB"), ifelse(grepl("AB", part), paste0(nm, "_AB"), nm))
  }
  chips <- lapply(files, utils::read.delim)
  names(chips) <- nm
  chips
}

clean_raw_chip <- function(d) {
  for (p in names(RENAME_PATTERNS)) colnames(d) <- sub(p, RENAME_PATTERNS[[p]], colnames(d))
  d <- d[, !colnames(d) %in% DROP_COLUMNS, drop = FALSE]
  d <- d[rowSums(d[seq_len(N_MARKERS)]) != 0, , drop = FALSE]     # cells without any signal
  d[d < 0] <- 0
  d
}

# Cells below the mean of every marker are removed as negative cells; the remaining cells are scaled again.
filter_chip <- function(raw) {
  means <- colMeans(raw[seq_len(N_MARKERS)])
  diff_score <- rowSums(sign(sweep(as.matrix(raw[seq_len(N_MARKERS)]), 2, means)))
  clean <- raw[diff_score > -N_MARKERS, , drop = FALSE]
  list(data = quantile_scaling(clean),
       qc = data.frame(cells = nrow(raw), negative = nrow(raw) - nrow(clean), retained = nrow(clean)))
}

# Scaled tables of all samples from the saved list of samples (one list per sample; the element CHIP_ELEMENT holds the cells
# without granulocytes and negative cells, scaled, with the 30 markers first and a column ID).
read_chip_object <- function() {
  if (is.character(CHIP_OBJECT) && length(CHIP_OBJECT) == 1L && file.exists(CHIP_OBJECT) &&
      tolower(tools::file_ext(CHIP_OBJECT)) %in% c("rdata", "rda")) {
    env <- new.env()
    loaded <- load(CHIP_OBJECT, envir = env)
    name <- if (CHIP_OBJECT_NAME %in% loaded) CHIP_OBJECT_NAME else if (length(loaded) == 1L) loaded else
      stop("CHIP_OBJECT_NAME '", CHIP_OBJECT_NAME, "' is not in ", CHIP_OBJECT, " (objects: ", paste(loaded, collapse = ", "), ")")
    samples <- get(name, envir = env)
    rm(env)
  } else {
    samples <- resolve_input(CHIP_OBJECT, "CHIP_OBJECT")
  }
  chips <- lapply(samples, function(s) s[[CHIP_ELEMENT]])
  rm(samples)
  invisible(gc())
  stopifnot(!is.null(names(chips)), !anyNA(names(chips)), !anyDuplicated(names(chips)),
            all(vapply(chips, function(d) is.data.frame(d) && ncol(d) >= N_MARKERS && "ID" %in% colnames(d), logical(1))))
  lapply(chips, function(d) {
    d <- d[c(seq_len(N_MARKERS), match("ID", colnames(d)))]
    if (!identical(colnames(d)[seq_len(N_MARKERS)], MARKERS)) colnames(d)[seq_len(N_MARKERS)] <- MARKERS
    as.data.frame(d)
  })
}

step_preprocess <- function() {
  step_banner("preprocessing")
  if (!is.null(CHIP_OBJECT)) {
    scaled <- read_chip_object()
    write_tbl(data.frame(chip = names(scaled), retained = vapply(scaled, nrow, integer(1))), "preprocessing_cells_per_chip")
    save_obj(scaled, "chips_scaled")
    return(invisible())
  }
  chips <- c(read_raw_chips(RAW_PRETERM_DIR), read_raw_chips(RAW_CONTROL_DIR, control = TRUE))
  chips <- lapply(chips, clean_raw_chip)
  chips <- chips[vapply(chips, function(d) all(colSums(d[seq_len(N_MARKERS)]) > 0), logical(1))]  # chips with an empty marker
  chips <- lapply(chips, function(d) { d <- d[MARKERS]; d$ID <- seq_len(nrow(d)); d })           # ID: cell number within the chip
  res <- lapply(chips, filter_chip)
  qc <- do.call(rbind, lapply(names(res), function(n) cbind(chip = n, res[[n]]$qc)))
  write_tbl(qc, "preprocessing_cells_per_chip")
  save_obj(lapply(res, `[[`, "data"), "chips_scaled")
}
