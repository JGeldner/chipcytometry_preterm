############################################################
# 00_setup.R - sourced by run_pipeline.R
# Packages, shared helper functions, output folders and the step wrapper.
# This file is not run on its own.
############################################################

CONFIG_NAMES <- ls(pattern = "^[A-Z][A-Z0-9_]+$")   # all settings; written to config_snapshot.xlsx

############################################################
# 1. PACKAGES
############################################################

required_cran <- c("dplyr", "tidyr", "tibble", "readxl", "writexl", "ggplot2", "ggtext", "patchwork", "scales", "igraph",
                   "class", "uwot", "kml", "effsize", "rstatix", "emmeans", "glmmTMB", "lme4", "lmtest", "pROC", "MASS", "pheatmap",
                   "viridis", "ggnewscale", "ggh4x", "ggraph", "ggdendro", "ggplotify", "ggprism", "cowplot",
                   "metadeconfoundR", "mice", "randomForest", "future", "future.apply", "circlize")
required_bioc <- c("bluster", "ComplexHeatmap")

if (INSTALL_MISSING_PACKAGES) {
  for (pkg in required_cran)
    if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg, repos = "https://cloud.r-project.org")
  for (pkg in required_bioc)
    if (!requireNamespace(pkg, quietly = TRUE)) {
      if (!requireNamespace("BiocManager", quietly = TRUE)) install.packages("BiocManager", repos = "https://cloud.r-project.org")
      BiocManager::install(pkg, update = FALSE, ask = FALSE)
    }
}
missing_pkgs <- c(required_cran, required_bioc)[!vapply(c(required_cran, required_bioc), requireNamespace, logical(1),
                                                        quietly = TRUE)]
if (length(missing_pkgs)) stop("Missing packages: ", paste(missing_pkgs, collapse = ", "))

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(tibble); library(ggplot2)
})
select <- dplyr::select; rename <- dplyr::rename; filter <- dplyr::filter
slice  <- dplyr::slice;  count  <- dplyr::count

############################################################
# 2. SETTINGS CHECKS AND CONSTANTS
############################################################

STEPS <- match.arg(STEPS, c("preprocess", "main_types", "subclusters", "tables", "fig1", "composition",
                            "effects", "trajectories", "bpd_sepsis", "itj", "itj_robustness", "lockdown", "infections",
                            "swimmer"),
                   several.ok = TRUE)
EFFECT_TEST <- match.arg(EFFECT_TEST, c("glm", "wilcoxon"))
EFFECT_P_ADJUST <- match.arg(EFFECT_P_ADJUST, stats::p.adjust.methods)

# main cell types (internal labels) and their short labels in the figures
MAIN_TYPES <- c("T cells", "B cells", "NK cells", "Myeloid cells", "Stem cells")

# colours of the subclusters (Fig. 1 and Extended Data Fig. 1)
CLUSTER_COLORS <- c("#DC050C", "#FB8072", "#1965B0", "#7BAFDE", "#882E72", "#B17BA6", "#FF7F00", "#FDB462",
                    "#E7298A", "#E78AC3", "#33A02C", "#B2DF8A", "#55A1B1", "#8DD3C7", "#A6761D", "#E6AB02",
                    "#7570B3", "#BEAED4", "#666666", "#999999", "#aa8282", "#d4b7b7", "#8600bf", "#ba5ce3",
                    "#808000", "#aeae5c", "#1e90ff", "#00bfff", "#56ff0d", "#ffff00", "#000000", "#aaaaff",
                    rep("#808080", 20))
MAIN_COLORS <- c(TC = "#3399ff", BC = "#ff3366", ILC2 = "#AE70A8", MC = "#ff6633", NKC = "#ffcc33",
                 SC = "#33cc99", MN = "grey")

############################################################
# 3. OUTPUT FOLDERS
############################################################

mk <- function(...) { p <- file.path(...); dir.create(p, recursive = TRUE, showWarnings = FALSE); p }
dir.create(OUT_ROOT, recursive = TRUE, showWarnings = FALSE)
DIR <- list(obj = mk(OUT_ROOT, "objects"), tab = mk(OUT_ROOT, "tables"), fig = mk(OUT_ROOT, "figures"))

obj_file <- function(name) file.path(DIR$obj, paste0(name, ".rds"))
save_obj <- function(x, name) saveRDS(x, obj_file(name))
load_obj <- function(name) {
  f <- obj_file(name)
  if (!file.exists(f)) stop("Missing intermediate result '", name, "'. Run the step that produces it first.")
  readRDS(f)
}
step_banner <- function(txt) message("\n", strrep("=", 70), "\n", txt, "\n", strrep("=", 70))

############################################################
# 4. INPUT AND TABLE HELPERS
############################################################

# An input is either the name of an object in the R session or the path to an .rds / .csv / .xlsx file.
resolve_input <- function(x, what, sheet = 1) {
  if (is.character(x) && length(x) == 1L && file.exists(x)) {
    return(switch(tolower(tools::file_ext(x)),
                  rds  = readRDS(x),
                  csv  = utils::read.csv(x, check.names = FALSE),
                  xlsx = as.data.frame(readxl::read_excel(x, sheet = sheet)),
                  stop("Unsupported file type for ", what, ": ", x)))
  }
  if (is.character(x) && length(x) == 1L && exists(x, envir = globalenv())) return(get(x, envir = globalenv()))
  stop("Input '", what, "' (", paste(x, collapse = ", "), ") is neither a file nor an object in the R session.")
}

write_tbl <- function(x, name, dir = DIR$tab) {
  f <- file.path(dir, paste0(name, ".xlsx"))
  writexl::write_xlsx(as.data.frame(x), f)
  invisible(f)
}

# Saves a figure with the pixel size of the TIFF device (72 dpi), which the font sizes of the figures were chosen for.
save_px <- function(p, file, width, height) {
  ggplot2::ggsave(file, p, width = width / 72, height = height / 72, units = "in", dpi = 72, compression = "lzw",
                  limitsize = FALSE)
}

# the 30 markers, in the order of the columns of every cell table (the marker columns come first)
MARKERS <- as.character(unlist(resolve_input(MARKERS_FILE, "MARKERS_FILE")))
N_MARKERS <- length(MARKERS)
stopifnot(N_MARKERS == 30L, length(TP_LEVELS) == 4L)

############################################################
# 5. SHARED FUNCTIONS
############################################################

# Scales every marker between its lower and upper quantile to 0 - 1; values outside are set to 0 / 1.
quantile_scaling <- function(d, lower = 0.01, upper = 0.99, columns = seq_len(N_MARKERS)) {
  for (i in columns) {
    q <- stats::quantile(d[, i, drop = TRUE], probs = c(lower, upper))
    d[, i] <- (d[, i] - q[1]) / (q[2] - q[1])
  }
  mc <- seq_len(N_MARKERS)
  d[mc][d[mc] > 1] <- 1
  d[mc][d[mc] < 0] <- 0
  d
}

# Cells of clusters with fewer than min_cell cells are assigned one by one to the cluster with the highest
# mean SNN connectivity (ties are broken at random).
group_small_clusters <- function(ids, snn, min_cell = 10) {
  set.seed(SEED)
  small <- intersect(unique(ids), names(which(table(ids) < min_cell)))
  big <- setdiff(as.character(unique(ids)), small)
  conn <- stats::setNames(numeric(length(big)), big)
  for (i in small) {
    i_cells <- which(ids == i)
    for (h in seq_along(i_cells)) {
      for (j in big) {
        sub <- snn[i_cells[h], which(ids == j)]
        conn[j] <- if (is.object(sub)) sum(sub) / (nrow(sub) * ncol(sub)) else mean(sub)
      }
      best <- which(conn == max(conn, na.rm = TRUE), arr.ind = TRUE)
      ids[i_cells[h]] <- sample(names(conn[best]), 1)
    }
  }
  if (length(small)) message(length(small), " small clusters merged; ", length(unique(ids)), " clusters remain.")
  ids
}

# SNN graph and Leiden clustering (CPM) with a fixed seed
snn_graph <- function(d, k = NULL) {
  set.seed(SEED)
  if (is.null(k)) bluster::makeSNNGraph(d[seq_len(N_MARKERS)]) else bluster::makeSNNGraph(d[seq_len(N_MARKERS)], k = k)
}
leiden_cpm <- function(g, resolution) {
  set.seed(SEED)
  igraph::cluster_leiden(g, resolution_parameter = resolution, objective_function = "CPM", n_iterations = -1)
}

# the same number of cells from every timepoint
equal_sample <- function(d, by = "timepoint") {
  set.seed(SEED)
  d %>% dplyr::group_by(.data[[by]]) %>% dplyr::slice_sample(n = min(table(d[[by]]))) %>% dplyr::ungroup() %>%
    as.data.frame()
}

# k nearest neighbour label transfer (k = 10) from annotated to remaining cells
knn_transfer <- function(train, test, labels, k = 10) {
  set.seed(SEED)
  as.character(class::knn(train = train[seq_len(N_MARKERS)], test = test[seq_len(N_MARKERS)], cl = labels,
                          k = k, l = 0, prob = FALSE, use.all = TRUE))
}

# cells of a sub-population are identified by chip and ID
cell_key <- function(d) paste(d$chip, d$ID)

# Frequency (percent of the cells of the chip) or count table, one row per chip in order of appearance
chip_table <- function(d, clustering, type = c("percent", "count"), levels = NULL, chips = unique(d$chip)) {
  type <- match.arg(type)
  if (is.null(levels)) levels <- sort(unique(as.character(d[[clustering]])))
  tab <- table(factor(d$chip, levels = chips), factor(d[[clustering]], levels = levels))
  if (type == "percent") tab <- tab / pmax(rowSums(tab), 1) * 100
  out <- as.data.frame.matrix(tab)
  out$chip <- rownames(out)
  out$timepoint <- d$timepoint[match(out$chip, d$chip)]
  rownames(out) <- NULL
  out
}

# 2D kernel density at every point, scaled to 0 - 1
get_density <- function(x, y, n = 100) {
  dens <- MASS::kde2d(x, y, n = n)
  ix <- findInterval(x, dens$x)
  iy <- findInterval(y, dens$y)
  dens$z[cbind(ix, iy)]
}
get_density_scaled <- function(x, y, n = 100) {
  z <- get_density(x, y, n = n)
  (z - min(z)) / (max(z) - min(z))
}

# timepoint labels with subscript for the figures
tp_labels_expr <- function(levels)
  as.expression(lapply(levels, function(l) switch(l, TP1c = quote(TP1[C]), TP1p = quote(TP1[P]), l)))

############################################################
# 6. CLINICAL METADATA
############################################################

# Chip (sample) table and infant table from METADATA_FILE. Rows are ordered by chip id; the infants follow the order of their
# first chip, which is the order of the infants in all longitudinal analyses.
.metadata_cache <- new.env()
load_metadata <- function() {
  if (!is.null(.metadata_cache$value)) return(.metadata_cache$value)
  raw <- as.data.frame(readxl::read_excel(METADATA_FILE, sheet = METADATA_SHEET))
  raw <- raw[!is.na(raw$chip_id), ]
  names(raw)[names(raw) == "xxx_timepoint_categories"] <- "timepoint_cat"
  raw <- raw[order(raw$chip_id), ]
  chips <- raw[!grepl("xxx", colnames(raw))]
  first <- c("sex", "chip_id", "pseudonym")
  chips <- chips[c(first, setdiff(colnames(chips), first))]
  chips <- chips[!colnames(chips) %in% c("MHH_PatID", METADATA_DROP)]
  names(chips)[names(chips) == "pseudonym"] <- "MHH_PatID"
  if ("diet_PatID_first_months_categories" %in% colnames(chips))
    chips$diet_PatID_first_months_categories[chips$diet_PatID_first_months_categories %in% "NA"] <- NA

  # variable types from the metadata legend (columns variables and type)
  rename <- resolve_input(METADATA_RENAME, "METADATA_RENAME")
  chips <- chips[!colnames(chips) %in% rename$old_name[rename$new_name == "remove"]]
  legend <- resolve_input(METADATA_LEGEND, "METADATA_LEGEND")
  categorical <- c(legend$variables[legend$type == "categorical"], "diet_PatID_first_months_categories", "chip_id", "MHH_PatID")
  continuous <- unique(c(colnames(chips)[grepl("number", colnames(chips))],
                         legend$variables[legend$type %in% c("continuous", "discrete")]))
  for (v in colnames(chips))
    chips[[v]] <- if (!v %in% continuous && v %in% categorical) as.character(unlist(chips[[v]])) else
      suppressWarnings(as.numeric(unlist(chips[[v]])))

  # type of the blood sample at TP1: 0 = cord blood (sampled on the day of birth), 1 = peripheral blood
  tp1 <- !is.na(chips$timepoint_cat) & chips$timepoint_cat == 1
  birth <- as.Date(raw$xxx_birth_date)
  sampled <- as.Date(raw$xxx_sampling_date)
  at_tp1 <- ifelse(birth == sampled, 0, ifelse(birth < sampled, 1, NA))
  chips$blood_type_d0 <- at_tp1[tp1][match(chips$MHH_PatID, chips$MHH_PatID[tp1])]

  value <- list(chips = chips, patients = chips[!duplicated(chips$MHH_PatID), ], sampling = raw,
                continuous = continuous, categorical = categorical, rename = rename)
  .metadata_cache$value <- value
  value
}

############################################################
# 7. RUN INFORMATION, MODULES AND main()
############################################################

write_run_info <- function() {
  cfg <- tibble(parameter = CONFIG_NAMES,
                value = vapply(CONFIG_NAMES, function(n) paste(deparse(get(n, envir = globalenv())), collapse = " "), character(1)))
  write_tbl(cfg, "config_snapshot", dir = OUT_ROOT)
  utils::capture.output(utils::sessionInfo(), file = file.path(OUT_ROOT, "sessionInfo.txt"))
  invisible(NULL)
}

STEP_MODULES <- list(
  preprocess   = "01_preprocessing.R",
  main_types   = "02_main_celltypes.R",
  subclusters  = "03_subclusters.R",
  tables       = "04_tables.R",
  fig1         = "05_fig1.R",
  composition  = c("05_fig1.R", "06_composition.R"),
  effects      = "07_effects.R",
  trajectories = "09_trajectories.R",
  bpd_sepsis   = c("07_effects.R", "08_bpd_sepsis.R"),
  itj          = c("10_itj.R", "11_circos.R"),
  itj_robustness = c("10_itj.R", "15_itj_robustness.R"),
  lockdown     = "12_lockdown.R",
  infections   = "13_infections.R",
  swimmer      = c("13_infections.R", "14_swimmer.R"))
STEP_FUN <- c(preprocess = "step_preprocess", main_types = "step_main_types", subclusters = "step_subclusters",
              tables = "step_tables", fig1 = "step_fig1", composition = "step_composition", effects = "step_effects",
              trajectories = "step_trajectories", bpd_sepsis = "step_bpd_sepsis", itj = "step_itj",
              itj_robustness = "step_itj_robustness", lockdown = "step_lockdown", infections = "step_infections", swimmer = "step_swimmer")

main <- function() {
  t0 <- Sys.time()
  write_run_info()
  loaded <- character(0)
  for (st in STEPS) {
    for (f in setdiff(STEP_MODULES[[st]], loaded)) {
      source(file.path(CODE_DIR, f), encoding = "UTF-8")
      loaded <- c(loaded, f)
    }
    get(STEP_FUN[[st]])()
  }
  message("\nPipeline finished in ", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1),
          " min. Results: ", normalizePath(OUT_ROOT, winslash = "/", mustWork = FALSE))
  invisible(NULL)
}
