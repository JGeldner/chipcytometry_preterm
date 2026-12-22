############################################################
# Chipcytometry pipeline: preprocessing, cell type annotation, frequencies, effect sizes, immune trajectories (ITJ),
# lockdown exposure and post-discharge infections
#
# Steps (STEPS), each reads the results of the previous ones from OUT_ROOT:
#   preprocess    chip tables (granulocytes already removed) -> scaled cells without negative cells
#   main_types    main cell types (T, B, NK, myeloid, stem cells; ILC2 and MN are assigned later)
#   subclusters   subclusters of the lineage compartments, transfer of the labels to all cells
#   tables        final subcluster labels and frequency tables
#   fig1          UMAPs and marker heatmaps (Fig. 1c-i, Extended Data Fig. 1)
#   composition   stacked bar plots and density plots (Fig. 2, 3, Extended Data Fig. 2a-e, 5a-e)
#   effects       effect sizes between timepoints and age groups (Fig. 2, 3, Extended Data Fig. 2g, 5g)
#   trajectories  clustered mean trajectories (Fig. 2, 3, Extended Data Fig. 2f, 5f)
#   bpd_sepsis    effect sizes for LONS and BPD (Fig. 4c, 4h, Extended Data Fig. 7a, 7d)
#   itj           immune trajectory groups (Fig. 5b-g, Extended Data Fig. 8, 9a, b, e, f)
#   itj_robustness  bootstrap consensus and adjustment for LONS (Extended Data Fig. 9c, d)
#   lockdown      lockdown exposure cutoff and event rates (Extended Data Fig. 10a, b)
#   infections    post-discharge infections by exposure group (Extended Data Fig. 11b-e)
#   swimmer       swimmer plots (Fig. 1b, Extended Data Fig. 11a)
#
# Usage: set the working directory to the folder that contains this file and the folder R/, adapt section 0,
# then source("run_pipeline.R").
############################################################

############################################################
# 0. SETTINGS
############################################################

# ---- run control -----------------------------------------------------------------------
STEPS    <- c("preprocess", "main_types", "subclusters", "tables", "fig1", "composition", "effects", "trajectories",
              "bpd_sepsis", "itj", "itj_robustness", "lockdown", "infections", "swimmer")
CODE_DIR <- "R"                                  # folder with the module files
OUT_ROOT <- "Chipcytometry_pipeline_results"     # all results are written below this folder
INSTALL_MISSING_PACKAGES <- TRUE
SEED     <- 12345L
N_WORKERS <- max(1L, parallel::detectCores() - 2L)   # parallel workers for the imputation and the bootstrap

# ---- input data ------------------------------------------------------------------------
# Each entry is the name of an object in the R session or the path to an .rds / .csv / .xlsx file.
# Chips come either from the saved list of samples (CHIP_OBJECT; set it to NULL to use the exported chip tables instead)
CHIP_OBJECT      <- "all_files_grouped_subclusters_added.rds"            # file (.RData, .rda, .rds) or name of an R object: one list per sample, named by chip
CHIP_OBJECT_NAME <- "all_files_grouped_subclusters_added"                  # name of the list inside an .RData file
CHIP_ELEMENT     <- "quantile_scaled_clean"      # element of every sample: no granulocytes, no negative cells, scaled; 30 markers + ID
RAW_PRETERM_DIR <- "raw_chips/preterm"           # (only used if CHIP_OBJECT is NULL) exported chip tables (.txt) of the preterm infants, granulocytes removed
RAW_CONTROL_DIR <- "raw_chips/controls"          # exported chip tables of cord blood (CB) and adult (AB) controls
MARKERS_FILE    <- "all_markers.rds"             # the 30 marker names in the column order of the chip tables
SUBCLUSTER_LABELS <- "Table S2_20240526 (subcluster label).xlsx"   # old subcluster names ("T cell 18") -> names of the clustering ("T10")
LABEL_COLS      <- c(old = "old subcluster name", new = "new name")
OLD_NAME_PREFIX <- c("T cells" = "T cell", "B cells" = "B cell", "NK cells" = "NK cell", "Myeloid cells" = "myeloid cell",
                     "Stem cells" = "stem cell")                     # prefix of the old names in SUBCLUSTER_LABELS
# names of the clustering -> final names: subclusters that are merged (B8 into B2, ...) and subclusters that are renumbered
# after the merge (T10 -> T9, ...); M6 and M8 form the population MN, M14 is ILC2
FINAL_LABELS <- c(M9 = "M4", B12 = "B2", B8 = "B2", B13 = "B3", B10 = "B3", T9 = "T4", M15 = "M5",
                  M14 = "ILC2", M8 = "MN", M6 = "MN",
                  B9 = "B8", B11 = "B9", B14 = "B10",
                  M7 = "M6", M10 = "M7", M11 = "M8", M12 = "M9", M13 = "M10",
                  T10 = "T9", T11 = "T10", T12 = "T11", T13 = "T12", T14 = "T13", T15 = "T14")
DUPLICATED_CHIPS <- c("M835045_1" = "M835045_2", "M835057_1" = "M835057_2")   # listed twice in the metadata, measured once

# clinical metadata: one row per chip, ordered by chip id; also gives the timepoint (timepoint_cat 1, 2, 3 = TP1, TP2, TP3)
# and the gestational age of every chip
METADATA_FILE   <- "metadata_final_20251013.xlsx"
METADATA_SHEET  <- "New_version_20251014"
METADATA_LEGEND <- "Hackathon_master_table_metadata_legend_09022024.xlsx"   # columns variables, type: type of every variable
METADATA_RENAME <- "metadata_rename.xlsx"        # columns old_name / new_name: names of the variables in the figures
METADATA_DROP   <- c("additional_children_at_home_PatID", "MHH_sampling_ID", "MHH_mother_ID", "timepoint",
                     "biosample_LT_chronological", "Mo-RNA-seq", "pharyngeal_swab", "stool_IPOP_PROSPER", "stool_PRIMAL",
                     "chipcytometry")            # identifiers and sample information that are not variables
CLINICAL_COLS   <- list(chip = "chip_id", lons = "sepsis_eons_lons_binary", eons = "sepsis_eons_binary", bpd = "bpd_binary_I")
SAMPLING_COLS   <- c(patient = "pseudonym", sampling_date = "xxx_sampling_date",
                     expected_birth = "xxx_expected_birth_date", birth = "xxx_birth_date")   # swimmer plot of Fig. 1b
LOCKDOWN_COLS   <- c(ga = "GA_days", lockdown = "lockdown_sum")
IPOP_MAX_GA_DAYS <- 196                 # infants born before 28 weeks belong to the IPOP cohort, later born infants to PRIMAL

# post-discharge infections
INFECTION_TABLE <- "Fig6_Mastertable_20251102.xlsx"
INFECTION_COHORT_COL <- "Cohort_H"               # infants with "x" in this column are analysed
INFECTION_COLS  <- c(patient = "MHH_PatID", ga = "gestational_age", group = "group_lockdown_sum_976",
                     expected_birth = "expected_birth", birth = "birth_date", URTI = "URTI", LRTI = "LRTI",
                     fever = "Fever_episodes", GE = "GE")
INFECTION_GROUP_MAP <- c("LD_Post expo" = "LR", "LD_Pre expo" = "ER", "LD_w/o expo" = "CR",
                         "Non-LD_Post LD" = "NR_post", "Non-LD_Pre LD" = "NR_pre")

# ---- timepoints and subclusters ---------------------------------------------------------
TP_LEVELS <- c("TP1c", "TP1p", "TP2", "TP3")     # TP1c: cord blood at birth; TP1p: peripheral blood, day 5 +/- 3
SUBCLUSTER_ORDER <- c(paste0("T", 1:14), paste0("B", 1:10), "ILC2", paste0("M", 1:10), paste0("NK", 1:5), paste0("ST", 1:3), "MN")

# ---- main cell types --------------------------------------------------------------------
# The cluster numbers below (MAIN_CLUSTER_MAP, SUBCLUSTER_SPLITS, SUBCLUSTER_ADD, SUBCLUSTER_MERGES) refer to the Leiden clusterings of the
# manuscript. The result of a Leiden clustering depends on the version of igraph (and of bluster, which builds the graph); the versions of a
# run are saved in sessionInfo.txt in OUT_ROOT. With other versions clusters can be numbered or split differently. A step then stops with a
# message, and the numbers have to be adapted to the clusters that were found (compare the marker expression of the clusters).
MAX_CELLS_PER_CHIP        <- 20000L   # preterm chips; all cells of the control chips are used
ANNOTATION_CELLS_PER_CHIP <- 1000L
MAIN_SNN_K       <- 30L
MAIN_RESOLUTION  <- 0.03              # Leiden (CPM)
MAIN_MIN_CLUSTER <- 20L               # smaller clusters are merged into the most connected cluster
MAIN_CLUSTER_MAP <- list("T cells" = c(2, 5, 6), "B cells" = 3, "NK cells" = 7, "Myeloid cells" = c(1, 4, 9), "Stem cells" = 8)
PLASMA_RESOLUTION <- 0.1              # clustering of the stem cells that identifies the plasma cells (counted as B cells)
PLASMA_CLUSTER    <- 1

# ---- subclusters ------------------------------------------------------------------------
COMPARTMENT_RESOLUTION <- list("T cells" = 0.0053, "NK cells" = 0.003, "B cells" = 0.0031, "Myeloid cells" = 0.0024)
COMPARTMENT_MIN_CLUSTER <- 200L
STEM_RESOLUTION  <- 0.0143
STEM_MIN_CLUSTER <- 20L
# A cluster (from the clustering after merging small clusters, "grouped", or before, "initial") is clustered again; the cells of
# its cluster number `member` receive the new label.
SUBCLUSTER_SPLITS <- data.frame(
  compartment = c("T cells", "T cells", "T cells", "Myeloid cells", "Myeloid cells", "Myeloid cells"),
  from        = c("grouped", "grouped", "grouped", "grouped", "initial", "initial"),
  cluster     = c(17, 15, 6, 16, 2, 2),
  resolution  = c(0.02, 0.03, 0.025, 0.01, 0.01, 0.01),
  member      = c(1, 1, 3, 1, 1, 2),
  label       = c("24", "25", "26", "9", "2", "21"),
  stringsAsFactors = FALSE)
SUBCLUSTER_ADD <- data.frame(compartment = "B cells", cluster = 11, label = "17", stringsAsFactors = FALSE)   # cluster of the initial clustering
SUBCLUSTER_MERGES <- list(
  "T cells" = list(list(from = c("16", "3"), to = "3"), list(from = c("1", "5"), to = "1"), list(from = c("2", "7"), to = "2"),
                   list(from = c("4", "10"), to = "4"), list(from = c("1", "2"), to = "1")),
  "Myeloid cells" = list(list(from = c("18", "4"), to = "4"), list(from = c("5", "9", "15"), to = "5"),
                         list(from = c("1", "8", "11"), to = "1")))
MYELOID_UMAP_YMAX <- 5                # a few outlying cells above this value are not shown in the UMAP of the myeloid cells

# ---- effect sizes and trajectories ------------------------------------------------------
TRAJECTORY_COLORS <- c("#9933FF", "#FFC000", "#00CCFF", "#FF66FF", "#FF0000", "#00FF00")
EFFECT_TEST     <- "glm"    # test of the effect size heatmaps: "glm" (Gaussian GLM, GLMM with a random intercept per infant where an infant
                            # has several samples in a contrast) or "wilcoxon" (rank-sum test)
EFFECT_P_ADJUST <- "BH"     # adjustment of the P values across the subclusters of a heatmap column: a method of p.adjust or "none"
EFFECT_ALPHA    <- 0.05     # a star is drawn if q (EFFECT_P_ADJUST = "none": P) is below this value
# Files of other settings than the default (GLM, BH) get the suffix _<EFFECT_TEST>_<EFFECT_P_ADJUST>.
TRAJECTORY_K     <- list(fig3 = 6, fig2 = NA, ed5f = 6, ed2f = NA)    # NA: number of clusters with the highest Calinski-Harabatz criterion
TRAJECTORY_ORDER <- list(fig3 = paste("Group", c("C", "A", "B", "D", "F", "E")),
                         fig2 = paste("Group", c("C", "D", "A", "F", "B", "E")),
                         ed5f = paste("Group", c("E", "C", "A", "D", "F", "B")),
                         ed2f = paste("Group", c("C", "D", "A", "F", "B", "E")))
# groups of the subclusters in the heatmaps (rows are ordered by the mean absolute effect size within a group).
# Fig. 4 (lons_*, bpd_*): all listed subclusters are drawn; subclusters that pass the filters but are not listed are added at the end without a group.
EFFECT_GROUPS <- list(
  fig2 = list(descending_late  = c("B1", "B5", "M1", "M6", "M7", "M9", "NK1", "NK3"),
              descending_early = c("T4", "T13", "B2", "B3", "M3", "NK2", "NK4", "ST2"),
              ascending_late   = c("T1", "T2", "T5", "T6", "T8", "T9", "T10", "T14", "B6", "B8", "B9", "NK5"),
              ascending_early  = c("T11", "M8"),
              hill             = c("T7", "T12", "B4", "B7", "B10", "ILC2", "M2", "M5", "M10", "ST3"),
              valley           = c("T3", "M4", "ST1")),
  fig2b = list(descending_late  = c("B2", "B5", "M1", "M9", "T13", "T3"),
               descending_early = c("T4", "T1", "NK2", "M7", "M3", "B3"),
               ascending_late   = c("T2", "T5", "T6", "T8", "T10", "NK5", "NK4", "B4", "B6", "B8", "B9", "M8"),
               ascending_early  = c("M10", "M2", "M5"),
               hill             = c("B10", "B1", "M6", "B7", "NK1", "NK3", "T11", "T12", "T7", "ST3", "T9"),
               valley           = c("T14", "M4", "ST1", "ST2")),
  fig3 = list(descending_late  = c("B3", "B5", "M5", "M7", "M9", "ST2", "ST3"),
              descending_early = c("T13", "B1", "B2", "B7", "ILC2", "NK1", "NK2", "NK3", "NK4", "ST1"),
              ascending_late   = c("T9", "T11", "B4", "B6", "B8", "B9", "M8", "M10", "NK5"),
              ascending_early  = c("T1", "T2", "T5", "T6", "T8", "T10", "T12"),
              hill             = c("T3", "T4", "T7", "T14", "B10"),
              valley           = c("M1", "M2", "M3", "M4", "M6")),
  fig3b = list(descending_late  = c("B3", "T3", "T4", "ST3"),
               descending_early = c("M1", "B5", "B2", "M3", "M6", "NK1", "NK3", "T12"),
               ascending_late   = c("ST1", "NK2", "M5", "B6", "B8", "B9", "M8", "M10", "NK5", "T2", "T6", "T8"),
               ascending_early  = c("T1", "T10", "T5", "B4", "M4", "NK4"),
               hill             = c("M2", "T14", "B10"),
               valley           = c("B1", "B7", "M7", "M9", "ST2", "T11", "T13", "T7", "T9")),
  lons_pbmc = list("PREDICTOR" = c("NK3", "M8", "T4", "T3", "B9"),
                   "SEPSIS-MARKER" = c("M6", "M3", "ST2", "M5", "ILC2", "T8", "M10", "B7", "B3", "B5", "T4", "NK1", "M1", "M4", "B2"),
                   "SEQ" = c("B7", "T7", "T12")),
  lons_mct = list("PRED" = c("T6", "M8", "T4"),
                  "SEPSIS-MARKER" = c("M3", "ST2", "M6", "B1", "T6", "B4", "T8", "B6", "M5", "T7", "T10", "B10", "B8", "B9", "M10",
                                      "NK2", "T2", "NK1", "M1", "ST3", "T4", "B3", "B5", "M4", "M2", "M9", "B2"),
                  "SEQ" = c("T11", "ST1")),
  bpd_pbmc = list("EXPANDED" = c("ST2", "B4", "M9", "ST3", "B1", "M6", "M5", "M8", "M10", "M3", "B10", "ST1", "ILC2", "T5", "T10",
                                 "B6", "B8", "T8", "T9"),
                  "REDUCED" = c("B3", "M4", "T4", "B2", "T2", "T3")),
  bpd_mct = list("EXPANDED" = c("B4", "B1", "T8", "ST2", "B6", "T10", "M9", "B8", "T6", "M5", "T11", "T9", "M6", "T5", "M3", "T7",
                                "M8", "M10", "B10", "T2"),
                 "REDUCED" = c("M4", "B3", "T4", "T3", "NK1", "M1", "ST3", "B2")))
GROUP_COLORS_LONS <- c("#70AD47", "#C00000", "#002060")
GROUP_COLORS_BPD  <- c("#CC0066", "#44546A")

# ---- immune trajectory groups (ITJ) -----------------------------------------------------
ITJ_COLORS     <- c("#278046", "#FAD510", "#7E3F8F")   # ITJ-1, ITJ-2, ITJ-3
ITJ_FEATURES   <- setdiff(SUBCLUSTER_ORDER, "MN")      # subclusters that enter the longitudinal clustering
ITJ_TRAJECTORIES_FILE <- NULL                          # NULL: impute and cluster; or the path to a saved list of kml results (trajectories.rds)
ITJ_IMPUTATIONS  <- 50L   # imputed datasets (random forest, mice)
ITJ_IMPUTE_ITER  <- 50L   # iterations per imputation
ITJ_IMPUTE_SEED  <- 42L
ITJ_MIN_GROUP  <- 12L     # kml: partitions with a cluster of fewer infants are reduced by one cluster
ITJ_N_PCS      <- 13L     # principal components used for the kNN graph
ITJ_KNN        <- 11L     # neighbours of the kNN graph and of the UMAP
ITJ_RESOLUTION <- 0.07    # Leiden (CPM)
ITJ_RENUMBER   <- c(3, 1, 2)   # Leiden clusters 1, 2, 3 are ITJ-3, ITJ-1, ITJ-2
ITJ_BOOTSTRAPS     <- 1000L   # subsamples of the bootstrap consensus
ITJ_BOOT_FRACTION  <- 0.8     # proportion of the infants in a subsample
ITJ_LONS_COLUMN    <- "sepsis_lons_binary"   # LONS (0/1) per infant, adjusted for in Extended Data Fig. 9d
ITJ_N_PROFILES <- 22L     # profiles shown in Extended Data Fig. 9e, f
ITJ_N_FIG5C    <- 21L     # profiles whose subclusters are shown in Fig. 5c
# ITJ (1, 2, 3) whose colour is used for the strip of every panel, in the order of the panels (left to right, top to bottom).
# Fig. 5c: panels ordered by effect size; Fig. 5g: panels ordered by the clustering of the subclusters. Adapt them if the order of the panels changes.
ITJ_STRIP_FIG5C <- c(1, 1, 3, 2, 3, 3, 2, 2, 2, 3, 3, 1)
ITJ_STRIP_FIG5G <- c(2, 2, 3, 3, 3, 3, 3, 1, 1, 1, 2, 2)
ITJ_DOT_FEATURES <- c("T3", "T4", "T6", "M3", "T2", "B8", "T10", "M1", "ILC2", "B5", "ST3", "B3")   # Fig. 5g
CIRCOS_LINEBREAKS <- c("Surgery multiple" = "Surgery\nmultiple", "Urban residence" = "Urban\nresidence",
                       "Steroids neonatal" = "Steroids\nneonatal", "Solid food DOL" = "Solid food\nDOL",
                       "Fever episodes" = "Fever\nepisodes", "Influenza Hx mother" = "Influenza Hx\nmother",
                       "Multiple birth" = "Multiple\nbirth", "URTI maternal" = "URTI\nmaternal",
                       "ABx postpartum mother" = "ABx postpartum\nmother", "Sepsis BC pos." = "Sepsis\nBC pos.",
                       "Surgery single" = "Surgery\nsingle", "ABx duration post discharge" = "ABx duration\npost discharge",
                       "Breastfeeding neonatal" = "Breastfeeding\nneonatal",
                       "Influenza vaccine maternal" = "Influenza vaccine\nmaternal")

# ---- lockdown exposure ------------------------------------------------------------------
LOCKDOWN_CUTOFF <- 9.76   # months of cumulative exposure; infants at or above this value form the high restriction group

############################################################
# RUN
############################################################
if (!dir.exists(CODE_DIR))
  stop("CODE_DIR '", CODE_DIR, "' not found (working directory: ", getwd(), "). Set the working directory to the folder that contains run_pipeline.R and R/.")
source(file.path(CODE_DIR, "00_setup.R"), encoding = "UTF-8")
main()
