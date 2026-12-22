############################################################
# 08_bpd_sepsis.R - sourced by run_pipeline.R
# Fig. 4 and Extended Data Fig. 7: effect sizes of cell frequencies for late-onset sepsis (LONS) and BPD per timepoint.
# Stars: q < EFFECT_ALPHA (settings EFFECT_TEST, EFFECT_P_ADJUST in run_pipeline.R).
############################################################

step_bpd_sepsis <- function() {
  step_banner("LONS and BPD")
  tabs <- load_obj("freq_tables")
  clin <- load_metadata()$chips
  cc <- CLINICAL_COLS
  fig <- mk(DIR$fig, "bpd_sepsis")

  run <- function(freq, features, outcome, file, groups, colors, title, name) {
    id <- child_id(freq)
    contr <- lapply(stats::setNames(TP_LEVELS, TP_LEVELS), function(tp) {
      i <- freq$timepoint == tp
      list(x = freq[i, features], y = outcome[i], id = id[i])
    })
    res <- effect_table(contr)
    out <- effect_heatmap(res, TP_LEVELS, groups, colors, file.path(fig, file), "manual",
                          signif_only = TRUE, q_cutoff = 0.33, width = 17, title = title)
    write_tbl(out, paste0(name, effect_tag()))
  }

  for (set in c("pbmc", "mct")) {
    freq <- if (set == "pbmc") tabs$freq else tabs$freq_mct
    freq <- freq[freq$timepoint %in% TP_LEVELS, ]
    features <- setdiff(colnames(freq), c("chip", "timepoint", "group", "MN"))
    m <- match(freq$chip, clin[[cc$chip]])
    lons <- as.numeric(clin[[cc$lons]][m])
    lons[as.numeric(clin[[cc$eons]][m]) %in% 1 | is.na(as.numeric(clin[[cc$eons]][m]))] <- NA   # EONS excluded
    bpd <- as.numeric(clin[[cc$bpd]][m])
    run(freq, features, lons, c(pbmc = "Fig4c_effsize_lons_pbmc.tiff", mct = "ED7a_effsize_lons_lineage.tiff")[[set]], EFFECT_GROUPS[[paste0("lons_", set)]],
        GROUP_COLORS_LONS, "LONS", paste0("effect_sizes_lons_", set))
    run(freq, features, bpd, c(pbmc = "Fig4h_effsize_bpd_pbmc.tiff", mct = "ED7d_effsize_bpd_lineage.tiff")[[set]], EFFECT_GROUPS[[paste0("bpd_", set)]],
        GROUP_COLORS_BPD, "BPD", paste0("effect_sizes_bpd_", set))
  }
}
