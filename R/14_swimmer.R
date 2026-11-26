############################################################
# 14_swimmer.R - sourced by run_pipeline.R
# Swimmer plots of the follow-up: Fig. 1b (sampling time points) and Extended Data Fig. 11a (exposure groups).
############################################################

# pregnancy (expected birth - 280 days to birth) and infancy (birth to 1 year of corrected age) per infant, ordered by
# the start of pregnancy
swimmer_follow_up <- function(patient, expected_birth, birth) {
  d <- data.frame(patient = patient, start = as.Date(expected_birth) - 280, birth = as.Date(birth))
  d$end <- as.Date(expected_birth) + 365
  d <- d[order(d$start), ]
  d$id <- seq_len(nrow(d))
  d
}

swimmer_segments <- function(d) {
  rbind(data.frame(id = d$id, patient = d$patient, start = d$start, end = d$birth, phase = "Pregnancy"),
        data.frame(id = d$id, patient = d$patient, start = d$birth, end = d$end, phase = "Infancy"))
}

# Fig. 1b
swimmer_sampling <- function(file) {
  tab <- load_metadata()$sampling
  sc <- SAMPLING_COLS
  first <- tab[!duplicated(tab[[sc[["patient"]]]]), ]
  d <- swimmer_follow_up(first[[sc[["patient"]]]], first[[sc[["expected_birth"]]]], first[[sc[["birth"]]]])
  dates <- lapply(d$patient, function(p) sort(as.Date(tab[[sc[["sampling_date"]]]][tab[[sc[["patient"]]]] == p]))[1:3])
  samples <- data.frame(id = rep(d$id, each = 3), date = as.Date(unlist(dates), origin = "1970-01-01"))
  samples <- samples[!is.na(samples$date), ]
  p <- ggplot() +
    geom_segment(data = swimmer_segments(d), aes(x = start, y = id, xend = end, color = phase), linewidth = 3) +
    geom_point(data = samples, aes(x = date, y = id, color = "Sampling"), shape = "\u2759", size = 3) +
    guides(color = guide_legend(override.aes = list(shape = c(NA, NA, 15), size = c(NA, NA, 9), stroke = c(NA, NA, NA)))) +
    scale_color_manual(breaks = c("Pregnancy", "Infancy", "Sampling"), values = c("#4CC0E4", "#4CE48E", "black"),
                       labels = c("Pregnancy", "Infancy", "Blood\nsampling")) +
    scale_x_date(expand = c(0.01, 0.01)) +
    scale_y_continuous(expand = c(0.01, 0.01)) +
    labs(x = "Follow-up time", y = "Preterm infant", color = "") +
    theme_bw() +
    theme(axis.text.x = element_text(angle = 0, hjust = 0.5, size = 40), axis.text.y = element_blank(),
          axis.ticks.y = element_blank(), panel.grid.major.y = element_blank(), panel.grid.minor.y = element_blank(),
          legend.position = "inside", legend.position.inside = c(0.1625, 0.85), legend.text = element_text(size = 40),
          axis.title.y = element_text(size = 40), axis.title.x = element_text(size = 40),
          legend.key.height = unit(2.3, "cm"))
  ggsave(file, p, width = 11, height = 15, compression = "lzw")
}

# Extended Data Fig. 11a
swimmer_exposure <- function(file) {
  tab <- infection_cohort()
  ic <- INFECTION_COLS
  d <- swimmer_follow_up(tab[[ic[["patient"]]]], tab[[ic[["expected_birth"]]]], tab[[ic[["birth"]]]])
  d$group <- tab$group[match(d$patient, tab[[ic[["patient"]]]])]
  seg <- swimmer_segments(d)
  seg$group <- d$group[match(seg$patient, d$patient)]
  n <- nrow(d)
  p <- ggplot() +
    geom_segment(data = seg, aes(x = start, y = id, xend = end, color = group), linewidth = 2) +
    geom_rect(aes(xmin = as.Date("2020-03-16"), xmax = as.Date("2022-04-02"), ymin = -2, ymax = n + 1),
              fill = "grey", alpha = 0.3, color = "black", linewidth = 1) +
    geom_point(data = d, aes(x = birth, y = id, color = "Birth"), pch = 1, size = 2, stroke = 1.2, show.legend = TRUE) +
    geom_hline(yintercept = sum(d$group == "NR_pre") + 0.5, linewidth = 1, color = "black", linetype = 2) +
    geom_hline(yintercept = sum(d$group != "NR_post") + 0.5, linewidth = 1, color = "black", linetype = 2) +
    guides(color = guide_legend(override.aes = list(shape = c(NA, NA, NA, NA, NA, 1), size = c(NA, NA, NA, NA, NA, 5),
                                                    stroke = c(NA, NA, NA, NA, NA, 3)))) +
    scale_color_manual(breaks = c("NR_post", "ER", "CR", "LR", "NR_pre", "Birth"),
                       values = c(unname(EXPOSURE_COLORS[c("NR_post", "ER", "CR", "LR", "NR_pre")]), "lightgrey")) +
    annotate(geom = "text", x = as.Date("2021-05-01"), y = 8, label = "LOCKDOWN", size = 9, hjust = 0.55) +
    labs(x = "Follow-up time", y = paste0("Preterm infant (n = ", n, ")"), color = "") +
    theme_bw() +
    theme(axis.text.x = element_text(angle = 0, hjust = 0.5, size = 30), axis.text.y = element_blank(),
          axis.ticks.y = element_blank(), panel.grid.major.y = element_blank(), panel.grid.minor.y = element_blank(),
          legend.position = "inside", legend.position.inside = c(0.1625, 0.85), legend.text = element_text(size = 27),
          axis.title.y = element_text(size = 35), axis.title.x = element_text(size = 35))
  ggsave(file, p, width = 11, height = 18, compression = "lzw")
}

step_swimmer <- function() {
  step_banner("swimmer plots")
  fig <- mk(DIR$fig, "swimmer")
  swimmer_sampling(file.path(fig, "fig1b_swimmer_sampling.tiff"))
  swimmer_exposure(file.path(fig, "ed11a_swimmer_exposure.tiff"))
}
