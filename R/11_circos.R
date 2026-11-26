############################################################
# 11_circos.R - sourced by run_pipeline.R
# Circos plots of the metadeconfoundR associations (Fig. 5d-f).
############################################################

# One plot per feature. Variables with Qs < 0.1 for at least one feature are placed on the circle; connections lead from
# a confounder to the variable it confounds. Features without confounded variables return their result table instead.
circle_graph <- function(res, size_nodepoint = 7, size_text = 3, linewidth = 0.5, stroke_sig = 1.25, backbone = NULL) {
  res$feature <- factor(res$feature)
  edges <- data.frame(from = "origin",
                      to = as.character(unique(res$metaVariable[res$Qs < 0.1 & !is.na(res$Qs)])))
  vertices <- data.frame(name = unique(c(edges$from, edges$to)), value = 1)
  vertices$group <- edges$from[match(vertices$name, edges$to)]

  rotate <- function(x, y, angle) data.frame(x = x * cos(angle) - y * sin(angle), y = x * sin(angle) + y * cos(angle))

  lapply(seq_along(levels(res$feature)), function(i) {
    feature <- levels(res$feature)[i]
    tmp <- res %>% dplyr::filter(status != "NS" & feature == !!feature)
    d_range <- range(tmp$Ds[is.finite(tmp$Ds)], na.rm = TRUE)
    confounded <- tmp %>% dplyr::filter(grepl("C:", status))
    if (nrow(confounded) == 0) return(tmp)

    connect <- do.call(rbind, lapply(seq_len(nrow(confounded)), function(j) {
      data.frame(from = strsplit(strsplit(confounded$status[j], ": ")[[1]][2], ", ")[[1]], to = confounded$metaVariable[j])
    }))

    v <- vertices
    hit <- match(v$name, tmp$metaVariable)
    v$eS <- tmp$Ds[hit]
    v$edge <- vapply(tmp$status[hit], function(s) if (is.na(s)) 0.5 else if (s != "NS" && !grepl("C:", s)) stroke_sig else 0.5,
                     numeric(1))
    graph <- igraph::graph_from_data_frame(edges, vertices = v)

    p <- ggraph::ggraph(graph, layout = "dendrogram", circular = TRUE)
    layout <- p$data
    rotated <- rotate(layout$x, layout$y, 30 * pi / 180)
    layout$x <- rotated$x
    layout$y <- rotated$y
    p$data <- layout
    if (!is.null(backbone))
      p <- p + geom_path(aes(x = c(x[length(x)], x[-1]) * 1.05, y = c(y[length(y)], y[-1]) * 1.05),
                         linewidth = 14, color = backbone[i])

    p + ggraph::geom_conn_bundle(data = ggraph::get_con(from = match(connect$from, v$name), to = match(connect$to, v$name)),
                                 alpha = 0.9, aes(colour = after_stat(index)), width = linewidth, tension = 0.5) +
      ggraph::scale_edge_color_gradient(low = "#737373", high = "#FFFFFF", name = "Confounder direction",
                                        breaks = c(0, 1), labels = c("confounding", "confounded")) +
      ggraph::geom_node_point(aes(filter = leaf, x = x * 1.05, y = y * 1.05, fill = eS, stroke = edge),
                              shape = 21, color = "black", size = size_nodepoint, show.legend = TRUE) +
      scale_fill_gradient2(low = "blue", mid = "white", high = "red", labels = c("negative", "positive"),
                           limits = d_range, breaks = d_range, na.value = "white", name = "Effect size") +
      ggraph::geom_node_text(aes(x = x * 1.2, y = y * 1.2, filter = leaf, label = name,
                                 angle = ggraph::node_angle(x, y), hjust = "outward"), size = size_text) +
      theme_void() +
      annotate(geom = "text", label = feature, x = 0.1, y = -1.77, size = 30, fontface = "bold") +
      theme(panel.background = element_rect(fill = "transparent", colour = NA),
            plot.background = element_rect(fill = "transparent", colour = NA),
            legend.position = "inside", legend.position.inside = c(0.305, 0.09),
            legend.title = element_text(size = 50, hjust = 0.5), legend.text = element_text(size = 50),
            legend.direction = "horizontal", legend.key.width = unit(3.5, "cm"), legend.key.size = unit(1, "cm"),
            legend.title.position = "top", legend.box = "vertical",
            legend.frame = element_rect(color = "black", linewidth = 2), aspect.ratio = 1) +
      expand_limits(x = c(-2, 2), y = c(-2, 2))
  })
}
