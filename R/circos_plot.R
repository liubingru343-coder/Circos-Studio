# ============================================================
# Circos Studio - Circos 绘图引擎
# ============================================================

get_circos_palettes <- function() {
  list(
    scientific_blue = c("#142D4E","#245789","#347FB5","#65A4CE","#A4C9E2","#DCEAF4"),
    ocean = c("#123B4A","#176B73","#279A91","#65BFA8","#B5DCC5","#E1EFE2"),
    warm = c("#682F3B","#963F48","#C45D55","#DE8B68","#E9B77E","#F2DFC0"),
    purple = c("#38265F","#59418B","#8067AD","#A995CC","#CEC2E1","#ECE6F4"),
    green = c("#214B3B","#36745A","#57966D","#86B68B","#B8D2AE","#E1EBD6"),
    orange = c("#713B20","#A95626","#D17832","#E69D4F","#F0C27D","#F7E6C5"),
    nature = c("#3B528B","#21918C","#5EC962","#FDE725","#E76F51","#7B2CBF"),
    grayscale = c("#202020","#454545","#686868","#909090","#B8B8B8","#E0E0E0")
  )
}

get_circos_colors <- function(nodes, palette="scientific_blue") {
  palettes <- get_circos_palettes()
  if (!palette %in% names(palettes)) {
    stop("未知配色方案。")
  }
  cols <- grDevices::colorRampPalette(palettes[[palette]])(length(nodes))
  stats::setNames(cols, nodes)
}

draw_circos_plot <- function(
    df,
    title="Circos 关系弦图",
    palette="scientific_blue",
    transparency=0.35,
    min_weight=0,
    highlight_relation=NULL,
    show_labels=TRUE
) {
  required <- c("Source","Target","Value")
  
  if (!all(required %in% names(df))) {
    stop("绘图数据必须包含 Source、Target、Value 三列。")
  }
  
  if (!is.numeric(transparency) || length(transparency)!=1 ||
      !is.finite(transparency) || transparency<0 || transparency>1) {
    stop("透明度必须在 0 到 1 之间。")
  }
  
  if (!is.numeric(min_weight) || length(min_weight)!=1 ||
      !is.finite(min_weight) || min_weight<0) {
    stop("最小连接权重必须是非负数。")
  }
  
  plot_data <- df[, required, drop=FALSE]
  plot_data$Source <- trimws(as.character(plot_data$Source))
  plot_data$Target <- trimws(as.character(plot_data$Target))
  plot_data$Value <- suppressWarnings(as.numeric(as.character(plot_data$Value)))
  
  valid <- !is.na(plot_data$Source) & nzchar(plot_data$Source) &
    !is.na(plot_data$Target) & nzchar(plot_data$Target) &
    is.finite(plot_data$Value) &
    plot_data$Value > min_weight &
    plot_data$Value > 0
  
  plot_data <- plot_data[valid, , drop=FALSE]
  
  if (nrow(plot_data)==0) {
    stop("没有符合绘图条件的关系。")
  }
  
  # 不合并关系行，保留每一条表格记录与弦带之间的对应关系。
  # 因此表格选择第 N 行时，绘图层也高亮第 N 条关系。
  nodes <- unique(c(plot_data$Source, plot_data$Target))
  if (length(nodes)<2) {
    stop("至少需要两个不同节点。")
  }
  
  node_colors <- get_circos_colors(nodes, palette)
  link_colors <- unname(node_colors[plot_data$Source])
  
  if (!is.null(highlight_relation)) {
    idx <- as.integer(highlight_relation)
    if (length(idx)==1 && !is.na(idx) && idx>=1 && idx<=nrow(plot_data)) {
      link_colors[] <- "#DCE1E8"
      link_colors[idx] <- unname(node_colors[plot_data$Source[idx]])
    }
  }
  
  circlize::circos.clear()
  graphics::par(mar=c(1,1,3,1), xaxs="i", yaxs="i")
  
  # 根据节点数量自动调整间距
  gap_size <- min(3, 90 / length(nodes))
  
  circlize::circos.par(
    start.degree=90,
    gap.after=rep(gap_size, length(nodes)),
    track.margin=c(0.01,0.01),
    canvas.xlim=c(-1.15,1.15),
    canvas.ylim=c(-1.15,1.15)
  )
  
  circlize::chordDiagram(
    x=plot_data,
    order=nodes,
    grid.col=node_colors,
    col=link_colors,
    transparency=transparency,
    annotationTrack=if (show_labels) c("name","grid") else "grid",
    link.sort=FALSE,
    link.largest.ontop=FALSE,
    directional=0,
    scale=FALSE
  )
  
  graphics::title(
    main=title,
    cex.main=1.3,
    font.main=2
  )
  
  invisible(list(
    total_relations=nrow(plot_data),
    total_nodes=length(nodes),
    total_weight=sum(plot_data$Value),
    nodes=nodes
  ))
}

reset_circos_plot <- function() {
  circlize::circos.clear()
}
