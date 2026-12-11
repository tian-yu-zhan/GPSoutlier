
## This function is modified based on the ggradar package on https://github.com/ricardo-bion/ggradar

ggradar.mod <- function(plot.data,
                    base.size = 15,
                    font.radar = "sans",
                    axis.labels = colnames(plot.data)[-1],
                    grid.min = 0, # 10,
                    grid.max = 1, # 100,
                    centre.y = grid.min,
                    plot.extent.x.sf = 1,
                    plot.extent.y.sf = 1.2,
                    x.centre.range = 0.02 * (grid.max - centre.y),
                    label.cutoff.nudge.x = 0,
                    label.cutoff.nudge.y = 0,
                    label.data.nudge.x = 0,
                    label.data.nudge.y = 0,
                    label.out.nudge.x = 2,
                    label.out.nudge.y = 2,
                    label.data.size = 12,
                    axis.label.offset = 1.15,
                    axis.label.size = 30,
                    axis.line.colour = "grey",
                    axis.line.width = 2,
                    group.line.width = 4,
                    group.point.size = 15,
                    group.outlier.point.size = 20,
                    group.colours = NULL,
                    outlier.label.segment.size = 1,
                    outlier.label.padding = 1,
                    outlier.label.size = 1,
                    outlier.text.size =1 ,
                    data.label.padding = 1,
                    data.label.size = 1,
                    data.text.size =1 ,
                    background.circle.colour.1 = "grey60",
                    background.circle.colour.2 = "grey80",
                    plot.legend = FALSE,
                    legend.title = "",
                    plot.title = "",
                    legend.text.size = 14,
                    legend.position = "left",
                    fill = FALSE,
                    fill.alpha = 0.5,
                    draw.points = TRUE, # Whether to draw points
                    point.alpha = 1, # Alpha for points, can be a single value or vector
                    line.alpha = 1 # Alpha for lines, can be a single value or vector
) {
  plot.data <- as.data.frame(plot.data)
  # if there are several groups in the first column with differing values
  # on the dimensions, we should aggregate them by taking the mean, otherwise
  # only the first row is taken into account in the function CalculateGroupPath.
  plot.data <- stats::aggregate(
    x = plot.data[, -1],
    by = list(plot.data[, 1]),
    FUN = "mean")

  if (!is.factor(plot.data[, 1])) {
    plot.data[, 1] <- as.factor(as.character(plot.data[, 1]))
  }

  var.names <- colnames(plot.data)[-1] # Short version of variable names
  # axis.labels [if supplied] is designed to hold 'long version' of variable names
  # with line-breaks indicated using \n

  # calculate total plot extent as radius of outer circle x a user-specifiable scaling factor
  plot.extent.x <- (grid.max + abs(centre.y)) * plot.extent.x.sf
  plot.extent.y <- (grid.max + abs(centre.y)) * plot.extent.y.sf

  # Check supplied data makes sense
  if (length(axis.labels) != ncol(plot.data) - 1) {
    stop("'axis.labels' contains the wrong number of axis labels", call. = FALSE)
  }
  if (min(plot.data[, -1]) < centre.y) {
    stop("plot.data' contains value(s) < centre.y", call. = FALSE)
  }

  if (max(plot.data[, -1]) > grid.max) {
    plot.data[, -1] <- (plot.data[, -1]/max(plot.data[, -1]))*grid.max
    warning("'plot.data' contains value(s) > grid.max, data scaled to grid.max", call. = FALSE)
  }


  ### Convert supplied data into plottable format
  # (a) add abs(centre.y) to supplied plot data
  # [creates plot centroid of 0,0 for internal use, regardless of min. value of y
  # in user-supplied data]
  plot.data.offset <- plot.data
  plot.data.offset[, 2:ncol(plot.data)] <- plot.data[, 2:ncol(plot.data)] + abs(centre.y)
  # print(plot.data.offset)
  # (b) convert into radial coords
  group <- NULL
  group$path <- CalculateGroupPath(plot.data.offset)

  plot.data.label.temp = cbind(plot.data[, -1], plot.data[, 2])
  label.temp = as.numeric(unlist(t(plot.data.label.temp)))

  group$path$linetype = 1
  group$path$linetype[group$path$Group.1==1|
                        group$path$Group.1==2] = 2
  group$path$linetype[group$path$Group.1==3|
                        group$path$Group.1==4] = 3
  group$path$datatype = 2
  group$path$datatype[1:(dim(plot.data.label.temp)[2])] = 1



  group$path$label = round(label.temp, 1)
  group$path$shapenum = 1
  group$path$shapenum[which((plot.data.label.temp[1,]>plot.data.label.temp[3,])|
                        (plot.data.label.temp[1,]<plot.data.label.temp[2,]))] = 19

  # print(group$path)
  # (c) Calculate coordinates required to plot radial variable axes
  axis <- NULL
  # axis$path <- CalculateAxisPath(var.names, grid.min + abs(centre.y), grid.max + abs(centre.y))
  axis$path <- CalculateAxisPath(var.names, 0, grid.max -grid.min+((1 / 9) * (grid.max - grid.min)))

    # print(axis$path)
  # (d) Create file containing axis labels + associated plotting coordinates
  # Labels
  axis$label <- data.frame(
    text = axis.labels,
    x = NA,
    y = NA
  )
  # print(axis$label)
  # axis label coordinates
  n.vars <- length(var.names)
  angles <- seq(from = 0, to = 2 * pi, by = (2 * pi) / n.vars)
  axis$label$x <- sapply(1:n.vars, function(i, x) {
    ((grid.max + abs(centre.y)) * axis.label.offset) * sin(angles[i])
  })
  axis$label$y <- sapply(1:n.vars, function(i, x) {
    ((grid.max + abs(centre.y)) * axis.label.offset) * cos(angles[i])
  })
  # print(axis$label)
  # (e) Create Circular grid-lines + labels
  # caclulate the cooridinates required to plot circular grid-lines for three user-specified
  # y-axis values: min, mid and max [grid.min; grid.mid; grid.max]
  gridline <- NULL
  #gridline$min$path <- funcCircleCoords(c(0, 0), grid.min + abs(centre.y), npoints = 360)
  # gridline$mid.1$path <- funcCircleCoords(c(0, 0), grid.mid.1 + abs(centre.y), npoints = 360)
  # gridline$mid.2$path <- funcCircleCoords(c(0, 0), grid.mid.2 + abs(centre.y), npoints = 360)
  gridline$max$path <- funcCircleCoords(c(0, 0), grid.max + abs(centre.y), npoints = 360)
  # print(head(gridline$max$path))
  # gridline labels
  # gridline$min$label <- data.frame(
  #   x = gridline.label.offset, y = grid.min + abs(centre.y),
  #   text = as.character(grid.min)
  # )
  # gridline$max$label <- data.frame(
  #   x = gridline.label.offset, y = grid.max + abs(centre.y),
  #   text = as.character(grid.max)
  # )
  # gridline$mid.1$label <- data.frame(
  #   x = gridline.label.offset, y = grid.mid.1 + abs(centre.y),
  #   text = as.character(grid.mid.1)
  # )

  # gridline$mid.2$label <- data.frame(
  #   x = gridline.label.offset, y = grid.mid.2 + abs(centre.y),
  #   text = as.character(grid.mid.2)
  # )
  # print(gridline$min$label)
  # print(gridline$max$label)
  # print(gridline$mid$label)
  ### Start building up the radar plot

  # Declare 'theme_clear', with or without a plot legend as required by user
  # [default = no legend if only 1 group [path] being plotted]
  theme_clear <- theme_bw(base_size = base.size) +
    theme(
      axis.text.y = element_blank(),
      #plot.margin=grid::unit(c(-80,-80,-80,-80), "mm"),
      axis.text.x = element_blank(),
      axis.ticks = element_blank(),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      panel.border = element_blank(),
      legend.key = element_rect(linetype = "blank")
    )

  legend.position <- "none"

  # Base-layer = axis labels + plot extent
  # [need to declare plot extent as well, since the axis labels don't always
  # fit within the plot area automatically calculated by ggplot, even if all
  # included in first plot; and in any case the strategy followed here is to first
  # plot right-justified labels for axis labels to left of Y axis for x< (-x.centre.range)],
  # then centred labels for axis labels almost immediately above/below x= 0
  # [abs(x) < x.centre.range]; then left-justified axis labels to right of Y axis [x>0].
  # This building up the plot in layers doesn't allow ggplot to correctly
  # identify plot extent when plotting first (base) layer]

  # base layer = axis labels for axes to left of central y-axis [x< -(x.centre.range)]
  base <- ggplot(axis$label) +
    xlab(NULL) +
    ylab(NULL) +
    coord_equal() +
    geom_text(
      data = subset(axis$label, axis$label$x < (-x.centre.range)),
      aes(x = .data[["x"]]*1.03, y = .data[["y"]]*1.03, label = text),
      size = axis.label.size, hjust = 1, family = font.radar
    ) +
    scale_x_continuous(limits = c(-1.5 * plot.extent.x, 1.5 * plot.extent.x)) +
    scale_y_continuous(limits = c(-plot.extent.y, plot.extent.y))

  # ... + circular grid-lines at 'min', 'mid' and 'max' y-axis values
  # base <- base + geom_path(
  #   data = gridline$min$path, aes(x = x, y = y),
  #   lty = gridline.min.linetype, colour = gridline.min.colour, linewidth = grid.line.width
  # )
  # base <- base + geom_path(
  #   data = gridline$mid.1$path, aes(x = x, y = y),
  #   lty = gridline.mid.1.linetype, colour = gridline.mid.1.colour, linewidth = grid.line.width
  # )
  # base <- base + geom_path(
  #   data = gridline$mid.2$path, aes(x = x, y = y),
  #   lty = gridline.mid.2.linetype, colour = gridline.mid.2.colour, linewidth = grid.line.width
  # )
  # base <- base + geom_path(
  #   data = gridline$max$path, aes(x = x, y = y),
  #   lty = gridline.max.linetype, colour = gridline.max.colour, linewidth = grid.line.width
  # )

  # + axis labels for any vertical axes [abs(x)<=x.centre.range]
  base <- base + geom_text(
    data = subset(axis$label, abs(axis$label$x) <= x.centre.range),
    aes(x = .data[["x"]]*1.03, y = .data[["y"]]*1.03, label = text),
    size = axis.label.size, hjust = 0.5, family = font.radar
  )
  # + axis labels for any vertical axes [x>x.centre.range]
  base <- base + geom_text(
    data = subset(axis$label, axis$label$x > x.centre.range),
    aes(x = .data[["x"]]*1.03, y = .data[["y"]]*1.03, label = text),
    size = axis.label.size, hjust = 0, family = font.radar
  )
  # + theme_clear [to remove grey plot background, grid lines, axis tick marks and axis text]
  base <- base + theme_clear
  #  + background circle against which to plot radar data
  base <- base + geom_polygon(
    data = group$path[group$path$Group.1==4,], aes(.data[["x"]], .data[["y"]]),
    fill = background.circle.colour.1,
    alpha = 1
  )

  base <- base + geom_polygon(
    data = group$path[group$path$Group.1==2,], aes(.data[["x"]], .data[["y"]]),
    fill = background.circle.colour.2,
    alpha = 1
  )

  base <- base + geom_polygon(
    data = group$path[group$path$Group.1==1,], aes(.data[["x"]], .data[["y"]]),
    fill = background.circle.colour.1,
    alpha = 1
  )

  # + radial axes
  base <- base + geom_path(
    data = axis$path,
    aes(x = .data[["x"]], y = .data[["y"]], group = .data[["axis.no"]]),
    linewidth = axis.line.width,
    colour = axis.line.colour
  )

  theGroupName <- names(group$path[1])

  # ... + group (cluster) 'paths'
  # base <- base + geom_path(
  #   data = group$path, aes(x = .data[["x"]], y = .data[["y"]], group = theGroupName, colour = theGroupName),
  #   size = group.line.width
  # )
  if (length(line.alpha) == 1) {
    base <- base + geom_path(data = group$path[group$path$linetype==1,],
                             aes(x = .data[["x"]], y = .data[["y"]],
                                 group = .data[[theGroupName]],
                                 # shape = .data[["shapenum"]],
                                 colour = .data[[theGroupName]]),
                             linetype = "solid",
                             linewidth = group.line.width*1.2, alpha = line.alpha)+
     geom_path(data = group$path[group$path$linetype==2,],
                  aes(x = .data[["x"]], y = .data[["y"]],
                      group = .data[[theGroupName]],
                      # shape = .data[["shapenum"]],
                      colour = .data[[theGroupName]]),
                  linetype = "dashed",
                  linewidth = group.line.width, alpha = line.alpha)+
       geom_path(data = group$path[group$path$linetype==3,],
                  aes(x = .data[["x"]], y = .data[["y"]],
                      group = .data[[theGroupName]],
                      # shape = .data[["shapenum"]],
                      colour = .data[[theGroupName]]),
                  linetype = "blank",
                  linewidth = group.line.width, alpha = line.alpha)
  } else {
    # Assuming line.alpha is a vector with the same length as the number of groups
    # This will apply different alpha values to each line
    base <- base + geom_path(data = group$path,
                             aes(x = .data[["x"]], y = .data[["y"]],
                                 group = .data[[theGroupName]],
                                 colour = .data[[theGroupName]]),
                             #linetype = "solid",
                             linewidth = group.line.width) +
      scale_alpha_manual(values = line.alpha)
  }

  # ... + group points (cluster data)
  # Modify point drawing logic based on draw.points
  if (draw.points) {
    # Check if point.alpha is a vector or single value
    if (length(point.alpha) == 1) {
      base <- base +         geom_point(data = group$path[
        group$path$shapenum==19&group$path$datatype==1,],
        aes(x = .data[["x"]],
            y = .data[["y"]],
            #linetype = "dotted",
            group = .data[[theGroupName]],
            colour = .data[[theGroupName]]),
        shape = 18,
        size = group.outlier.point.size,
        alpha = point.alpha)+
        geom_point(data = group$path[
          group$path$shapenum==1&group$path$datatype==1,],
                   aes(x = .data[["x"]],
                       y = .data[["y"]],
                       #linetype = "dotted",
                       group = .data[[theGroupName]],
                       colour = .data[[theGroupName]]),
                   shape = 19,
                   size = group.point.size,
                   alpha = point.alpha)+
        geom_point(data = group$path[
          group$path$datatype==2,],
          aes(x = .data[["x"]],
              y = .data[["y"]],
              #linetype = "dotted",
              group = .data[[theGroupName]],
              colour = .data[[theGroupName]]),
          shape = 15,
          size = group.point.size*0.8,
          alpha = point.alpha)+
        geom_label_repel(data = group$path[group$path$datatype==1&
                                      group$path$shapenum==19,],
                  fontface = "bold",
                  aes(x = .data[["x"]], y = .data[["y"]],
                      label = paste0("Outlier:\n",.data[["label"]])),
                  fill = "grey60",
                  force = 0,
                  segment.colour = "black",
                  segment.size = outlier.label.segment.size,
                  label.padding = outlier.label.padding,
                  label.size = outlier.label.size,
                  size = outlier.text.size,
                  nudge_x = label.out.nudge.x,
                  nudge_y = label.out.nudge.y
                  )+
        geom_label_repel(data = group$path[group$path$datatype==1&
                                      group$path$shapenum==1,],
                  fontface = "bold",
                  aes(x = .data[["x"]], y = .data[["y"]],
                      label = .data[["label"]]),
                  force = 0,
                  #segment.colour = "black",
                  #segment.size = 4,
                  label.padding = data.label.padding,
                  label.size = data.label.size,
                  size = data.text.size,
                  nudge_x = label.data.nudge.x,
                  nudge_y = label.data.nudge.y
        )+
        geom_text(data = group$path[group$path$datatype==2,],
                  # #fontface = "bold",
                  aes(x = .data[["x"]], y = .data[["y"]],
                      label = .data[["label"]]),
                  fontface = "bold",
                  size = 5,
                  nudge_x = label.cutoff.nudge.x,
                  nudge_y = label.cutoff.nudge.y
                  )

    } else {
      # Assuming point.alpha is a vector with the same length as the number of groups
      # This will apply different alpha values to each group
      base <- base + geom_point(data = group$path, fontface = "bold", aes(x = .data[["x"]], y = .data[["y"]], group = .data[[theGroupName]], colour = .data[[theGroupName]]), size = group.point.size) +
        scale_alpha_manual(values = point.alpha) +
        geom_text(data = group$path, fontface = "bold",
                  aes(x = .data[["x"]], y = .data[["y"]],
                      label = .data[["label"]]), size = label.data.size,
                  nudge_x = label.data.nudge.x,
                  nudge_y = label.data.nudge.y)
    }
  }

  # ... + group (cluster) fills
  if (fill == TRUE) {
    base <- base + geom_polygon(data = group$path, aes(x = .data[["x"]], y = .data[["y"]], group = .data[[theGroupName]], fill = .data[[theGroupName]]), alpha = fill.alpha)
  }


  # ... + amend Legend title
  if (plot.legend == TRUE) base <- base + labs(colour = legend.title, size = legend.text.size)

  # ... + grid-line labels (max; mid; min)
  # if (label.gridline.min == TRUE) {
  #   base <- base + geom_text(aes(x = x, y = y, label = values.radar[1]), data = gridline$min$label, size = grid.label.size, nudge_x  = label.cutoff.nudge.x, nudge_y = label.cutoff.nudge.y, family = font.radar)
  # }
  # if (label.gridline.mid.1 == TRUE) {
  #   base <- base + geom_text(aes(x = x, y = y, label = values.radar[2]), data = gridline$mid.1$label, size = grid.label.size, nudge_x  = label.cutoff.nudge.x, nudge_y = label.cutoff.nudge.y,  family = font.radar)
  # }
  # if (label.gridline.mid.2 == TRUE) {
  #   base <- base + geom_text(aes(x = x, y = y, label = values.radar[3]), data = gridline$mid.2$label, size = grid.label.size, nudge_x  = label.cutoff.nudge.x, nudge_y = label.cutoff.nudge.y,  family = font.radar)
  # }
  # if (label.gridline.max == TRUE) {
  #   base <- base + geom_text(aes(x = x, y = y, label = values.radar[4]), data = gridline$max$label, size = grid.label.size, nudge_x  = label.cutoff.nudge.x, nudge_y = label.cutoff.nudge.y,  family = font.radar)
  # }
  # ... + centre.y label if required [i.e. value of y at centre of plot circle]

  if (!is.null(group.colours)) {
    colour_values <- rep(group.colours, length(unique(plot.data[, 1])) / length(group.colours))
  } else {
    colour_values <- generate_color_values(length(unique(plot.data[, 1])))
  }

  base <- base +
    theme(
      legend.key.width = unit(3, "line"),
      text = element_text(
        size = 20,
        family = font.radar
      )
    ) +
    theme(legend.text = element_text(size = legend.text.size), legend.position = legend.position) +
    theme(legend.key.height = unit(2, "line")) +
    scale_colour_manual(values = colour_values) +
    theme(text = element_text(family = font.radar)) +
    theme(legend.title = element_blank())


  if (isTRUE(fill)) {
    base <- base +
      scale_fill_manual(values = colour_values, guide = "none")
  }

  if (legend.title != "") {
    base <- base + theme(legend.title = element_text())
  }

  if (plot.title != "") {
    base <- base + ggtitle(plot.title)
  }

  return(base)
}
