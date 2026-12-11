
#' Implement the GPS approach
#'
#' Generate the multivariate GPS plot for outlier detection.
#'
#' @param data.GPS The input data with row for variables and column for samples.
#' @param n.itt.GPS The number of simulations to compute the cutoff for outlier detection.
#' @param alpha.vec.GPS The vector of alpha for all m variables.
#' @param subj.id.GPS The index of sample to generate the plot.
#' @param plot.min.GPS The minimum value in the center of the plot.
#' @param plot.max.GPS The max value at the edge of the plot.
#' @param var.label.vec.GPS The vector of labels for all m variables.
#' @param label.cutoff.nudge.x.GPS The shift parameter of x-axis for the numerical label.
#' @param label.cutoff.nudge.y.GPS The shift parameter of y-axis for the numerical label.
#' @param label.data.nudge.x.GPS The shift parameter of x-axis for the non-outlier data.
#' @param label.data.nudge.y.GPS The shift parameter of y-axis for the non-outlier data.
#' @param label.out.nudge.x.GPS The shift parameter of x-axis for the outlier data.
#' @param label.out.nudge.y.GPS The shift parameter of y-axis for the outlier data.
#' @param axis.label.size.GPS The font size of variable label.
#' @param axis.line.colour.GPS The color of the axis line.
#' @param axis.line.width.GPS The line width of the axis line.
#' @param group.line.width.GPS The width of the line connecting data.
#' @param group.point.size.GPS The size of the non-outlier data point.
#' @param group.outlier.point.size.GPS The size of the outlier data point.
#' @param group.colours.GPS The color for data points and lines.
#' @param outlier.label.segment.size.GPS The label segment width for outlier.
#' @param outlier.label.padding.GPS The label padding size for outlier.
#' @param outlier.label.size.GPS The label box size for outlier.
#' @param outlier.text.size.GPS The label text size for outlier.
#' @param data.label.padding.GPS The label padding size for non-outlier data.
#' @param data.label.size.GPS The label box size for non-outlier data.
#' @param data.text.size.GPS The label text size for non-outlier.
#' @param background.circle.colour.1.GPS The color of the two outlier detection zones.
#' @param background.circle.colour.2.GPS The color of inner zone.
#' @return A ggplot2 object for outlier detection.
#'
#' @import ggplot2
#' @import ggrepel
#' @import forcats
#' @import RColorBrewer
#' @import graphics
#'
#' @export
#'
#' @examples
#'
#' set.seed(2)
#' data.mat = matrix(rnorm(5*30, mean = 2, sd = 1.5),
#'                  nrow = 5,
#'                  ncol = 30)
#' data.mat[2, 1] = 10
#'
#' GPS(data.GPS = data.mat,
#'    n.itt.GPS = 10^4,
#'    alpha.vec.GPS = rep(0.01, 5),
#'    subj.id.GPS = 1,
#'    plot.min.GPS = -9,
#'    plot.max.GPS = 9,
#'    var.label.vec.GPS = c("A", "B", "C", "D", "E"),
#'    label.cutoff.nudge.x.GPS = 0.8,
#'    label.cutoff.nudge.y.GPS = -1,
#'    label.data.nudge.x.GPS = 0,
#'    label.data.nudge.y.GPS = -1,
#'    label.out.nudge.x.GPS = 2,
#'    label.out.nudge.y.GPS = 9,
#'    axis.label.size.GPS = 6,
#'    axis.line.colour.GPS = "grey30",
#'    axis.line.width.GPS = 1,
#'    group.line.width.GPS = 1,
#'    group.point.size.GPS = 3,
#'    group.outlier.point.size.GPS = 6,
#'    group.colours.GPS = c( "black"),
#'    outlier.label.segment.size.GPS = 1,
#'    outlier.label.padding.GPS = 1,
#'    outlier.label.size.GPS = 2,
#'    outlier.text.size.GPS = 6,
#'    data.label.padding.GPS = 0.4,
#'    data.label.size.GPS = 1,
#'    data.text.size.GPS = 4,
#'    background.circle.colour.1.GPS = "grey60",
#'    background.circle.colour.2.GPS = "grey80"
#' )

GPS = function(
  data.GPS,
  n.itt.GPS,
  alpha.vec.GPS,
  subj.id.GPS,
  plot.min.GPS,
  plot.max.GPS,
  var.label.vec.GPS,
  label.cutoff.nudge.x.GPS = 0.8,
  label.cutoff.nudge.y.GPS = -1,
  label.data.nudge.x.GPS = 0,
  label.data.nudge.y.GPS = -1,
  label.out.nudge.x.GPS = 2,
  label.out.nudge.y.GPS = 9,
  axis.label.size.GPS = 6,
  axis.line.colour.GPS = "grey30",
  axis.line.width.GPS = 1,
  group.line.width.GPS = 1,
  group.point.size.GPS = 3,
  group.outlier.point.size.GPS = 5,
  group.colours.GPS = c( "black"),
  outlier.label.segment.size.GPS = 1,
  outlier.label.padding.GPS = 1,
  outlier.label.size.GPS = 2,
  outlier.text.size.GPS = 6,
  data.label.padding.GPS = 0.4,
  data.label.size.GPS = 1,
  data.text.size.GPS = 4,
  background.circle.colour.1.GPS = "grey60",
  background.circle.colour.2.GPS = "grey80"
  ){

  # data.GPS = data.mat
  # n.itt.GPS = n.itt
  # alpha.vec.GPS = c(0.1, 0.2, 0.3, 0.1, 0.4)

  m.GPS = dim(data.GPS)[1]
  n.GPS = dim(data.GPS)[2]

  cutoff.vec.GPS = rep(NA, m.GPS)

  for (m.itt in 1:m.GPS){
    cutoff.vec.GPS[m.itt] = new.cutoff.func(
      n.in = n.GPS,
      n.itt.in = n.itt.GPS,
      q.limit.in = alpha.vec.GPS[m.itt]
    )
  }

  outlier.mat = matrix(NA, nrow = m.GPS, ncol = n.GPS)
  data.plot = matrix(NA, nrow = 5, ncol = m.GPS)

  for (m.itt in 1:m.GPS){

    ## robust method
    q1.vec = stats::quantile(data.GPS[m.itt, ], 0.25, type = 2)
    q3.vec = stats::quantile(data.GPS[m.itt, ], 0.75, type = 2)
    mean.temp = (q1.vec + q3.vec) / 2
    sd.temp = (q3.vec - q1.vec) / 1.35

    # mean.temp = mean(data.GPS[m.itt, ])
    # sd.temp = stats::sd(data.GPS[m.itt, ])
    norm.temp = (data.GPS[m.itt, ] - mean.temp)/sd.temp
    outlier.cut.temp = cutoff.vec.GPS[m.itt]
    outlier.mat[m.itt, ] = (norm.temp>outlier.cut.temp)|(norm.temp<(-outlier.cut.temp))

    data.plot[1, m.itt] = -outlier.cut.temp
    data.plot[2, m.itt] = outlier.cut.temp
    data.plot[3, m.itt] = plot.min.GPS
    data.plot[4, m.itt] = plot.max.GPS

    data.plot[5, m.itt] = norm.temp[subj.id.GPS]
  }

  data.plot = data.frame(data.plot)
  data.plot$grp = c(1, 2, 3, 4, 0)
  data.plot.final = data.plot[,c(m.GPS+1, 1:m.GPS)]
  colnames(data.plot.final)[2:(m.GPS+1)] = var.label.vec.GPS

  print(ggradar.mod(plot.data = data.plot.final,
                    grid.min = plot.min.GPS,
                    grid.max = plot.max.GPS,
                    label.cutoff.nudge.x = label.cutoff.nudge.x.GPS,
                    label.cutoff.nudge.y = label.cutoff.nudge.y.GPS,
                    label.data.nudge.x = label.data.nudge.x.GPS,
                    label.data.nudge.y = label.data.nudge.y.GPS,
                    label.out.nudge.x = label.out.nudge.x.GPS,
                    label.out.nudge.y = label.out.nudge.y.GPS,
                    axis.label.size = axis.label.size.GPS,
                    axis.line.colour = axis.line.colour.GPS,
                    axis.line.width = axis.line.width.GPS,
                    group.line.width = group.line.width.GPS,
                    group.point.size = group.point.size.GPS,
                    group.outlier.point.size = group.outlier.point.size.GPS,
                    group.colours = group.colours.GPS,
                    outlier.label.segment.size = outlier.label.segment.size.GPS,
                    outlier.label.padding = outlier.label.padding.GPS,
                    outlier.label.size = outlier.label.size.GPS,
                    outlier.text.size = outlier.text.size.GPS,
                    data.label.padding = data.label.padding.GPS,
                    data.label.size = data.label.size.GPS,
                    data.text.size = data.text.size.GPS,
                    background.circle.colour.1 = background.circle.colour.1.GPS,
                    background.circle.colour.2 = background.circle.colour.2.GPS

  ) )

}
