
<!-- README.md is generated from README.Rmd. Please edit that file -->

# GPSoutlier

<!-- badges: start -->
<!-- badges: end -->

The goal of GPSoutlier is to implement the method of multivariate
Graphical Platform with Simulation-Calibration (GPS) for outlier detection.

## Installation

``` r
library(devtools)
devtools::install_github("tian-yu-zhan/GPSoutlier")
```

## Example

This is a toy example of implementing GPS:

``` r
library(GPSoutlier)
library(ggplot2)
library(ggrepel)

set.seed(2)

data.mat = matrix(rnorm(5*30, mean = 2, sd = 1.5),
                  nrow = 5,
                  ncol = 30)
data.mat[2, 1] = 10

GPS(data.GPS = data.mat,
    n.itt.GPS = 10^4,
    alpha.vec.GPS = rep(0.01, 5),
    subj.id.GPS = 1,
    plot.min.GPS = -7,
    plot.max.GPS = 7,
    var.label.vec.GPS = c("A", "B", "C", "D", "E"),
    label.cutoff.nudge.x.GPS = -1,
    label.cutoff.nudge.y.GPS = 0,
    label.data.nudge.x.GPS = 0.8,
    label.data.nudge.y.GPS = 0,
    label.out.nudge.x.GPS = 2,
    label.out.nudge.y.GPS = 11,
    axis.label.size.GPS = 6,
    axis.line.colour.GPS = "grey30",
    axis.line.width.GPS = 1,
    group.line.width.GPS = 1,
    group.point.size.GPS = 3,
    group.outlier.point.size.GPS = 6,
    group.colours.GPS = c( "black"),
    outlier.label.segment.size.GPS = 1,
    outlier.label.padding.GPS = 0.5,
    outlier.label.size.GPS = 2,
    outlier.text.size.GPS = 6,
    data.label.padding.GPS = 0.2,
    data.label.size.GPS = 1,
    data.text.size.GPS = 4,
    background.circle.colour.1.GPS = "grey60",
    background.circle.colour.2.GPS = "grey80"
)
```

<img src="man/figures/README-example-1.png" width="100%" />
