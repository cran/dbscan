## ----setup, include=FALSE-----------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>",
  fig.width = 6,
  fig.height = 4
)
library(dbscan)

## ----data, fig.height = 6, fig.width=5----------------------------------------
set.seed(4)

regular <- rbind(
  cbind(rnorm(150, -1, 0.30), rnorm(150, 0, 0.30)),
  cbind(rnorm(150,  2, 0.65), rnorm(150, 0, 0.65))
)
outliers <- rbind(
  c(-3.0,  2.4), c( 0.0,  2.9), c(4.5,  2.7), c(5.0,  0.0),
  c(-3.1, -2.3), c(-0.1, -2.8), c(2.3, -3.1), c(4.6, -2.4)
)
x <- rbind(regular, outliers)
known_outlier <- seq_len(nrow(x)) > nrow(regular)

plot(
  x,
  pch = ifelse(known_outlier, 4, 19),
  col = ifelse(known_outlier, "red3", "grey35"),
  asp = 1,
  xlab = "x1", ylab = "x2",
  main = "Example data"
)

## ----helper-------------------------------------------------------------------
plot_scores <- function(x, score, n = 8, ...) {
  top <- order(score, decreasing = TRUE)[seq_len(n)]

  # scale between the median and the n-th largest score
  lo <- median(score)
  hi <- score[top[n]]
  scaled <- if (hi > lo) pmin(pmax((score - lo) / (hi - lo), 0), 1) else 0 * score
  size <- 0.4 + 2.6 * scaled^2

  plot(x, pch = 19, col = "grey65",
       xlab = "x1", ylab = "x2", ...)
  points(x, pch = 1, col = "red3", cex = size, lwd = 1.5)
  text(x[top, , drop = FALSE], labels = top, pos = 3, cex = 0.7)
  invisible(top)
}

## ----density-scale------------------------------------------------------------
kNNdistplot(x, minPts = 5)
abline(h = 0.6, col = "red3", lty = 2)

## ----point-density, fig.height = 6, fig.width=5-------------------------------
frequency <- pointdensity(x, eps = 0.7, type = "frequency")
summary(frequency)

# Reverse the sign so that larger values consistently mean more unusual.
density_score <- -frequency
plot_scores(x, density_score, main = "Low fixed-radius density", asp = 1)

## ----lof, fig.height = 6, fig.width=5-----------------------------------------
lof_score <- lof(x, minPts = 5)
summary(lof_score)
plot_scores(x, lof_score, main = "Local Outlier Factor (minPts = 5)", asp = 1)

## -----------------------------------------------------------------------------
which(lof_score> 2)

## ----glosh, fig.height = 6, fig.width=5---------------------------------------
glosh_score <- glosh(x, k = 5)
summary(glosh_score)
plot_scores(x, glosh_score, main = "GLOSH (k = 5)")

## ----glosh-hclust, fig.height = 6, fig.width=5--------------------------------
hc <- hclust(dist(x), method = "single")
glosh_from_hierarchy <- glosh(hc, k = 5)
summary(glosh_from_hierarchy)
plot_scores(x, glosh_from_hierarchy, main = "GLOSH (single-link HC, k = 5)")

## ----candidates---------------------------------------------------------------
top_n <- function(score, n)
  order(score, decreasing = TRUE)[seq_len(n)]

candidates <- data.frame(
  pointdensity = top_n(density_score, 8),
  LOF = top_n(lof_score, 8),
  GLOSH = top_n(glosh_score, 8)
)
candidates

# Evaluation is possible because this simulated example has labels.
sapply(candidates, function(i) sum(known_outlier[i]))

## ----dbscan-noise, fig.height = 6, fig.width=5--------------------------------
db <- dbscan(x, eps = 0.7, minPts = 5, borderPoints = TRUE)
table(noise = db$cluster == 0, known_outlier)

plot(
  x,
  col = db$cluster + 1L,
  pch = ifelse(db$cluster == 0, 4, 19),
  asp = 1,
  xlab = "x1", ylab = "x2",
  main = "DBSCAN noise points"
)

which(db$cluster == 0)

