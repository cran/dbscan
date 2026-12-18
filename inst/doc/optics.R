## ----setup, include=FALSE-----------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>",
  fig.width = 6,
  fig.height = 4
)
library(dbscan)

## ----data, fig.height=6-------------------------------------------------------
set.seed(2)
n <- 400
x <- cbind(
  x = runif(4, 0, 1) + rnorm(n, sd = 0.1),
  y = runif(4, 0, 1) + rnorm(n, sd = 0.1)
)

plot(x, asp = 1, col = 1:4, main = "Example data")

## ----fit----------------------------------------------------------------------
opt <- optics(x, minPts = 10)
opt

## ----inspect------------------------------------------------------------------
head(opt$order, 10)
head(opt$reachdist[opt$order], 10)

## ----reachability-------------------------------------------------------------
plot(opt)

## ----order, fig.height=6------------------------------------------------------
plot(x, col = "grey70", pch = 19, asp = 1, main = "OPTICS order")
lines(x[opt$order, ], col = "grey40")
points(x[opt$order[1], , drop = FALSE], pch = 19, col = 2)

## ----mst, fig.height=6--------------------------------------------------------

o <- mst_order(reachdist(x, minPts = 10))

plot(x, col = "gray", pch = 19, asp = 1, main = "MST")
segments(x[o$mst[, "from"], 1], x[o$mst[, "from"], 2],
          x[o$mst[, "to"], 1], x[o$mst[, "to"], 2])
text(x[o$order[1:5], ], labels = 1:5, pos = 3, col = "red")

## ----dendrogram---------------------------------------------------------------
dend <- as.dendrogram(opt)
plot(dend, leaflab = "none", ylab = "Reachability distance", main = "Dendrogram")

## ----reachability-dendrogram, fig.width=7, fig.height=6-----------------------
layout(matrix(1:2, 2))

# reachability plot
par(mar = c(0.5, 4, 3, 1))
plot(opt, xlim = c(0.5, length(opt$order) + 0.5), 
     xaxs = "i", xaxt = "n", xlab = "")

# upside-down dendrogram with the same x-range
par(mar = c(3, 4, 0.5, 1))
plot(as.dendrogram(opt), leaflab = "none",
     xlim = c(0.5, length(opt$order) + 0.5), 
     xaxs = "i",
     ylim = rev(range(opt$reachdist[is.finite(opt$reachdist)])), yaxs = "i",
     ylab = "Merge height", edgePar = list(lwd = 0.5))

## ----reset-layout, include=FALSE----------------------------------------------
layout(1)
par(mar = c(5, 4, 4, 2) + 0.1)

## ----extract-dbscan-----------------------------------------------------------
opt_db <- extractDBSCAN(opt, eps_cl = 0.065)
opt_db
plot(opt_db)

## ----plot-dbscan, fig.height=6------------------------------------------------
table(opt_db$cluster)

hullplot(
  x,
  opt_db,
  main = "Clusters extracted at eps_cl = 0.065"
)

## ----recut--------------------------------------------------------------------
opt_db_wide <- extractDBSCAN(opt, eps_cl = 0.07)
c(
  clusters = max(opt_db_wide$cluster),
  noise = sum(opt_db_wide$cluster == 0)
)

## ----extract-xi---------------------------------------------------------------
opt_xi <- extractXi(opt, xi = 0.05)
opt_xi
opt_xi$clusters_xi
plot(opt_xi)

## ----plot-xi, fig.height=6----------------------------------------------------
hullplot(x, opt_xi, main = "Optics Xi Clusters")

## ----minimum-xi---------------------------------------------------------------
opt_xi_min <- extractXi(opt, xi = 0.05, minimum = TRUE)
opt_xi_min
plot(opt_xi_min)

## ----minimum-xi_points, fig.height=6------------------------------------------
hullplot(x, opt_xi_min, main = "Optics Xi (minimal clusters)")

## ----predict------------------------------------------------------------------
new_points <- rbind(
  c(0.2, 0.3),
  c(0.8, 0.8),
  c(2.0, 2.0)
)

predict(opt_db, newdata = new_points, data = x)

## ----distance, eval=FALSE-----------------------------------------------------
# d <- dist(x, method = "manhattan")
# opt_manhattan <- optics(d, minPts = 10)
# plot(opt_manhattan)

