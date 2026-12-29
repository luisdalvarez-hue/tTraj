# tTraj | Single-cell trajectories with simulated data
# Place tTraj-cells.csv in the working directory. This example uses base R.
cells <- read.csv("tTraj-cells.csv", stringsAsFactors = FALSE)
stopifnot(!anyDuplicated(cells$cell_id),
          all(is.finite(cells$pseudotime)),
          all(cells$pseudotime >= 0 & cells$pseudotime <= 1))
print(head(cells))

# The simulated cells already have branch labels and pseudotime.
path <- subset(cells, branch %in% c("Root", "Branch A"))
path <- path[order(path$pseudotime), ]
print(range(path$pseudotime))

palette <- hcl.colors(101, "Viridis")
colors <- palette[1 + round(100 * path$pseudotime)]
plot(path$x, path$y, col = colors, pch = 16, cex = 0.5,
     xlab = "Component 1", ylab = "Component 2")
print(sessionInfo())
