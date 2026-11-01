recluster.col.palette <- function(mat, palette, st = TRUE) {

  normalizza <- function(x) {
    if (max(x) == min(x)) return(rep(0.5, length(x)))
    (x - min(x)) / (max(x) - min(x))
  }

  x <- normalizza(mat[, 1])
  y <- normalizza(mat[, 2])

  righe <- round(x * (nrow(palette$red) - 1)) + 1
  colonne <- round(y * (ncol(palette$red) - 1)) + 1
  indici <- cbind(righe, colonne)

  colour <- cbind(
    x, y,
    palette$red[indici],
    palette$green[indici],
    palette$blue[indici]
  )

  if (!st) colour[, 1:2] <- as.matrix(mat[, 1:2])

  rownames(colour) <- rownames(mat)
  colour
}
