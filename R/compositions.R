# Compositional data analysis helpers.
#
# References:
# Von Eynatten, H., Pawlowsky-Glahn, V., & Egozcue, J. J. (2002).
#   Understanding perturbation on the simplex: A simple method to better
#   visualize and interpret compositional data in ternary diagrams.
#   Mathematical Geology, 34(3), 249-257.
# Pawlowsky-Glahn, V., Egozcue, J. J., & Tolosana-Delgado, R. (2007). Lecture
#   Notes on Compositional Data Analysis.
#   https://dugi-doc.udg.edu/bitstream/handle/10256/297/CoDa-book.pdf

# Geometric mean of a numeric vector. The geometric mean can't deal with
# elements equal to 0, so `zero.rm = TRUE` drops them.
GeometricMean <- function(x, na.rm = TRUE, zero.rm = TRUE) {
  if (zero.rm) {
    x <- x[x != 0]
  }
  exp(mean(log(x), na.rm = na.rm))
}

# Centre of an n by m matrix of compositions: the closed vector of the
# column-wise geometric means.
Centre <- function(P) {
  g <- apply(P, MARGIN = 2, FUN = GeometricMean)
  g / sum(g)
}

# Perturb an n by m matrix of compositions by the composition `c`.
Pertube <- function(P, c = rep(1 / 3, 3)) {
  prop.table(t(t(P) * c), margin = 1)
}

# Raise an n by m matrix of compositions to the power `scale`.
PowerScale <- function(P, scale = 1) {
  prop.table(P^scale, margin = 1)
}
