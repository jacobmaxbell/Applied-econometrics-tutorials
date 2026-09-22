# =============================================================================
# Project 1: A normal-form game toolkit in R
# Covers: strict dominance (IESDS), pure-strategy Nash equilibrium,
#         mixed-strategy Nash equilibrium (2x2), best-response plots
# Application: penalty kicks as a mixed-strategy game
# =============================================================================

# ---- 0. Packages -------------------------------------------------------------
# Install only the packages you don't already have, then load them.
pkgs <- c("tidyverse", "here")
new_pkgs <- pkgs[!pkgs %in% installed.packages()[, "Package"]]
if (length(new_pkgs) > 0) install.packages(new_pkgs)

library(tidyverse)   # dplyr, tibble, ggplot2, etc.

# ---- 1. Representing a game ---------------------------------------------------
# A two-player normal-form game is just two payoff matrices of the same size:
#   A[i, j] = Row player's payoff when Row plays i and Column plays j
#   B[i, j] = Column player's payoff in that same cell
make_game <- function(A, B, row_names, col_names) {
  stopifnot(all(dim(A) == dim(B)))                 # sanity check
  dimnames(A) <- list(row_names, col_names)
  dimnames(B) <- list(row_names, col_names)
  list(A = A, B = B)
}

# Prisoner's dilemma (payoffs = minus years in prison)
pd <- make_game(
  A = matrix(c(-1, -10,
                0,  -5), nrow = 2, byrow = TRUE),
  B = matrix(c(-1,   0,
              -10,  -5), nrow = 2, byrow = TRUE),
  row_names = c("Quiet", "Confess"),
  col_names = c("Quiet", "Confess")
)

# ---- 2. Pure-strategy Nash equilibria ----------------------------------------
# A cell is a Nash equilibrium if it is a best response for BOTH players:
#   Row's payoff is the max of its column in A
#   Column's payoff is the max of its row in B
pure_nash <- function(g) {
  A <- g$A; B <- g$B
  row_br <- A == matrix(apply(A, 2, max), nrow(A), ncol(A), byrow = TRUE)
  col_br <- B == matrix(apply(B, 1, max), nrow(B), ncol(B))
  idx <- which(row_br & col_br, arr.ind = TRUE)
  tibble(
    row        = rownames(A)[idx[, 1]],
    col        = colnames(A)[idx[, 2]],
    payoff_row = A[idx],
    payoff_col = B[idx]
  )
}

pure_nash(pd)   # -> (Confess, Confess)

# ---- 3. Iterated elimination of strictly dominated strategies ----------------
# Strategy i is strictly dominated if some other strategy k does strictly
# better against EVERY opponent strategy. Delete it, repeat until nothing changes.
iesds <- function(g) {
  A <- g$A; B <- g$B
  repeat {
    removed <- FALSE

    for (i in rownames(A)) {                        # Row player's strategies
      others <- setdiff(rownames(A), i)
      if (any(vapply(others, function(k) all(A[k, ] > A[i, ]), logical(1)))) {
        A <- A[rownames(A) != i, , drop = FALSE]
        B <- B[rownames(B) != i, , drop = FALSE]
        removed <- TRUE
        break
      }
    }

    for (j in colnames(B)) {                        # Column player's strategies
      others <- setdiff(colnames(B), j)
      if (any(vapply(others, function(k) all(B[, k] > B[, j]), logical(1)))) {
        A <- A[, colnames(A) != j, drop = FALSE]
        B <- B[, colnames(B) != j, drop = FALSE]
        removed <- TRUE
        break
      }
    }

    if (!removed) break
  }
  list(A = A, B = B)
}

iesds(pd)       # only Confess survives for both players

# ---- 4. Mixed-strategy Nash equilibrium in a 2x2 game ------------------------
# Each player mixes so as to make the OTHER player indifferent.
#   p = Pr(Row plays row 1)    chosen so Column is indifferent between columns
#   q = Pr(Column plays col 1) chosen so Row is indifferent between rows
mixed_nash_2x2 <- function(g) {
  A <- g$A; B <- g$B
  p <- (B[2, 2] - B[2, 1]) / (B[1, 1] - B[2, 1] - B[1, 2] + B[2, 2])
  q <- (A[2, 2] - A[1, 2]) / (A[1, 1] - A[1, 2] - A[2, 1] + A[2, 2])
  valid <- is.finite(p) && is.finite(q) && p > 0 && p < 1 && q > 0 && q < 1
  if (!valid) message("No fully mixed equilibrium (check pure equilibria).")

  # Expected payoffs at the equilibrium
  probs_row <- c(p, 1 - p); probs_col <- c(q, 1 - q)
  tibble(
    p_row_first = p, q_col_first = q,
    eu_row = as.numeric(t(probs_row) %*% A %*% probs_col),
    eu_col = as.numeric(t(probs_row) %*% B %*% probs_col),
    valid  = valid
  )
}

# ---- 5. Application: penalty kicks -------------------------------------------
# Kicker (Row) and goalkeeper (Column) each choose the kicker's Natural or
# Non-natural side. Entries = probability of scoring.
# ILLUSTRATIVE numbers -- replace with the scoring rates reported in
# Palacios-Huerta (2003, Review of Economic Studies) for your write-up.
score <- matrix(c(0.58, 0.95,
                  0.93, 0.70), nrow = 2, byrow = TRUE)

penalty <- make_game(
  A = score,          # kicker wants to score
  B = 1 - score,      # keeper wants to save (constant-sum game)
  row_names = c("Kick_Natural", "Kick_NonNatural"),
  col_names = c("Dive_Natural", "Dive_NonNatural")
)

pure_nash(penalty)        # empty tibble: no pure equilibrium
mixed_nash_2x2(penalty)   # predicted mixing probabilities

# ---- 6. Best-response plot ---------------------------------------------------
# Row's best response as a function of q, Column's as a function of p.
# The equilibrium is where the two curves cross.
br_plot <- function(g, title = "Best responses") {
  A <- g$A; B <- g$B
  grid <- seq(0, 1, by = 0.001)

  # Row's gain from row 1 over row 2, given q
  row_gain <- grid * (A[1, 1] - A[2, 1]) + (1 - grid) * (A[1, 2] - A[2, 2])
  # Column's gain from col 1 over col 2, given p
  col_gain <- grid * (B[1, 1] - B[1, 2]) + (1 - grid) * (B[2, 1] - B[2, 2])

  br <- bind_rows(
    tibble(q = grid, p = as.numeric(row_gain > 0), player = "Row (kicker)"),
    tibble(p = grid, q = as.numeric(col_gain > 0), player = "Column (keeper)")
  )
  eq <- mixed_nash_2x2(g)

  ggplot(br, aes(x = q, y = p, colour = player)) +
    geom_path(linewidth = 1) +
    geom_point(data = eq, aes(x = q_col_first, y = p_row_first),
               inherit.aes = FALSE, size = 3) +
    labs(
      title  = title,
      x      = paste0("q = Pr(Column plays ", colnames(A)[1], ")"),
      y      = paste0("p = Pr(Row plays ", rownames(A)[1], ")"),
      colour = NULL
    ) +
    coord_equal() +
    theme_minimal()
}

br_plot(penalty, "Penalty kicks: best responses and mixed equilibrium")