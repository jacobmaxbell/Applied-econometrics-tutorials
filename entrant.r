# =============================================================================
# Project 2: The Entry Game (extensive form)
#   Part 1  Represent a game tree in R
#   Part 2  Solve it by backward induction -> subgame perfect NE (SPNE)
#   Part 3  Convert to normal form -> find ALL Nash equilibria,
#           showing (Out, Fight) is an NE built on an incredible threat
#   Part 4  Imperfect information: when subgame perfection can't help
#   Part 5  Economic microfoundations: payoffs from Cournot competition
#   Part 6  Commitment and entry deterrence (limit quantity)
# =============================================================================

# ---- 0. Packages -------------------------------------------------------------
pkgs <- c("tidyverse")
new_pkgs <- pkgs[!pkgs %in% installed.packages()[, "Package"]]
if (length(new_pkgs) > 0) {
  install.packages(new_pkgs)
}
library(tidyverse)

# ---- 1. Representing a game tree ---------------------------------------------
# A tree is a nested list. Two building blocks:
#   terminal(): an end node holding a named payoff vector
#   decision(): a node where `player` chooses among named `actions` (subtrees)
# `id` labels the INFORMATION SET. Nodes sharing an id are indistinguishable
# to the player who moves there (used in Part 4).
terminal <- function(...) list(type = "terminal", payoff = c(...))
decision <- function(id, player, ...) {
  list(type = "decision", id = id, player = player, actions = list(...))
}

# The entry game from the slides: Adam (entrant) moves first, Bob (incumbent)
# responds. Payoffs are (Adam, Bob).
entry_game <- decision(
  "x0",
  "Adam",
  Out = terminal(Adam = 1, Bob = 3),
  In = decision(
    "x1",
    "Bob",
    Fight = terminal(Adam = 0, Bob = 0),
    Accommodate = terminal(Adam = 2, Bob = 2)
  )
)

# ---- 2. Backward induction ---------------------------------------------------
# Recursive idea: to solve a node, first solve every child subtree, then let
# the player at this node pick the action whose solved payoff is highest for
# them. The recursion bottoms out at terminal nodes.
# Returns:
#   payoff  the equilibrium payoff vector
#   path    the actions actually played (equilibrium path)
#   plan    the action chosen at EVERY decision node, including off-path ones.
#           A strategy must say what you'd do everywhere, so this is the SPNE.
backward_induction <- function(node) {
  if (node$type == "terminal") {
    return(list(
      payoff = node$payoff,
      path = character(0),
      plan = tibble(
        node = character(),
        player = character(),
        action = character()
      )
    ))
  }
  solved <- map(node$actions, backward_induction) # solve each subtree
  values <- map_dbl(solved, ~ .x$payoff[[node$player]]) # mover's payoff from each
  best <- names(values)[which.max(values)] # ties -> first action

  node_id <- node$id
  node_player <- node$player
  list(
    payoff = solved[[best]]$payoff,
    path = c(best, solved[[best]]$path),
    plan = bind_rows(
      tibble(node = node_id, player = node_player, action = best),
      bind_rows(map(solved, "plan"))
    )
  )
}

# List every decision node (one row per node, info-set id may repeat)
decision_nodes <- function(node) {
  if (node$type == "terminal") {
    return(tibble())
  }
  bind_rows(
    tibble(
      id = node$id,
      player = node$player,
      actions = list(names(node$actions))
    ),
    bind_rows(map(node$actions, decision_nodes))
  )
}

# Safe wrapper: backward induction is only valid with PERFECT information
# (every information set is a single node, i.e. no repeated ids).
spne <- function(tree) {
  ids <- decision_nodes(tree)$id
  if (anyDuplicated(ids)) {
    stop(
      "Imperfect information: backward induction does not apply. ",
      "Use the normal form (Part 4)."
    )
  }
  backward_induction(tree)
}

sol <- spne(entry_game)
sol$path # "In" "Accommodate"
sol$payoff # Adam 2, Bob 2
sol$plan # full strategy profile

# ---- 2b. Drawing the tree ----------------------------------------------------
# Layout: leaves spaced 1 unit apart left-to-right, each parent sits at the
# mean x of its children, depth gives y. `<<-` updates variables in the
# enclosing function from inside the recursive helper.
layout_tree <- function(tree) {
  nodes <- tibble()
  edges <- tibble()
  leaf_x <- 0
  counter <- 0

  visit <- function(node, depth) {
    counter <<- counter + 1
    key <- counter
    if (node$type == "terminal") {
      leaf_x <<- leaf_x + 1
      x <- leaf_x
      label <- paste0("(", paste(node$payoff, collapse = ", "), ")")
      info <- NA_character_
    } else {
      child_x <- c()
      for (a in names(node$actions)) {
        res <- visit(node$actions[[a]], depth + 1)
        edges <<- bind_rows(
          edges,
          tibble(from = key, to = res$key, action = a, node_id = node$id)
        )
        child_x <- c(child_x, res$x)
      }
      x <- mean(child_x)
      label <- node$player
      info <- node$id
    }
    nodes <<- bind_rows(
      nodes,
      tibble(
        key = key,
        x = x,
        y = -depth,
        label = label,
        terminal = node$type == "terminal",
        info = info
      )
    )
    list(key = key, x = x)
  }

  visit(tree, 0)
  edges <- edges |>
    left_join(select(nodes, key, x, y), by = c("from" = "key")) |>
    left_join(select(nodes, key, xend = x, yend = y), by = c("to" = "key"))
  list(nodes = nodes, edges = edges)
}

plot_tree <- function(tree, plan = NULL, title = NULL) {
  lay <- layout_tree(tree)
  e <- lay$edges
  # Highlight the actions chosen in the equilibrium plan (on and off path)
  e$chosen <- if (is.null(plan)) {
    FALSE
  } else {
    paste(e$node_id, e$action) %in% paste(plan$node, plan$action)
  }

  # Dashed line joining nodes in the same (non-singleton) information set
  info_sets <- lay$nodes |>
    filter(!terminal) |>
    group_by(info) |>
    filter(n() > 1) |>
    summarise(x = min(x), xend = max(x), y = first(y), .groups = "drop")

  ggplot() +
    geom_segment(
      data = e,
      aes(x, y, xend = xend, yend = yend, colour = chosen, linewidth = chosen)
    ) +
    geom_segment(
      data = info_sets,
      aes(x, y, xend = xend, yend = y),
      linetype = "dashed"
    ) +
    geom_label(
      data = e,
      aes((x + xend) / 2, (y + yend) / 2, label = action),
      size = 3
    ) +
    geom_point(data = filter(lay$nodes, !terminal), aes(x, y), size = 3) +
    geom_text(
      data = filter(lay$nodes, !terminal),
      aes(x, y, label = label),
      vjust = -1
    ) +
    geom_text(
      data = filter(lay$nodes, terminal),
      aes(x, y, label = label),
      vjust = 1.8
    ) +
    scale_colour_manual(
      values = c(`FALSE` = "grey60", `TRUE` = "firebrick"),
      guide = "none"
    ) +
    scale_linewidth_manual(
      values = c(`FALSE` = 0.6, `TRUE` = 1.6),
      guide = "none"
    ) +
    scale_y_continuous(expand = expansion(add = 0.5)) +
    labs(title = title) +
    theme_void()
}

plot_tree(entry_game, sol$plan, "Entry game: SPNE highlighted in red")

# ---- 3. Normal form and ALL Nash equilibria ----------------------------------
# A pure strategy = one action at each of a player's information sets.
# Enumerate every strategy for each player, play the tree for each pair,
# and record payoffs in two matrices (same format as Project 1).
play <- function(node, profile) {
  # profile: named vector id -> action
  while (node$type == "decision") {
    node <- node$actions[[profile[[node$id]]]]
  }
  node$payoff
}

to_normal_form <- function(tree, players) {
  info <- decision_nodes(tree) |> distinct(id, .keep_all = TRUE)
  strategies <- map(players, function(pl) {
    own <- filter(info, player == pl)
    expand.grid(set_names(own$actions, own$id), stringsAsFactors = FALSE)
  })
  labels <- map(strategies, ~ apply(.x, 1, paste, collapse = "-"))

  A <- B <- matrix(
    NA_real_,
    nrow(strategies[[1]]),
    nrow(strategies[[2]]),
    dimnames = list(labels[[1]], labels[[2]])
  )
  for (i in seq_len(nrow(strategies[[1]]))) {
    for (j in seq_len(nrow(strategies[[2]]))) {
      profile <- c(
        unlist(strategies[[1]][i, , drop = FALSE]),
        unlist(strategies[[2]][j, , drop = FALSE])
      )
      u <- play(tree, profile)
      A[i, j] <- u[[players[1]]]
      B[i, j] <- u[[players[2]]]
    }
  }
  list(A = A, B = B)
}

# Pure Nash equilibria (same function as Project 1)
pure_nash <- function(g) {
  A <- g$A
  B <- g$B
  row_br <- A == matrix(apply(A, 2, max), nrow(A), ncol(A), byrow = TRUE)
  col_br <- B == matrix(apply(B, 1, max), nrow(B), ncol(B))
  idx <- which(row_br & col_br, arr.ind = TRUE)
  tibble(
    row = rownames(A)[idx[, 1]],
    col = colnames(A)[idx[, 2]],
    payoff_row = A[idx],
    payoff_col = B[idx]
  )
}

nf <- to_normal_form(entry_game, c("Adam", "Bob"))
nf # matches the table on the "Incredible Threat" slide
pure_nash(nf) # TWO NE: (In, Accommodate) and (Out, Fight)
# Only (In, Accommodate) survives backward induction: Fight is never optimal
# once Adam has actually entered, so the threat is incredible.

# ---- 4. Imperfect information (slide p.86) -----------------------------------
# Adam can enter two ways; Bob can't tell which. Both of Bob's nodes share
# the id "h1", i.e. one information set, so Bob picks ONE action for both.
entry_game_2 <- decision(
  "x0",
  "Adam",
  Out = terminal(Adam = 1, Bob = 3),
  In1 = decision(
    "h1",
    "Bob",
    Fight = terminal(Adam = 0, Bob = 0),
    Accommodate = terminal(Adam = 2, Bob = 2)
  ),
  In2 = decision(
    "h1",
    "Bob",
    Fight = terminal(Adam = 0, Bob = 0),
    Accommodate = terminal(Adam = 2, Bob = 2)
  )
)

plot_tree(entry_game_2, title = "Entry game with an information set")
try(spne(entry_game_2)) # refuses: not perfect information
nf2 <- to_normal_form(entry_game_2, c("Adam", "Bob"))
pure_nash(nf2)
# (Out, Fight) is still an NE. The only subgame is the whole game (a subgame
# can't split an information set), so every NE is subgame perfect and the
# incredible threat can't be ruled out.

# ---- 5. Microfoundations: payoffs from Cournot competition --------------------
# Inverse demand P = a - bQ, both firms have marginal cost c, entrant pays a
# fixed entry cost `fc` (not called F, because F means FALSE in R).
#   Out:         incumbent is a monopolist,  profit (a-c)^2 / (4b)
#   Accommodate: Cournot duopoly,            each earns (a-c)^2 / (9b)
#   Fight:       price war drives P to c,    both earn 0 before entry costs
cournot_entry_game <- function(a, b, c, fc) {
  A <- a - c
  decision(
    "x0",
    "Entrant",
    Out = terminal(Entrant = 0, Incumbent = A^2 / (4 * b)),
    In = decision(
      "x1",
      "Incumbent",
      Fight = terminal(Entrant = -fc, Incumbent = 0),
      Accommodate = terminal(
        Entrant = A^2 / (9 * b) - fc,
        Incumbent = A^2 / (9 * b)
      )
    )
  )
}

spne(cournot_entry_game(a = 10, b = 1, c = 2, fc = 3))$path # enters
spne(cournot_entry_game(a = 10, b = 1, c = 2, fc = 9))$path # stays out

# Sweep the entry cost: entry happens iff (a-c)^2/(9b) > fc  (here 64/9 = 7.1)
entry_sweep <- tibble(fc = seq(0, 12, by = 0.1)) |>
  mutate(
    enters = map_lgl(
      fc,
      ~ spne(cournot_entry_game(10, 1, 2, .x))$path[1] == "In"
    )
  )

ggplot(entry_sweep, aes(fc, as.numeric(enters))) +
  geom_step(linewidth = 1) +
  geom_vline(xintercept = 64 / 9, linetype = "dashed") +
  labs(
    x = "Entry cost",
    y = "Entry (1 = yes)",
    title = "Threats to fight don't deter entry; only entry costs do"
  ) +
  theme_minimal()

# ---- 6. Commitment: deterring entry with a limit quantity --------------------
# Now the incumbent moves FIRST and commits to output q_I (e.g. by building
# capacity). The entrant sees q_I and best-responds if it enters:
#   q_E = (a - c - b q_I) / (2b),  profit_E = (a - c - b q_I)^2 / (4b) - fc
# Entry is unprofitable once q_I >= q_L = (a - c - 2 sqrt(b fc)) / b.
# The incumbent compares:
#   Blockaded:    monopoly output already deters entry (q_m >= q_L)
#   Deterred:     produce q_L, stay a monopolist at a lower price
#   Accommodated: act as Stackelberg leader, profit (a-c)^2 / (8b)
deterrence <- function(a, b, c, fc) {
  A <- a - c
  q_m <- A / (2 * b)
  pi_m <- A^2 / (4 * b)
  q_L <- max((A - 2 * sqrt(b * fc)) / b, 0)
  pi_deter <- (a - b * q_L - c) * q_L
  pi_stack <- A^2 / (8 * b)

  regime <- if (q_m >= q_L) {
    "Blockaded"
  } else if (pi_deter >= pi_stack) {
    "Deterred"
  } else {
    "Accommodated"
  }
  tibble(
    fc = fc,
    q_L = q_L,
    pi_deter = pi_deter,
    pi_stack = pi_stack,
    pi_monopoly = pi_m,
    regime = regime,
    incumbent_profit = switch(
      regime,
      Blockaded = pi_m,
      Deterred = pi_deter,
      Accommodated = pi_stack
    )
  )
}

det <- map_dfr(
  seq(0, 5, length.out = 500),
  ~ deterrence(a = 10, b = 1, c = 2, fc = .x)
)

det |> group_by(regime) |> summarise(from = min(fc), to = max(fc))
# Theory: deter for fc >= (a-c)^2 (1 - 1/sqrt(2))^2 / (16b) ~ 0.34
#         blockaded for fc >= (a-c)^2 / (16b)             = 4

ggplot(det, aes(fc, incumbent_profit)) +
  geom_line(
    aes(y = pi_stack, linetype = "Accommodate (Stackelberg)"),
    colour = "grey50"
  ) +
  geom_line(
    aes(y = pmin(pi_deter, pi_monopoly), linetype = "Deter (limit quantity)"),
    colour = "grey50"
  ) +
  geom_point(aes(colour = regime), size = 0.8) +
  labs(
    x = "Entry cost",
    y = "Incumbent profit",
    linetype = "Strategy",
    colour = "Outcome",
    title = "Entry is accommodated, deterred, or blockaded depending on entry cost"
  ) +
  theme_minimal()
