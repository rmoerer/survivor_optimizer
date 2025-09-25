# MCTS code
library(R6)

# using R6 class for reference semantics
MCTSNode <- R6Class(
  "MCTSNode",
  public = list(
    week = NULL,
    picks = NULL,
    next_weeks_possible_picks = NULL,
    
    parent = NULL,
    children = list(),
    visits = 0,
    value = 0,
    untried_picks = NULL,
    
    initialize = function(state, parent = NULL) {
      self$week <- state$week
      self$picks <- state$picks
      self$next_weeks_possible_picks <- state$next_weeks_possible_picks
      
      self$parent <- parent
      
      already_picked <- self$picks[1:(self$week)]
      self$untried_picks = setdiff(self$next_weeks_possible_picks, already_picked)
    },
    
    # UCT score
    uct_score = function(c = 1.4) {
      if (self$visits == 0) return(Inf)
      avg_value <- self$value / self$visits
      total_visits <- ifelse(is.null(self$parent), 1, self$parent$visits)
      avg_value + c * sqrt(log(total_visits) / self$visits)
    },
    
    # Selection: pick child with max UCT
    select_child = function() {
      uct_scores <- sapply(self$children, function(x) x$uct_score())
      self$children[[which.max(uct_scores)]]
    },
    
    # Expansion: pick one untried team
    expand = function(probs_mat) {
      pick <- self$untried_picks[1]
      self$untried_picks <- setdiff(self$untried_picks, pick)
      
      new_week <- self$week + 1
      new_picks <- self$picks
      new_picks[new_week] <- pick
      new_next_weeks_possible_picks <- names(
        probs_mat[, new_week + 1][!is.na(probs_mat[, new_week + 1])]
      )
      
      child_state <- list(
        week = new_week,
        picks = new_picks,
        next_weeks_possible_picks = new_next_weeks_possible_picks
      )
      
      child_node <- MCTSNode$new(child_state, parent = self)
      self$children <- c(self$children, list(child_node))
      child_node
    },
    
    # Rollout using your existing simulate_season
    rollout = function(
      n_rollouts = 1,
      games,
      player_of_interest,
      cur_picks_list,
      cur_week,
      cur_week_pick_pct,
      pick_pct_coefs,
      probs_mat,
      fv_mat,
      cur_still_in
    ) {
      rewards <- numeric(n_rollouts)
      cur_picks_list[[player_of_interest]] <- self$picks
      for (i in seq_len(n_rollouts)) {
        rewards[i] <- simulate_season(
          player_of_interest,
          cur_picks_list,
          cur_week,
          cur_week_pick_pct,
          pick_pct_coefs,
          probs_mat,
          fv_mat,
          cur_still_in
        )
      }
      mean(rewards)
    },
    
    # Backpropagation
    backpropagate = function(reward) {
      node <- self
      while (!is.null(node)) {
        node$visits <- node$visits + 1
        node$value <- node$value + reward
        node <- node$parent
      }
    }
  )
)

# simulates a single season given the state
simulate_season <- function(
    player_of_interest,
    cur_picks_list, cur_week, cur_week_pick_pct, pick_pct_coefs,
    probs_mat, fv_mat, cur_still_in
) {
  
  sim_games_mat <- create_simulated_games_mat(probs_mat)
  picks_list <- cur_picks_list
  still_in <- cur_still_in
  for (week in cur_week:18) {
    # if it is not the current week simulate the pick pct's
    if (week == cur_week) {
      pick_pct <- cur_week_pick_pct
    } else if (week == 18) {
      pick_pct <- compute_pick_pcts(pick_pct_coefs, probs_mat[, week], 0.5)
    } else {
      pick_pct <- compute_pick_pcts(pick_pct_coefs, probs_mat[, week], fv_mat[, week])
    }
    # for the players that are still in, simulate their pick
    for (player in names(still_in[still_in])) {
      if (is.na(picks_list[[player]][week])) {
        picks_list[[player]][week] <- simulate_pick(
          picks_list[[player]],
          pick_pct
        )
      }
      # if the pick is incorrect, set the player's still in flag to FALSE
      if (!sim_games_mat[
        picks_list[[player]][week],
        week
      ]) {
        picks_list[[player]][(week + 1):18] <- NA_character_
        still_in[player] <- FALSE
      } 
    }
    # if there are no players left in the game, break the week loop
    if (length(still_in[still_in]) == 0) {
      break
    }
  }
  
  # return 1 for player of interest if win
  # 1/num_ties for player of interest if ties
  # 0 for loss
  results <- sapply(picks_list, \(x) sum(!is.na(x)) - 1)
  max_result <- max(results)
  num_winners <- length(results[results == max_result])
  (results[player_of_interest] == max_result) / num_winners
}

# Full MCTS Search
mcts_search <- function(
    state,
    player_of_interest, cur_picks_list, cur_week, cur_week_pick_pct,
    pick_pct_coefs, probs_mat, fv_mat, cur_still_in,
    n_iter = 10000, n_rollouts = 1) {
  root <- MCTSNode$new(state)
  for (i in seq_len(n_iter)) {
    node <- root
    # selection
    while (length(node$untried_picks) == 0 && length(node$children) > 0) {
      node <- node$select_child()
    }
    # expansion
    if (length(node$untried_picks) > 0) {
      node <- node$expand(probs_mat)
    }
    # rollout
    reward <- node$rollout(
      n_rollouts,
      games,
      player_of_interest,
      cur_picks_list,
      cur_week,
      cur_week_pick_pct,
      pick_pct_coefs,
      probs_mat,
      fv_mat,
      cur_still_in
    )
    # backpropagate
    node$backpropagate(reward)
  }
  if (length(root$children) == 0) {
    stop("No children were expanded. Check cur_week_pick_pct and available teams.")
  }
  
  # return root node
  root
}

# summarize the MCTS results into a dataframe of potential picks with estimated win %'s
summarize_mcts_results <- function(mcts_search_results) {
  child_values <- sapply(mcts_search_results$children, function(x) x$value / x$visits)
  child_names <- sapply(mcts_search_results$children, function(x) x$picks[x$week])
  data.frame(win_prob = child_values, team = child_names) |>
    arrange(desc(win_prob))
}