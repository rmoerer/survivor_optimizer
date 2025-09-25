library(targets)
library(tarchetypes)

# Set target options:
tar_option_set(
  packages = c("tibble", "nflreadr", "dplyr", "R6"),
  seed = 15
)

# Run the R scripts in the R/ folder with your custom functions:
tar_source()

plan <- tar_plan(
  # player whose win probability you're trying to optimize
  player_of_interest = "Player1",
  cur_picks_list = list(
    Player1 = c("DEN", "BAL", "BG"),
    Player2 = c("DEN", "BAL", "SEA"),
    Player3 = c("DEN", "LA", "GB"),
    Player4 = c("DEN", "BAL", "KC"),
    Player5 = c("CIN", "BAL", "BUF"),
    Player6 = c("PHI", "BAL", "BUF"),
    Player7 = c("CIN", "LA", "BUF")
  ) |> 
    purrr::map(\(x) c(x, rep(NA_character_, 18 - length(x)))),
  cur_still_in = c(
    Player1 = TRUE,
    Player2 = TRUE,
    Player3 = TRUE,
    Player4 = TRUE,
    Player5 = TRUE,
    Player6 = TRUE,
    Player7 = TRUE
  ),
  tar_target(
    cur_week, get_current_week(),
    cue = tar_cue("always")
  ),
  tar_target(
    cur_season, get_current_season(),
    cue = tar_cue("always")
  ),
  week_1_pick_pct = get_pick_pct(cur_season, 1),
  games = load_games(cur_season),
  have_played = games |> 
    filter(season == cur_season, week == cur_week, !is.na(result)) |> 
    select(away, home) |> 
    unlist() |> 
    unname(),
  tar_target(
    cur_week_pick_pct,
    create_cur_week_pick_pct(cur_season, cur_week, have_played),
    cue = tar_cue("always")
  ),
  train_games = games |> 
    filter(!is.na(outcome)),
  tar_target(
    sim_games,
    games |> 
      filter(season == cur_season),
    cue = tar_cue("always")
  ),
  elo = fit_elo(train_games),
  simulated_win_probs = simulate_games(elo, sim_games, 20000),
  # create prob matrix from simulated game win probs
  simulated_game_results = simulated_win_probs |> 
    bind_rows() |> 
    mutate(win_prob = rbinom(n(), 1, outcome)) |> 
    group_by(season, week, home, away) |> 
    summarize(
      win_prob = mean(win_prob),
      result = first(result),
      .groups = "drop"
    ),
  probs_mat = create_probs_mat(simulated_game_results),
  fv_mat = create_fv_mat(probs_mat),
  pick_pct_model = fit_pick_pct_model(week_1_pick_pct, probs_mat[, 1], fv_mat[, 1]),
  pick_pct_coefs = coefficients(pick_pct_model),
  state = list(
    week = cur_week - 1,
    picks = cur_picks_list[["Player1"]],
    next_weeks_possible_picks = names(
      probs_mat[, cur_week][
        !is.na(
          probs_mat[, cur_week]) & 
          (probs_mat[, cur_week] != 0 & probs_mat[, cur_week] != 1)
      ])
  ),
  tar_target(
    mcts_search_results,
    mcts_search(
      state = state,
      player_of_interest, cur_picks_list, cur_week, cur_week_pick_pct,
      pick_pct_coefs, probs_mat, fv_mat, cur_still_in,
      n_iter = 10000, n_rollouts = 1
    ),
    cue = tar_cue("always")
  ),
  tar_target(
    summarized_mcts_results,
    summarize_mcts_results(mcts_search_results),
    cue = tar_cue("always")
  )
)

list(plan)
