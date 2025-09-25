get_pick_pct <- function(season, week) {
  rvest::read_html(glue::glue("https://www.survivorgrid.com/{season}/{week}")) |> 
    rvest::html_table() |> 
    getElement(1) |> 
    janitor::clean_names() |> 
    mutate(
      pct = as.numeric(stringr::str_remove(p_percent, "%")),
      pct = pct / sum(pct),
      team = stringr::str_trim(stringr::str_remove(team, "\\(L\\)|\\(W\\)")),
      team = recode(
        team,
        "LAR" = "LA",
        "WSH" = "WAS"
      )
    ) |> 
    select(team, pct) |> 
    arrange(team) |> 
    tibble::deframe()
}

create_cur_week_pick_pct <- function(cur_season, cur_week, have_played) {
  pick_pct <- get_pick_pct(cur_season, cur_week)
  pick_pct[names(pick_pct) %in% have_played] <- 0
  pick_pct
}

load_games <- function(cur_season) {
  load_schedules() |> 
    filter(season <= cur_season) |> 
    mutate(
      outcome = remove_vig(
        implied_prob(home_moneyline),
        implied_prob(away_moneyline)
      ),
      regress = ifelse(week == 1, 1, 0),
      location = ifelse(location == "Home", 1, 0),
      away_team = nflreadr::clean_team_abbrs(away_team),
      home_team = nflreadr::clean_team_abbrs(home_team)
    ) |> 
    select(
      season, week, away = away_team, home = home_team, location,
      regress, away_moneyline, home_moneyline, outcome, result
    )
}

create_probs_mat <- function(simulated_game_results) {
  probs <-  rbind(
    simulated_game_results |> 
      select(week, team = home, win_prob, result) |> 
      mutate(
        result = case_when(
          result >= 0 ~ 1L,
          result < 0 ~ 0L,
          TRUE ~ NA_integer_
        ),
        win_prob = case_when(!is.na(result) ~ result, TRUE ~ win_prob)
      ),
    simulated_game_results |> 
      select(week, team = away, win_prob, result) |> 
      mutate(
        result = case_when(
          -result >= 0 ~ 1L,
          -result < 0 ~ 0L,
          TRUE ~ NA_integer_
        ),
        win_prob = case_when(!is.na(result) ~ result, TRUE ~ 1 - win_prob)
      )
  ) |> 
    select(-result) |> 
    tidyr::pivot_wider(id_cols = team, names_from = week, values_from = win_prob) |> 
    arrange(team)
  probs_mat = as.matrix(probs[, -1])
  colnames(probs_mat) <- NULL
  rownames(probs_mat) <- probs$team
  probs_mat
}

create_unpicked_teams <- function(games, cur_season, cur_week, already_picked) {
  teams <- unique(c(
    games |> filter(season == cur_season, week == cur_week, is.na(result)) |> pull(away),
    games |> filter(season == cur_season, week == cur_week, is.na(result)) |> pull(home)
  ))
  teams <- teams[!teams %in% already_picked]
  teams
}

fit_pick_pct_model <- function(week_1_pick_pct, spreads, fv) {
  df <- enframe(week_1_pick_pct, "team", "pick_pct") |> 
    left_join(enframe(spreads, "team", "prob"), by = "team") |> 
    left_join(enframe(fv, "team", "fv"), by = "team")
  
  fit <- lm(log(week_1_pick_pct + 0.0001) ~ prob + fv, data = df)
  fit
}

create_fv_mat <- function(probs_mat) {
  fv_mat <- probs_mat
  fv_mat[, 17] <- probs_mat[, 18]
  fv_mat[, 18] <- NA_real_
  for (i in 1:16) {
    fv_mat[, i] <- rowMeans(probs_mat[, (i + 1):18], na.rm = TRUE)
  }
  fv_mat
}

create_simulated_games_mat <- function(probs_mat) {
  games_mat <- matrix(
    data = NA,
    nrow = nrow(probs_mat),
    ncol = ncol(probs_mat)
  )
  games_mat[!is.na(probs_mat)] <- rbinom(
    sum(!is.na(probs_mat)),
    size = 1,
    prob = probs_mat[!is.na(probs_mat)]
  )
  rownames(games_mat) <- rownames(probs_mat)
  games_mat
}

simulate_pick <- function(picks, pick_pct) {
  picks <- picks[!is.na(picks)]
  tmp <- pick_pct[!names(pick_pct) %in% picks]
  adj_pick_pct <- tmp / sum(tmp)
  sample(names(adj_pick_pct), 1, prob = adj_pick_pct)
}

compute_pick_pcts <- function(pick_pct_coefs, probs, fv) {
  preds <- pick_pct_coefs['(Intercept)'] + 
    pick_pct_coefs['prob'] * probs + 
    pick_pct_coefs['fv'] * fv
  tmp <- exp(preds) - 0.0001
  tmp[is.na(tmp)] <- 0
  tmp <- pmax(tmp, 0)
  tmp / sum(tmp)
}

# calculates the implied prob from US moneylines
implied_prob <- function(odds) {
  x <- odds
  x[] <- NA_real_
  x[which(odds >= 100)] <- 100 / (odds[which(odds >= 100)] + 100)
  x[which(odds <= -100)] <-
    -odds[which(odds <= -100)] / (100 - odds[which(odds <= -100)])
  x
}

# removes vig using probit method
remove_vig <- function(prob1, prob2) {
  probs_adj <- pnorm(qnorm(prob1) - 0.5*(qnorm(prob1) + qnorm(prob2)))
}