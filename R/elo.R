# Elo model code

new_elo <- function(teams, k, hfa = 0, regress = 1) {
    ratings <- rep(1500, length(teams))
    names(ratings) <- teams
    elo <- list(ratings = ratings, k = k, hfa = hfa, regress = regress, res = numeric(), sse = 0)
    class(elo) <- "elo"
    return(elo)
}

predict.elo <- function(object, newdata) {
    home <- newdata$home
    away <- newdata$away
    location <- newdata$location
    return(predict_elo(object, home, away, location))
}

predict_elo <- function(elo, home, away, location) {
    home_rating <- elo$ratings[home] + elo$hfa * location
    away_rating <- elo$ratings[away]
    return(1 / (1 + 10 ^ ((away_rating - home_rating) / 400)))
}

update_elo <- function(elo, data) {
    res <- numeric(nrow(data))
    for (i in 1:nrow(data)) {
        home <- data$home[i]
        away <- data$away[i]
        location <- data$location[i]
        regress <- data$regress[i]
        outcome <- data$outcome[i]
        # if regress is 1, then regress to the mean
        if (regress == 1) {
            elo$ratings[home] <- (elo$ratings[home] - 1500) * elo$regress + 1500
            elo$ratings[away] <- (elo$ratings[away] - 1500) * elo$regress + 1500
        }
        # predict the outcome
        pred <- predict_elo(elo, home, away, location)
        # add to the sum of squared errors
        res[i] <- logit(outcome) - logit(pred)
        elo$sse <- elo$sse + (outcome - pred) ^ 2
        # update the ratings
        elo$ratings[home] <- elo$ratings[home] + elo$k * (outcome - pred)
        elo$ratings[away] <- elo$ratings[away] + elo$k * ((1 - outcome) - (1 - pred))

    }
    elo$res <- c(elo$res, res)
    return(elo)
}

fit_elo <- function(train_games) {
  loss <- function(params) {
    k <- params[1]
    hfa <- params[2]
    regress <- params[3]
    elo <- new_elo(unique(c(train_games$home, train_games$away)), k, hfa, regress)
    elo <- update_elo(elo, train_games)
    return(elo$sse)
  }
  
  params <- c(20, 50, 0.5)
  opt <- optim(c(20, 50, 0.5), loss, method = "L-BFGS-B", lower = c(0, 0, 0), upper = c(Inf, Inf, 1))
  
  # optimal Elo
  elo <- new_elo(
    teams = unique(c(train_games$away, train_games$home)),
    k = opt$par[1],
    hfa = opt$par[2],
    regress = opt$par[3]
  )
  
  update_elo(elo, train_games)
}

simulate_games <- function(elo, data, nsims) {
  data_list <- vector(mode = "list", length = nsims)
  for (sim in 1:nsims) {
    tmp_data <- data
    tmp_elo <- elo
    for (i in 1:nrow(tmp_data)) {
      home <- tmp_data$home[i]
      away <- tmp_data$away[i]
      location <- tmp_data$location[i]
      regress <- tmp_data$regress[i]
      # if regress is 1, then regress to the mean
      if (regress == 1) {
        tmp_elo$ratings[home] <- (tmp_elo$ratings[home] - 1500) * tmp_elo$regress + 1500
        tmp_elo$ratings[away] <- (tmp_elo$ratings[away] - 1500) * tmp_elo$regress + 1500
      }
      pred <- predict_elo(tmp_elo, home, away, location)
      if (is.na(tmp_data$outcome[i])) {
        tmp_data$outcome[i] <- invlogit(logit(pred) + sample(tmp_elo$res, 1))
      }
      outcome <- tmp_data$outcome[i]
      tmp_elo$ratings[home] <- tmp_elo$ratings[home] + tmp_elo$k * (outcome - pred)
      tmp_elo$ratings[away] <- tmp_elo$ratings[away] + tmp_elo$k * ((1 - outcome) - (1 - pred))
    }
    data_list[[sim]] <- tmp_data
  }
  return(data_list)
}

# helper function to calculate logit
logit <- function(p) {
  log(p/(1-p))
}

# helper function to calculate inverse logit
invlogit <- function(logit) {
  exp(logit) / (1 + exp(logit))
}