#' Start a four-player Hearts match
#'
#' Hearts and the queen of spades are penalty cards. The match ends after a
#' deal takes any player to the target, and the lowest total wins.
#' @param players Four distinct player names or player objects in clockwise order.
#' @param target Positive whole-number score at which the match ends.
#' @param seed Optional reproducible shuffle seed, preserving caller RNG.
#' @param pack Optional ordered French pack of 52 distinct cards, without jokers.
#' @details Use `game_action(game, list(action = "pass", cards = 1:3))` to
#' select three cards by hand position, or `list(action = "play", cards = 1)`
#' to play one card. `game_legal_actions(game)$cards` gives the eligible
#' positions. Passing cycles left, right, across, and hold.
#' @return A hearts_game state inheriting from game.
#' @export
hearts_game <- function(players = c("You", "Bot 1", "Bot 2", "Bot 3"),
                        target = 100L, seed = NULL, pack = NULL) {
  if (is.character(players)) players <- lapply(players, player)
  if (!is.list(players) || length(players) != 4L ||
      !all(vapply(players, inherits, logical(1), "player"))) {
    stop("Hearts needs exactly four players")
  }
  valid_name <- vapply(players, function(p) {
    is.character(p$name) && length(p$name) == 1L && !is.na(p$name) && nzchar(p$name)
  }, logical(1))
  if (!all(valid_name) || anyDuplicated(vapply(players, `[[`, "", "name"))) {
    stop("Player names must be distinct nonempty strings")
  }
  check_number(target, "target", 1, .Machine$integer.max, TRUE)
  game <- structure(list(players = players, target = as.integer(target),
    scores = numeric(4L), hand_number = 1L, results = list()),
    class = c("hearts_game", "game"))
  hearts_deal(game, seed, pack)
}

hearts_deal <- function(game, seed, pack) {
  if (is.null(pack)) pack <- with_poker_seed(seed, function() shuffle(poker_pack()))
  if (length(pack) != 52L) stop("Hearts needs a complete French pack")
  poker_card_ids(pack)
  pack <- as_card_list(pack)
  for (seat in seq_len(4L)) {
    game$players[[seat]]$hand <- pack[seq.int(seat, 52L, by = 4L)]
  }

  directions <- c("left", "right", "across", "hold")
  game$pass_direction <- directions[(game$hand_number - 1L) %% 4L + 1L]
  game$phase <- "pass"
  game$actor <- 1L
  game$passes <- vector("list", 4L)
  game$trick <- list()
  game$history <- list()
  game$hearts_broken <- FALSE
  game$hand_complete <- FALSE
  game$complete <- FALSE
  if (game$pass_direction == "hold") return(hearts_start_tricks(game))
  game
}

hearts_start_tricks <- function(game) {
  game$passes <- NULL
  game$phase <- "play"
  holds_opener <- vapply(game$players, function(player) {
    any(vapply(player$hand, hearts_opening_card, logical(1)))
  }, logical(1))
  game$actor <- which(holds_opener)
  game
}

hearts_opening_card <- function(card) card$suit == "Clubs" && card$value == "2"

hearts_rank <- function(card) {
  match(card$value, c(as.character(2:10), "J", "Q", "K", "A")) + 1L
}

hearts_card_points <- function(card) {
  if (card$suit == "Hearts") return(1L)
  if (card$suit == "Spades" && card$value == "Q") return(13L)
  0L
}

hearts_play_positions <- function(game, hand) {
  first_trick <- !length(game$history)
  if (first_trick && !length(game$trick)) {
    return(which(vapply(hand, hearts_opening_card, logical(1))))
  }

  suits <- vapply(hand, `[[`, "", "suit")
  if (length(game$trick)) {
    follow <- which(suits == game$trick[[1L]]$card$suit)
    if (length(follow)) return(follow)
    if (first_trick) {
      no_points <- which(vapply(hand, hearts_card_points, integer(1)) == 0L)
      if (length(no_points)) return(no_points)
    }
  } else if (!game$hearts_broken) {
    other_suits <- which(suits != "Hearts")
    if (length(other_suits)) return(other_suits)
  }
  seq_along(hand)
}

#' @export
game_legal_actions.hearts_game <- function(game) {
  if (game$hand_complete) return(list(actor = NULL, actions = character(), cards = integer()))
  hand <- game$players[[game$actor]]$hand
  positions <- if (game$phase == "pass") seq_along(hand) else hearts_play_positions(game, hand)
  list(actor = game$actor, actions = game$phase, cards = positions)
}

hearts_pass_cards <- function(game, positions) {
  seat <- game$actor
  game$passes[[seat]] <- positions
  if (seat < 4L) {
    game$actor <- seat + 1L
    return(game)
  }

  hands <- lapply(game$players, `[[`, "hand")
  offset <- switch(game$pass_direction, left = 1L, right = -1L, across = 2L)
  for (seat in seq_len(4L)) {
    giver <- (seat - 1L - offset) %% 4L + 1L
    outgoing <- game$passes[[seat]]
    incoming <- game$passes[[giver]]
    game$players[[seat]]$hand <- c(hands[[seat]][-outgoing], hands[[giver]][incoming])
  }
  hearts_start_tricks(game)
}

hearts_play_card <- function(game, position) {
  seat <- game$actor
  hand <- game$players[[seat]]$hand
  card <- hand[[position]]
  game$players[[seat]]$hand <- hand[-position]
  game$hearts_broken <- game$hearts_broken || card$suit == "Hearts"
  game$trick[[length(game$trick) + 1L]] <- list(seat = seat, card = card)

  if (length(game$trick) < 4L) {
    game$actor <- clockwise_seats(4L, seat)[1L]
    return(game)
  }

  cards <- lapply(game$trick, `[[`, "card")
  suits <- vapply(cards, `[[`, "", "suit")
  follow <- which(suits == suits[1L])
  best_position <- follow[which.max(vapply(cards[follow], hearts_rank, integer(1)))]
  winner <- game$trick[[best_position]]$seat
  points <- sum(vapply(cards, hearts_card_points, integer(1)))
  game$history[[length(game$history) + 1L]] <- list(plays = game$trick, winner = winner, points = points)
  game$trick <- list()
  game$actor <- winner
  if (length(game$history) == 13L) return(hearts_settle_hand(game))
  game
}

hearts_settle_hand <- function(game) {
  raw_points <- integer(4L)
  for (trick in game$history) {
    raw_points[trick$winner] <- raw_points[trick$winner] + trick$points
  }
  shooter <- which(raw_points == 26L)
  round_points <- raw_points
  if (length(shooter)) {
    round_points <- rep(26L, 4L)
    round_points[shooter] <- 0L
  }

  game$scores <- game$scores + round_points
  game$results[[game$hand_number]] <- list(hand_number = game$hand_number,
    raw_points = raw_points, round_points = round_points, shooter = shooter,
    scores = game$scores)
  game$actor <- NULL
  game$phase <- "complete"
  game$hand_complete <- TRUE
  game$complete <- any(game$scores >= game$target)
  game
}

#' @export
game_action.hearts_game <- function(game, decision) {
  decision <- validate_game_decision(decision)
  legal <- game_legal_actions(game)
  if (!decision$action %in% legal$actions) stop("Illegal Hearts action")
  if (!is.null(decision$amount)) stop("Hearts actions do not take an amount")

  positions <- decision$cards
  if (decision$action == "pass" && length(positions) != 3L) stop("Pass exactly three cards")
  if (decision$action == "play" && length(positions) != 1L) stop("Play exactly one card")
  validate_positions(positions, length(game$players[[game$actor]]$hand))
  if (!all(positions %in% legal$cards)) stop("Illegal Hearts card")
  if (decision$action == "pass") return(hearts_pass_cards(game, positions))
  hearts_play_card(game, positions)
}

#' @export
game_complete.hearts_game <- function(game) game$complete

#' @export
game_hand_complete.hearts_game <- function(game) game$hand_complete

#' Deal the next hand of a Hearts match
#'
#' The previous deal must be settled. The match scores, players, and target
#' carry forward while the passing direction advances.
#' @param game A hearts_game state at a deal boundary, before match completion.
#' @param seed Optional reproducible shuffle seed, preserving caller RNG.
#' @param pack Optional ordered French pack of 52 distinct cards, without jokers.
#' @return A hearts_game state with a fresh deal.
#' @export
hearts_next_hand <- function(game, seed = NULL, pack = NULL) {
  if (!inherits(game, "hearts_game")) stop("Expected a Hearts match")
  if (!game$hand_complete) stop("Finish the current Hearts deal first")
  if (game$complete) stop("This Hearts match is complete")
  game$hand_number <- game$hand_number + 1L
  hearts_deal(game, seed, pack)
}

#' @export
game_next_hand.hearts_game <- function(game) hearts_next_hand(game)

#' @export
game_result.hearts_game <- function(game) {
  settled <- if (game$hand_complete) game$results[[game$hand_number]] else NULL
  winner <- if (game$complete) which(game$scores == min(game$scores)) else NULL
  list(game_type = "hearts", complete = game$complete, hand_complete = game$hand_complete,
    phase = game$phase, player_names = vapply(game$players, `[[`, "", "name"),
    scores = game$scores, target = game$target, hand_number = game$hand_number,
    raw_points = settled$raw_points, round_points = settled$round_points, winner = winner,
    results = game$results)
}

#' @export
game_observation.hearts_game <- function(game, seat = NULL) {
  seat <- observation_seat(game, seat)
  legal <- if (isTRUE(seat == game$actor)) game_legal_actions(game) else {
    list(actor = game$actor, actions = character(), cards = integer())
  }
  last_trick <- if (length(game$history)) game$history[[length(game$history)]] else NULL
  list(game_type = "hearts", actor = game$actor, seat = seat, legal = legal,
    player_names = vapply(game$players, `[[`, "", "name"),
    hole = if (is.null(seat)) list() else game$players[[seat]]$hand,
    hand_counts = vapply(game$players, function(player) length(player$hand), 0L),
    scores = game$scores, target = game$target,
    hand_number = game$hand_number, phase = game$phase, pass_direction = game$pass_direction,
    trick = game$trick, last_trick = last_trick, history = game$history,
    hearts_broken = game$hearts_broken, hand_complete = game$hand_complete, complete = game$complete)
}
