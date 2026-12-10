#' Create a public-information Hearts controller
#'
#' The deterministic baseline passes risky high cards, tries to lose tricks,
#' and discards penalty cards when it cannot follow suit. It uses only its own
#' hand, legal positions, and the cards already played to the current trick.
#' @return A Hearts game_controller for one seat.
#' @export
hearts_bot <- function() structure(list(), class = c("hearts_bot", "game_controller"))

#' @export
choose_action.hearts_bot <- function(controller, observation) {
  o <- observation
  positions <- o$legal$cards
  if (!identical(o$game_type, "hearts") || !isTRUE(o$seat == o$actor) || !length(positions)) {
    stop("Expected an active Hearts observation")
  }
  cards <- o$hole[positions]
  ranks <- vapply(cards, hearts_rank, integer(1))
  suits <- vapply(cards, `[[`, character(1), "suit")
  points <- vapply(cards, hearts_card_points, integer(1))
  dangerous_spade <- suits == "Spades" & ranks >= 12L
  risk <- ranks + 5L * points + 20L * dangerous_spade
  if (identical(o$phase, "pass")) {
    selected <- positions[order(risk, decreasing = TRUE)[1:3]]
    return(list(decision = list(action = "pass", cards = selected), controller = controller))
  }

  if (!length(o$trick)) {
    selected <- which.min(risk)
  } else {
    lead <- o$trick[[1L]]$card$suit
    if (all(suits != lead)) {
      selected <- which.max(risk)
    } else {
      played <- lapply(o$trick, `[[`, "card")
      followed <- Filter(function(card) card$suit == lead, played)
      to_beat <- max(vapply(followed, hearts_rank, integer(1)))
      losing <- which(ranks < to_beat)
      selected <- if (length(losing)) losing[which.max(risk[losing])] else which.min(risk)
    }
  }
  list(decision = list(action = "play", cards = positions[selected]), controller = controller)
}
