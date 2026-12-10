hearts_test_suit_hands <- function() {
  cards <- as_card_list(poker_pack())
  lapply(c("Clubs", "Diamonds", "Spades", "Hearts"), function(suit) {
    Filter(function(card) card$suit == suit, cards)
  })
}

hearts_test_pack <- function(hands) {
  unlist(lapply(seq_len(13), function(i) lapply(hands, `[[`, i)), recursive = FALSE)
}

hearts_test_card <- function(game, suit, value) {
  hand <- game_observation(game)$hole
  which(vapply(hand, function(card) card$suit == suit && card$value == value, logical(1)))
}

hearts_test_play <- function(game, suit, value) {
  game_action(game, list(action = "play", cards = hearts_test_card(game, suit, value)))
}

hearts_test_pass <- function(game) {
  for (seat in seq_len(4)) {
    game <- game_action(game, list(action = "pass", cards = 1:3))
  }
  game
}

hearts_test_pack_for_left_pass <- function(after) {
  before <- lapply(seq_len(4), function(seat) {
    recipient <- seat %% 4L + 1L
    c(after[[recipient]][1:3], after[[seat]][-(1:3)])
  })
  hearts_test_pack(before)
}

hearts_test_settle <- function(game) {
  while (!game_hand_complete(game)) {
    legal <- game_legal_actions(game)
    n <- if (legal$actions == "pass") 3L else 1L
    game <- game_action(game, list(action = legal$actions, cards = legal$cards[seq_len(n)]))
  }
  game
}

test_that("a Hearts deal validates players and cards and can be seeded without using caller RNG", {
  expect_error(hearts_game(letters[1:3]), "four")
  expect_error(hearts_game(rep("You", 4)), "distinct")
  expect_error(hearts_game(target = 2.5), "target")
  pack <- hearts_test_pack(hearts_test_suit_hands())
  expect_error(hearts_game(pack = pack[-1L]), "complete")
  expect_error(hearts_game(pack = c(pack[-1L], pack[2L])), "Duplicate cards")
  expect_error(hearts_game(pack = c(pack[-1L], list(card("Joker", "Joker")))), "French cards")

  set.seed(20)
  before <- .Random.seed
  game <- hearts_game(seed = 42)
  expect_s3_class(game, "game")
  expect_identical(game, hearts_game(seed = 42))
  expect_identical(.Random.seed, before)
  expect_identical(game_observation(game)$hand_counts, rep(13L, 4))
  expect_setequal(unlist(lapply(game$players, function(p) poker_card_ids(p$hand))),
                  poker_card_ids(pack))
  expect_error(hearts_next_hand(game), "Finish")
})

test_that("passes transfer together in seat order and pending choices stay private", {
  hands <- hearts_test_suit_hands()
  game <- hearts_game(pack = hearts_test_pack(hands))
  expect_error(game_action(game, list(action = "pass", cards = c(1L, 1L, 3L))), "invalid positions")
  expect_error(game_action(game, list(action = "pass", cards = 1:2)), "three")
  expect_error(game_action(game, list(action = "play", cards = 1L)), "Illegal")
  expect_error(game_action(game, list(action = "pass", cards = 1:3, amount = 5)), "amount")
  passed <- game_action(game, list(action = "pass", cards = 1:3))
  differently <- game_action(game, list(action = "pass", cards = 5:7))
  expect_identical(game_observation(passed, 2), game_observation(differently, 2))
  expect_identical(game_result(passed), game_result(differently))
  expect_length(game_observation(passed, 1)$legal$cards, 0)
  expect_identical(lapply(passed$players, `[[`, "hand"), hands)
  for (seat in 2:4) {
    passed <- game_action(passed, list(action = "pass", cards = 1:3))
  }
  for (seat in seq_len(4)) {
    giver <- (seat - 2L) %% 4L + 1L
    expect_identical(game_observation(passed, seat)$hole, c(hands[[seat]][-(1:3)], hands[[giver]][1:3]))
  }
  expect_identical(game_legal_actions(passed)$actor, 2L)
  expect_identical(game_legal_actions(passed)$cards, 11L)
  expect_error(hearts_test_play(passed, "Clubs", "3"), "Illegal")
})

test_that("first-trick penalties, following suit and breaking hearts are enforced", {
  game <- hearts_test_pass(hearts_game(pack = hearts_test_pack(hearts_test_suit_hands())))
  game <- hearts_test_play(game, "Clubs", "2")
  expect_error(hearts_test_play(game, "Spades", "Q"), "Illegal")
  game <- hearts_test_play(game, "Diamonds", "2")
  expect_error(hearts_test_play(game, "Hearts", "5"), "Illegal")
  game <- hearts_test_play(game, "Spades", "2")
  expect_error(hearts_test_play(game, "Hearts", "2"), "Illegal")
  game <- hearts_test_play(game, "Clubs", "5")
  observation <- game_observation(game)
  expect_identical(observation$last_trick$winner, 1L)
  expect_identical(observation$last_trick$points, 0L)
  expect_false(observation$hearts_broken)
  expect_error(hearts_test_play(game, "Hearts", "2"), "Illegal")

  game <- hearts_test_play(game, "Clubs", "6")
  game <- hearts_test_play(game, "Clubs", "3")
  game <- hearts_test_play(game, "Spades", "Q")
  expect_false(game_observation(game)$hearts_broken)
  game <- hearts_test_play(game, "Hearts", "5")
  observation <- game_observation(game)
  expect_true(observation$hearts_broken)
  expect_identical(observation$last_trick$points, 14L)
  expect_true(hearts_test_card(game, "Hearts", "2") %in% observation$legal$cards)
  expect_length(game_observation(game, 2)$legal$cards, 0)
  expect_length(game_result(game)$round_points, 0)
})

test_that("a moon scores zero for the shooter and 26 for everyone else", {
  hands <- hearts_test_suit_hands()
  game <- hearts_game(target = 26L, pack = hearts_test_pack_for_left_pass(hands))
  game <- hearts_test_pass(game)
  game <- hearts_test_play(game, "Clubs", "2")
  game <- hearts_test_play(game, "Diamonds", "2")
  game <- hearts_test_play(game, "Spades", "2")
  game <- hearts_test_play(game, "Hearts", "2")
  expect_true(game_observation(game)$hearts_broken)
  expect_identical(game_observation(game)$last_trick$winner, 1L)

  game <- hearts_test_settle(game)
  result <- game_result(game)
  expect_true(game_complete(game))
  expect_identical(result$raw_points, c(26L, 0L, 0L, 0L))
  expect_identical(result$round_points, c(0L, 26L, 26L, 26L))
  expect_identical(result$winner, 1L)
  expect_length(game_observation(game)$hole, 0)
  history <- game_observation(game)$history
  expect_length(history, 13)
  played <- unlist(lapply(history, function(trick) lapply(trick$plays, `[[`, "card")), recursive = FALSE)
  expect_setequal(poker_card_ids(played), poker_card_ids(poker_pack()))
  expect_error(hearts_next_hand(game), "complete")
})

test_that("ordinary deals award captured points and a match can have tied winners", {
  hands <- hearts_test_suit_hands()
  clubs_ace <- hands[[1]][[13]]
  hands[[1]][[13]] <- hands[[2]][[13]]
  hands[[2]][[13]] <- clubs_ace
  game <- hearts_game(target = 25L, pack = hearts_test_pack_for_left_pass(hands))
  game <- hearts_test_pass(game)
  game <- hearts_test_play(game, "Clubs", "2")
  game <- hearts_test_play(game, "Clubs", "A")
  game <- hearts_test_play(game, "Spades", "2")
  game <- hearts_test_play(game, "Hearts", "2")
  expect_identical(game_observation(game)$actor, 2L)
  game <- hearts_test_play(game, "Diamonds", "2")
  game <- hearts_test_play(game, "Spades", "3")
  game <- hearts_test_play(game, "Hearts", "3")
  game <- hearts_test_play(game, "Diamonds", "A")
  expect_identical(game_observation(game)$actor, 1L)

  game <- hearts_test_settle(game)
  expect_identical(game_result(game)$round_points, c(25L, 1L, 0L, 0L))
  expect_identical(game_result(game)$winner, c(3L, 4L))
})

test_that("passing rotates right, across, hold, and left while scores carry over", {
  hands <- hearts_test_suit_hands()
  pack <- hearts_test_pack(hands)
  deal <- hearts_test_settle(hearts_game(target = 1000L, pack = pack))
  scores <- game_result(deal)$scores
  set.seed(13)
  before <- .Random.seed
  expect_identical(hearts_next_hand(deal, seed = 41), hearts_next_hand(deal, seed = 41))
  expect_identical(.Random.seed, before)

  right <- hearts_next_hand(deal, pack = pack)
  expect_identical(game_observation(right)$pass_direction, "right")
  expect_identical(game_result(right)$scores, scores)
  expect_identical(game_result(right)$hand_number, 2L)
  right <- hearts_test_pass(right)
  expect_identical(game_observation(right, 1)$hole, c(hands[[1]][-(1:3)], hands[[2]][1:3]))
  across <- hearts_next_hand(hearts_test_settle(right), pack = pack)
  expect_identical(game_observation(across)$pass_direction, "across")
  across <- hearts_test_pass(across)
  expect_identical(game_observation(across, 1)$hole, c(hands[[1]][-(1:3)], hands[[3]][1:3]))
  hold <- hearts_next_hand(hearts_test_settle(across), pack = pack)
  expect_identical(game_observation(hold)$pass_direction, "hold")
  expect_identical(game_legal_actions(hold)$actions, "play")
  expect_identical(game_observation(hold, 1)$hole, hands[[1]])
  left <- game_next_hand(hearts_test_settle(hold))
  expect_identical(game_observation(left)$pass_direction, "left")
  expect_identical(game_result(left)$hand_number, 5L)
})
