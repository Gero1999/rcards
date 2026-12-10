test_that("Hearts bots finish a seeded match silently and reproducibly", {
  game <- hearts_game(target = 27L, seed = 42)
  controllers <- rep(list(hearts_bot()), 4)
  set.seed(8)
  rng <- .Random.seed
  expect_silent(played <- play(game, controllers, until = "game", seed = 15))
  expect_identical(played, play(game, controllers, until = "game", seed = 15))
  expect_identical(.Random.seed, rng)
  expect_identical(played$status, "complete")
  expect_gt(played$result$hand_number, 1)
  expect_identical(played$result$winner, which(played$result$scores == min(played$result$scores)))
})

test_that("Hearts bots pass dangerous spades and discard the queen when void", {
  game <- hearts_game(seed = 42)
  bot <- hearts_bot()
  observation <- game_observation(game)
  first <- choose_action(bot, observation)
  game$players[[2]]$hand <- rev(game$players[[2]]$hand)
  expect_identical(first, choose_action(bot, game_observation(game)))
  expect_error(choose_action(bot, game_observation(game, 2)), "active Hearts")

  observation$hole <- list(card("A", "Spades"), card("3", "Diamonds"),
    card("Q", "Spades"), card("A", "Hearts"), card("K", "Spades"))
  observation$legal$cards <- 1:5
  expect_identical(choose_action(bot, observation)$decision,
    list(action = "pass", cards = c(3L, 1L, 5L)))

  observation$phase <- "play"
  observation$legal$actions <- "play"
  observation$trick <- list(list(seat = 4L, card = card("A", "Clubs")))
  expect_identical(choose_action(bot, observation)$decision, list(action = "play", cards = 3L))

  observation$trick <- list(list(seat = 4L, card = card("K", "Spades")))
  observation$legal$cards <- c(1L, 3L)
  expect_identical(choose_action(bot, observation)$decision, list(action = "play", cards = 3L))
})

test_that("Hearts simulations report low adjusted penalties as wins or ties", {
  factory <- function(i) hearts_game(target = 27L)
  controllers <- rep(list(hearts_bot()), 4)
  result <- simulate_games(factory, controllers, n = 2L, seed = 42)
  expect_equal(result$completed, 2)
  expect_match(result$definition, "penalty points")
  expect_true(all(result$runs$value >= 0))
  for (run in split(result$runs, result$runs$run)) {
    lowest <- run$value == min(run$value)
    expect_true(all(run$outcome[lowest] %in% c("win", "tie")))
    expect_true(all(run$outcome[!lowest] == "loss"))
  }
  match <- simulate_games(factory, controllers, until = "game", n = 1L, seed = 42, keep_games = TRUE)
  final <- game_result(match$games[[1L]])
  expect_equal(match$runs$value, final$scores)
  expect_identical(match$runs$side[match$runs$outcome != "loss"], final$winner)
})

test_that("Hearts simulations require a match with no accepted passes", {
  factory <- function(i) game_action(hearts_game(seed = 42), list(action = "pass", cards = 1:3))
  expect_error(simulate_games(factory, rep(list(hearts_bot()), 4), n = 1L), "fresh unplayed game")
})
