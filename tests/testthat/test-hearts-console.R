test_that("Hearts console retries duplicate passes without changing the turn", {
  io <- console_fixture(list("pass 1 1 2", "1", "1, 2, 3"))
  game <- hearts_game(seed = 42)
  bots <- rep(list(hearts_bot()), 3)
  played <- play(game, c(list(io$controller), bots), max_actions = 1L)
  expect_identical(played$status, "action_limit")
  expect_equal(played$actions, 1)
  expect_equal(played$game, game_action(game, list(action = "pass", cards = 1:3)))
  expect_match(io$output(), "Choose three distinct listed hand positions", fixed = TRUE)
  expect_match(io$output(), "Pass left", fixed = TRUE)
  expect_true("Three card positions (or q to quit): " %in% io$prompts())
})

test_that("Hearts console accepts legal card choices and renders public results", {
  game <- hearts_game(target = 1L, seed = 42)
  bots <- rep(list(hearts_bot()), 4)
  while (game_observation(game)$phase == "pass") {
    game <- game_action(game, choose_action(bots[[1L]], game_observation(game))$decision)
  }
  observation <- game_observation(game)
  io <- console_fixture(list("play 99", paste("play", observation$legal$cards[[1L]])))
  seats <- bots
  seats[[observation$actor]] <- io$controller
  played <- play(game, seats, max_actions = 1L)
  expect_equal(played$actions, 1)
  expect_match(io$output(), "Choose a listed hand position", fixed = TRUE)
  expect_match(io$output(), "Play one of these positions:", fixed = TRUE)

  complete <- play(played$game, bots)
  lines <- game_summary_text(complete$result, "es")
  expect_match(paste(lines, collapse = "\n"), "Puntos de la ronda:", fixed = TRUE)
  expect_match(paste(lines, collapse = "\n"), "Ganador:", fixed = TRUE)
  expect_equal(complete$status, "complete")
})
