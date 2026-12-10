test_that("a Hearts console session continues with the next pass direction", {
  bots <- rep(list(hearts_bot()), 4)
  first <- play(hearts_game(seed = 42), bots)
  answers <- c("yes", "q")
  human <- console_player(
    read = function(prompt) {
      answer <- answers[1]
      answers <<- answers[-1]
      answer
    },
    write = function(text) invisible(NULL)
  )

  continued <- play_session(first$game, c(list(human), bots[-1]), seed = 43)

  expect_identical(continued$session_status, "quit")
  expect_identical(continued$result$hand_number, 2L)
  expect_identical(continued$result$scores, first$result$scores)
  expect_identical(game_observation(continued$game)$pass_direction, "right")
  expect_length(continued$session_results, 1)
  expect_length(answers, 0)
})
