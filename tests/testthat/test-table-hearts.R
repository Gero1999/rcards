test_that("Hearts table views expose the viewer's cards and only cover other hands", {
  game <- hearts_game(seed = 42)
  viewer <- game$actor
  other <- setdiff(seq_along(game$players), viewer)
  view <- game_table_view(game, viewer)
  expect_identical(view$game_type, "hearts")
  expect_length(view$own[[1]]$cards, 13)
  expect_identical(view$selection_limit, 3L)
  expect_null(view[["game"]])
  for (seat in other) {
    expect_identical(view$seats[[seat]]$hands[[1]]$cards, rep(list(list(back = TRUE)), 13))
  }

  modified <- game
  modified$players[[other[1]]]$hand <- rev(modified$players[[other[1]]]$hand)
  expect_identical(game_table_view(modified, viewer), view)
  expect_length(game_table_view(game, other[1])$legal$actions, 0)
  expect_error(table_decision(view, "pass", selected = 1:2))
  expect_error(table_decision(view, "pass", selected = c(1L, 1L, 2L)))
  expect_error(table_decision(view, "pass", selected = c(1L, 2L, 14L)))
  passed <- game_action(game, table_decision(view, "pass", selected = 1:3))
  alternate <- game_action(game, table_decision(view, "pass", selected = 4:6))
  expect_identical(game_table_view(passed, other[1]), game_table_view(alternate, other[1]))
  waiting <- game_table_view(passed, viewer)
  expect_length(waiting$legal$actions, 0)
  expect_true(all(vapply(waiting$seats[other], function(seat) {
    all(vapply(seat$hands[[1]]$cards, identical, logical(1), list(back = TRUE)))
  }, logical(1))))
})

test_that("Shiny opens Hearts with four players and submits exactly three pass cards", {
  skip_if_not_installed("shiny")
  expect_identical(unname(table_game_names()["Hearts"]), "hearts")
  expect_identical(table_player_choices("hearts"), 4L)
  expect_error(table_new_game("hearts", 3L, 42), "player count")
  expect_s3_class(play_app(hearts_game(seed = 42), launch = FALSE), "shiny.appobj")

  initial <- table_session(new_holdem(seed = 42))
  shiny::testServer(table_app_server(initial, "en"), {
    session$flushReact()
    session$setInputs(game_kind = "hearts", players = "4", new_table = 1L)
    expect_identical(view()$game_type, "hearts")
    expect_length(view()$seats, 4)
    for (i in seq_len(3L)) if (!view()$your_turn) session$elapse(350)
    expect_true(view()$your_turn)
    version <- state()$version
    original <- state()$game
    pick <- function(index, zone = "hand") {
      session$setInputs(card_pick = list(index = index, zone = zone, version = version))
    }
    pick(1L, "seat_2")
    expect_length(selected(), 0)
    pick(1L)
    pick(2L)
    session$setInputs(decision = list(action = "pass", version = version))
    expect_identical(state()$game, original)
    pick(3L)
    pick(4L)
    expect_identical(selected(), 1:3)
    session$setInputs(decision = list(action = "pass", version = version, attempt = 2L))
    expect_equal(state()$version, version + 1L)
    expect_length(selected(), 0)
    expect_null(state()$error)
  })
})

test_that("Hearts renders a public trick and applies only legal opening cards", {
  skip_if_not_installed("shiny")
  game <- hearts_game(seed = 42)
  for (i in seq_len(4L)) game <- game_action(game, list(action = "pass", cards = 1:3))
  opening <- game$actor
  initial <- table_session(game, seat = opening)
  shiny::testServer(table_app_server(initial, "en"), {
    session$flushReact()
    legal <- view()$legal$cards
    expect_length(legal, 1)
    illegal <- setdiff(1:13, legal)[1]
    expect_error(table_decision(view(), "play", selected = illegal))
    session$setInputs(card_pick = list(index = illegal, zone = "hand", version = 0L))
    expect_length(selected(), 0)
    session$setInputs(card_pick = list(index = legal, zone = "hand", version = 0L))
    session$setInputs(decision = list(action = "play", version = 0L))
    expect_equal(state()$version, 1L)
    expect_length(view()$own[[1]]$cards, 12)
    current_trick <- Filter(function(zone) zone$id == "trick", view()$center)
    expect_length(current_trick[[1]]$cards, 1)
    expect_identical(current_trick[[1]]$cards[[1]]$value, "2")
    expect_identical(current_trick[[1]]$cards[[1]]$suit, "Clubs")
    expect_false(current_trick[[1]]$cards[[1]]$back)
  })
})

test_that("Hearts continues from hand results with the same scores and bots", {
  bots <- lapply(1:4, function(i) hearts_bot())
  completed <- play(hearts_game(seed = 42), bots, max_actions = 56L)$game
  expect_true(game_hand_complete(completed))
  expect_false(game_complete(completed))
  view <- game_table_view(completed)
  expect_true(view$can_next)
  expect_match(view$result[1], "Round points:", fixed = TRUE)
  expect_true(any(grepl("Match scores:", view$result, fixed = TRUE)))
  expect_identical(view$continue_label, "Next hand")

  start <- table_session(completed)
  continued <- table_next(start)
  expect_equal(continued$game$hand_number, 2L)
  expect_identical(continued$game$scores, completed$scores)
  expect_identical(continued$controllers, start$controllers)
  expect_false(game_hand_complete(continued$game))
  expect_length(continued$completed, 1)
  expect_null(continued$completed[[1]][["players"]])

  finished <- play(hearts_game(target = 1L, seed = 42), bots, max_actions = 56L)$game
  expect_true(game_complete(finished))
  expect_identical(table_winners(finished), game_result(finished)$winner)
  expect_false(game_table_view(finished)$can_next)
  expect_error(table_next(table_session(finished)), "cannot continue")
})

test_that("the Hearts scoreboard counts the winners of a completed match", {
  skip_if_not_installed("shiny")
  bots <- replicate(4L, hearts_bot(), simplify = FALSE)
  completed <- play(hearts_game(target = 1L, seed = 2), bots, max_actions = 56L)$game
  result <- game_result(completed)
  expect_true(result$complete)
  expect_true(length(result$winner) > 0L)

  scoreboard <- as.character(table_scoreboard(table_session(completed)))
  for (i in seq_along(result$player_names)) {
    wins <- as.integer(i %in% result$winner)
    row <- sprintf("<td>%s</td>\\s*<td>%s</td>", result$player_names[i], wins)
    expect_match(scoreboard, row)
  }
})
