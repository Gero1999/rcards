console_hearts <- function(o, controller) {
  language <- controller$language
  text <- c(paste0("\n", ui("Hearts", language), " | ", ui("Deal %s", language, o$hand_number),
    " | ", ui("%s to play", language, o$player_names[o$actor])),
    ui("Match scores: %s", language, hearts_score_line(o$player_names, o$scores)))
  if (length(o$trick)) {
    played <- vapply(o$trick, function(event) {
      card <- event$card
      card$symbol <- ""
      display <- trimws(translate_card(card, console_language(language))$display)
      paste0(o$player_names[event$seat], "=", display)
    }, character(1))
    trick_line <- paste0(ui("Current trick", language), ": ", paste(played, collapse = " | "))
    text <- c(text, strwrap(trick_line, width = controller$width))
  }
  if (!is.null(o$last_trick)) {
    text <- c(text, ui("Trick won by %s (%s points)", language,
      o$player_names[o$last_trick$winner], o$last_trick$points))
  }
  instruction <- if (identical(o$phase, "pass")) {
    direction <- switch(o$pass_direction, left = "Pass left", right = "Pass right", across = "Pass across")
    c(ui(direction, language),
      ui("Pass three cards by position (e.g. %s 1 4 7).", language, action_label("pass", language)))
  } else {
    ui("Play one of these positions: %s", language, paste(o$legal$cards, collapse = ", "))
  }
  c(text, ui("Your cards", language), console_card_rows(o$hole, controller$style, controller$width, TRUE),
    instruction, console_action_lines(o, controller))
}

console_hearts_decision <- function(arguments, legal, controller, action) {
  if (!length(arguments)) {
    prompt <- if (action == "pass") "Three card positions (or q to quit): " else "Hand position (or q to quit): "
    value <- console_read(controller, prompt)
    if (!length(value) || (length(value) == 1L && is.na(value))) return(list(action = "quit"))
    if (!is.character(value) || length(value) != 1L) console_input_error("Enter one line of text")
    if (console_action(tolower(trimws(value)), "quit", controller$language) == "quit") {
      return(list(action = "quit"))
    }
    arguments <- strsplit(trimws(value), "[[:space:],]+")[[1L]]
  }
  positions <- vapply(arguments, console_number, numeric(1), USE.NAMES = FALSE)
  required <- if (action == "pass") 3L else 1L
  if (length(positions) != required || anyDuplicated(positions) || !all(positions %in% legal$cards)) {
    console_input_error(if (action == "pass") "Choose three distinct listed hand positions" else
      "Choose a listed hand position")
  }
  list(action = action, cards = as.integer(positions))
}

hearts_score_line <- function(player_names, scores) {
  paste(paste0(player_names, "=", scores), collapse = " | ")
}

hearts_summary_text <- function(result, language = NULL) {
  lines <- character()
  if (result$hand_complete) {
    lines <- ui("Round points: %s", language, hearts_score_line(result$player_names, result$round_points))
    shooter <- utils::tail(result$results, 1L)[[1L]]$shooter
    if (length(shooter)) lines <- c(lines, ui("Shoot the moon: %s", language, result$player_names[shooter]))
  }
  lines <- c(lines, ui("Match scores: %s", language, hearts_score_line(result$player_names, result$scores)))
  if (result$complete) {
    lines <- c(lines, ui("Winner: %s", language, paste(result$player_names[result$winner], collapse = " & ")))
  }
  lines
}
