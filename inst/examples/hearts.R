game <- rcards::hearts_game(c("You", "Bot 1", "Bot 2", "Bot 3"), seed = 42)
controllers <- rep(list(rcards::hearts_bot()), 4)
# To play in interactive R, replace the first bot with rcards::console_player().
# Enter pass 1 4 7 to pass those positions and play 2 to play position two.
played <- rcards::play(game, controllers, until = "game", seed = 42)
stopifnot(played$status == "complete")
print(played)
