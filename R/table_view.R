#' Project a game onto a shared graphical table
#'
#' A renderer-neutral view for one fixed viewer seat. Backed cards contain no
#' face data. Revealed opponents are included only at legitimate showdowns.
#' The returned view never contains a shoe, face-down pile, full game object,
#' hidden truth flags or controller state. Names/display strings are plain text.
#' @param game A supported game object.
#' @param seat Viewer seat, independent of the current actor.
#' @param language Registered display language code; see supported_languages().
#' @return A list of seats, card zones, public status, legal controls and results.
#' @export
game_table_view <- function(game,seat=1L,language="en") {
  language <- console_language(language)
  check_number(seat,"seat",1,length(game$players),TRUE)
  o <- game_observation(game,seat)
  type <- o$game_type
  if(!type %in% table_game_names()) stop("Unsupported table game")
  done <- game_hand_complete(game)
  your_turn <- !done && identical(as.integer(o$actor),as.integer(seat))
  legal <- if(your_turn) game_legal_actions(game) else list(actions=character())
  face <- function(card) {
    if(is.null(card)) return(list(back=TRUE))
    label <- translate_card(card,language)$display
    list(back=FALSE,value=card$value,suit=card$suit,symbol=card$symbol,label=label)
  }
  faces <- function(cards) lapply(cards,face)
  backs <- function(count) rep(list(list(back=TRUE)),count)
  zone <- function(id,label,cards,selectable=FALSE) list(id=id,label=label,cards=cards,selectable=selectable)
  seats <- lapply(seq_along(game$players),function(i) list(seat=i,name=o$player_names[i],
    active=!done && identical(as.integer(o$actor),as.integer(i)),viewer=i==seat,
    details=character(),hands=list()))
  center <- list();own <- list();status <- character()
  selectable <- your_turn && any(c("discard","play","claim") %in% legal$actions)
  if(type=="hearts") selectable <- your_turn && length(legal$cards)>0L
  if(type=="blackjack") {
    for(i in seq_along(seats)) {
      for(j in seq_along(o$hand_counts[[i]])) {
        cards <- if(i==seat) faces(o$hands[[j]]$cards) else if(done) faces(game$hands[[i]][[j]]$cards) else backs(o$hand_counts[[i]][j])
        label <- if(i==seat) ui("Hand %s | Total %s | Wager %s",language,j,
          blackjack_total(o$hands[[j]]$cards)$total,o$hands[[j]]$bet) else paste(j)
        hand <- zone(paste0("hand_",j),label,cards)
        hand$active <- your_turn && j==o$active_hand
        if(i==seat) own[[j]] <- hand else seats[[i]]$hands[[j]] <- hand
      }
      seats[[i]]$details <- ui("Stacks: %s",language,o$stacks[i])
    }
    center <- list(zone("dealer",ui("Dealer",language),faces(o$dealer)))
    status <- ui("Round %s | Base wager %s",language,o$round_number,o$wagers[seat])
  } else {
    counts <- if(type=="mus") rep(4L,length(seats)) else o$hand_counts
    revealed <- if(type %in% c("holdem","mus")) console_revealed_hands(game) else integer()
    for(i in seq_along(seats)) {
      cards <- if(i==seat) faces(o$hole) else if(i %in% revealed) faces(game$players[[i]]$hand) else backs(counts[i])
      if(i==seat) own <- list(zone("hand",ui("Your cards",language),cards,selectable)) else
        seats[[i]]$hands <- list(zone(paste0("seat_",i),"",cards))
      if(type=="holdem") seats[[i]]$details <- c(ui("Stacks: %s",language,o$stacks[i]),
        if(i==seat) ui("Already in this round: %s",language,o$round_bets[i]),if(o$folded[i]) ui("folded",language))
      if(type %in% c("mus","scopa")) seats[[i]]$details <- paste0(ui("Side %s",language,o$teams[i])," | ",o$scores[o$teams[i]])
      if(type=="liar") seats[[i]]$details <- as.character(counts[i])
      if(type=="hearts") seats[[i]]$details <- ui("Score: %s",language,o$scores[i])
    }
    if(type=="holdem") {
      center <- list(zone("board",ui("Board",language),faces(o$board)))
      status <- c(ui("Hand %s | Dealer %s | Blinds %s / %s",language,o$hand_number,
        o$player_names[o$dealer],game$small_blind,game$big_blind),
        ui("Pot %s  |  To call %s  |  Your stack %s",language,o$pot,
          if(done) 0 else if(your_turn) legal$to_call else max(0,game$current_bet-o$round_bets[seat]),o$stacks[seat]))
    }
    if(type=="mus") status <- c(ui(toupper(o$phase),language),ui("Stake %s",language,if(o$ordago) "ORDAGO" else o$wager))
    if(type=="scopa") {
      center <- list(zone("table",ui("Table cards",language),faces(o$table_cards)))
      status <- ui("Deal %s | Stock %s | Scores %s",language,o$hand_number,o$stock_count,paste(o$scores,collapse=" : "))
    }
    if(type=="liar") {
      center <- list(zone("pile",ui("Pile %s | Declared rank %s",language,o$pile_count,
        if(is.null(o$rank)) ui("choose a rank",language) else o$rank),backs(as.integer(o$pile_count>0))))
      status <- ui("Deal %s",language,o$deal_number)
      if(!is.null(o$claim)) status <- c(status,ui("Claim: %s | Rank: %s | Cards: %s",language,
        o$player_names[o$claim$player],o$claim$rank,o$claim$count))
      challenges <- Filter(function(event) event$action=="challenge",o$history)
      if(length(challenges)) {
        reveal <- utils::tail(challenges,1)[[1]]
        center[[2]] <- zone("reveal",ui("Latest batch revealed",language),faces(reveal$cards))
        status <- c(status,ui(if(reveal$caught) "Caught bluff" else "Truthful claim",language),
          ui("Pickup: %s | Cards: %s",language,o$player_names[reveal$picker],reveal$pickup_count))
      }
    }
    if(type=="hearts") {
      own[[1L]]$eligible <- legal$cards
      trick_zone <- function(id,label,plays) {
        z <- zone(id,label,faces(lapply(plays,`[[`,"card")))
        z$card_labels <- o$player_names[vapply(plays,`[[`,0,"seat")]
        z
      }
      if(o$phase=="pass") {
        direction_key <- switch(o$pass_direction,left="Pass left",right="Pass right",across="Pass across")
        status <- c(ui("Deal %s",language,o$hand_number),ui(direction_key,language))
      } else {
        status <- c(ui("Deal %s",language,o$hand_number),
          if(!done && o$pass_direction=="hold") ui("Hold (no pass)",language),
          ui(if(o$hearts_broken) "Hearts have been broken" else "Hearts have not been broken",language))
        if(!done) center <- list(trick_zone("trick",ui("Current trick",language),o$trick))
        if(!is.null(o$last_trick)) {
          last <- o$last_trick
          center <- c(center,list(trick_zone("last_trick",
            ui("Trick won by %s (%s points)",language,o$player_names[last$winner],last$points),last$plays)))
        }
      }
    }
  }
  history <- lapply(utils::tail(o$history,4L),function(event) {
    i <- event$player
    if(is.null(i) || length(i)!=1L || is.na(i) || i<1 || i>length(seats)) return(NULL)
    if(type=="liar" && event$action=="claim") return(ui("Claim: %s | Rank: %s | Cards: %s",language,o$player_names[i],event$rank,event$count))
    detail <- if(!is.null(event$amount) && length(event$amount)==1L) paste0(" ",event$amount) else ""
    if(!is.null(event$discard_count)) detail <- paste0(" ",event$discard_count," ",ui("cards",language))
    paste0(o$player_names[i]," / ",action_label(event$action,language),detail)
  })
  history <- Filter(Negate(is.null),history)
  result <- if(done) table_result_text(game,language) else character()
  continuation <- table_continuation(game,seat)
  if(!is.null(continuation$message)) result <- c(result,ui(continuation$message,language))
  selection_limit <- if(!selectable) 0L else switch(type,scopa=1L,liar=legal$max_cards,
    hearts=if(o$phase=="pass") 3L else 1L,4L)
  list(game_type=type,phase=if(is.null(o$phase)) o$street else o$phase,
    viewer=seat,actor=o$actor,seats=seats,center=center,own=own,status=status,
    your_turn=your_turn,hand_complete=done,complete=game_complete(game),
    can_next=continuation$available,continue_label=ui(continuation$label,language),
    next_wager=if(type=="blackjack" && done && continuation$available)
      list(value=min(o$wagers[seat],o$stacks[seat]),maximum=o$stacks[seat]) else NULL,
    selection_limit=selection_limit,
    legal=legal,result=result,history=history,language=language)
}

table_result_text <- function(game,language) {
  if(inherits(game,"hearts_game")) return(hearts_summary_text(game_result(game),language))
  if(inherits(game,"liar_game")) return(ui("Winner: %s",language,game$players[[game$winner]]$name))
  if(inherits(game,"blackjack_game")) return(vapply(game$results,function(r)
    ui("Hand %s: %s | Returned %s",language,paste0(game$players[[r$player]]$name," / ",r$hand),ui(r$outcome,language),r$returned),""))
  if(inherits(game,"scopa_game")) return(console_scopa_end(game,console_player(language=language)))
  if(inherits(game,"mus_game")) return(c(ui("Scores %s : %s",language,game$scores[1],game$scores[2]),
    if(game$complete) ui("Winner: %s",language,paste(vapply(game$players[mus_team(1:4)==game$winner],`[[`,"","name"),collapse=" & "))))
  vapply(Filter(function(pot) !pot$uncalled,game$pots),function(pot) {
    names <- vapply(game$players[pot$winners],`[[`,"","name")
    key <- if(length(names)>1L) "%s split %s %s%s." else if(tolower(names)=="you") "%s win %s %s%s." else "%s wins %s %s%s."
    ui(key,language,paste(names,collapse=" & "),ui("pot",language),pot$amount,"")
  },"")
}

#' Translate a table interaction into a canonical engine decision
#' @param view A current game_table_view().
#' @param action One of the current canonical legal actions.
#' @param selected Selected own-hand positions, never table-card positions.
#' @param amount Total street contribution in Poker, or total Mus stake.
#' @param rank Declared Mentiroso rank.
#' @param capture Scopa capture-option index for the selected hand card.
#' @return A decision for game_action(). The engine remains the authority on
#' legality; this function does not apply the decision or alter the view.
#' @export
table_decision <- function(view,action,selected=integer(),amount=NULL,rank=NULL,capture=NULL) {
  if(!isTRUE(view$your_turn) || length(action)!=1L || is.na(action) || !action %in% view$legal$actions)
    stop("Choose one of the listed legal actions")
  if(!is.numeric(selected) || anyNA(selected)) stop("Select valid hand positions")
  if(view$game_type=="hearts") {
    if(length(selected)!=view$selection_limit || anyDuplicated(selected) || !all(selected %in% view$legal$cards))
      stop("Select the required number of legal cards")
    return(list(action=action,cards=selected))
  }
  if(action=="play") {
    if(length(selected)!=1L) stop("Choose a listed hand position")
    validate_positions(selected,length(view$legal$captures))
    options <- view$legal$captures[[selected]]
    if(is.null(capture) || !length(capture) || is.na(capture) || capture==0) {
      if(length(options)>1L) stop("Choose a capture option")
      capture <- 1L
    }
    return(list(action="play",cards=selected,amount=capture))
  }
  if(action=="claim") return(list(action="claim",cards=selected,amount=rank))
  if(action=="discard") return(list(action="discard",cards=selected))
  if(action %in% c("raise","bet")) return(list(action=action,amount=amount))
  list(action=action)
}
