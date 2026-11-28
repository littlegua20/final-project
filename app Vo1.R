library(shiny)

make_deck <- function() {
  d <- expand.grid(rank = c('A', as.character(2:10), 'J', 'Q', 'K'),
                   suit = c('♠', '♥', '♦', '♣'), stringsAsFactors = FALSE)
  d[sample(nrow(d)), , drop = FALSE]
}
score <- function(hand) {
  v <- match(hand$rank, c('A', as.character(2:10), 'J', 'Q', 'K'))
  total <- sum(pmin(v, 10))
  if (any(v == 1) && total + 10 <= 21) total <- total + 10
  total
}
natural <- function(hand) nrow(hand) == 2 && score(hand) == 21

ui <- fluidPage(
  tags$head(tags$style(HTML('
    body {background:#103d32;color:#fff;font-family:Arial,sans-serif;}
    .tabletop {max-width:850px;margin:30px auto;padding:28px;background:#175844;border:1px solid #44816b;border-radius:20px;}
    .playing-card {display:inline-flex;flex-direction:column;justify-content:space-between;width:76px;height:108px;background:#fff;color:#17251f;border-radius:9px;padding:9px;margin:5px;font-size:23px;font-weight:bold;box-shadow:0 3px 8px #0004;}
    .red {color:#c52836;} .back {background:#243d68;color:white;align-items:center;justify-content:center;border:4px solid white;}
    .status {background:#0d342b;padding:15px;border-radius:10px;margin:18px 0;font-size:18px;}
    .btn {margin:5px;padding:10px 22px;} .btn:disabled {opacity:.45;}
  '))),
  div(class='tabletop', h1('BLACKJACK | 21 點'), p('V0.1 · 基礎遊戲'),
      h3('莊家 Dealer'), uiOutput('dealer_cards'), textOutput('dealer_score'),
      tags$hr(), h3('玩家 Player'), uiOutput('player_cards'), textOutput('player_score'),
      div(class='status', textOutput('message')),
      actionButton('hit','Hit 抽牌',class='btn-warning'),
      actionButton('stand','Stand 停牌'), actionButton('new','開始新一局',class='btn-success'))
)

server <- function(input, output, session) {
  g <- reactiveValues(deck=NULL, player=NULL, dealer=NULL, finished=TRUE, message='')
  draw <- function() {
    stopifnot(nrow(g$deck) > 0)
    card <- g$deck[1, , drop=FALSE]
    g$deck <- g$deck[-1, , drop=FALSE]
    card
  }
  finish <- function(message) { g$finished <- TRUE; g$message <- message }
  settle <- function() {
    p <- score(g$player); d <- score(g$dealer)
    if (p > 21) finish('玩家爆牌，莊家獲勝。')
    else if (d > 21) finish('莊家爆牌，玩家獲勝！')
    else if (p > d) finish('玩家獲勝！')
    else if (p < d) finish('莊家獲勝。')
    else finish('平手（Push）。')
  }
  start <- function() {
    g$deck <- make_deck()
    p1 <- draw(); d1 <- draw(); p2 <- draw(); d2 <- draw()
    g$player <- rbind(p1,p2); g$dealer <- rbind(d1,d2)
    g$finished <- FALSE; g$message <- '請選擇抽牌或停牌。'
    if (natural(g$player) && natural(g$dealer)) finish('雙方 Blackjack，平手。')
    else if (natural(g$player)) finish('Blackjack！玩家獲勝。')
    else if (natural(g$dealer)) finish('莊家 Blackjack，莊家獲勝。')
  }
  dealer_turn <- function() {
    while (score(g$dealer) < 17) g$dealer <- rbind(g$dealer, draw())
    settle()
  }
  observeEvent(TRUE, start(), once=TRUE)
  observeEvent(input$new, { if (g$finished) start() }, ignoreInit=TRUE)
  observeEvent(input$hit, {
    if (!g$finished) {
      g$player <- rbind(g$player, draw())
      if (score(g$player)>21) settle()
      else if (score(g$player)==21) dealer_turn()
    }
  }, ignoreInit=TRUE)
  observeEvent(input$stand, { if (!g$finished) dealer_turn() }, ignoreInit=TRUE)
  cards <- function(hand, hide=FALSE) {
    tagList(lapply(seq_len(nrow(hand)), function(i) {
      if (hide && i==2) return(div(class='playing-card back', '◆'))
      div(class=paste('playing-card', if(hand$suit[i] %in% c('♥','♦')) 'red' else ''),
          span(hand$rank[i]), span(hand$suit[i]))
    }))
  }
  output$dealer_cards <- renderUI({req(g$dealer); cards(g$dealer,!g$finished)})
  output$player_cards <- renderUI({req(g$player); cards(g$player)})
  output$dealer_score <- renderText({req(g$dealer); if(g$finished) paste('點數：',score(g$dealer)) else paste('明牌點數：',score(g$dealer[1,,drop=FALSE]))})
  output$player_score <- renderText({req(g$player); paste('點數：',score(g$player))})
  output$message <- renderText(g$message)

}
shinyApp(ui, server)
