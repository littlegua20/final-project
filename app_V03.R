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
is_five_card <- function(hand) nrow(hand) >= 5 && score(hand) <= 21

# Exact finite-deck Bellman EV, in units of the bet.
rank_id <- function(h) pmin(match(h$rank, c('A', as.character(2:10), 'J','Q','K')), 10L)
counts <- function(h) tabulate(rank_id(h), nbins=10L)
hand_score <- function(raw, aces) raw + if (aces > 0 && raw <= 11) 10 else 0
hole_weights <- function(c, up) {
  w <- c
  if (up == 1) w[10] <- 0
  if (up == 10) w[1] <- 0
  w / sum(w)
}
# Conditional on dealer peek showing no natural; hidden card remains unknown.
next_probs <- function(c, up) (c - hole_weights(c, up))/(sum(c)-1)
calc_bust_prob <- function(hand, deck, dealer_up) {
  c <- counts(deck); up <- rank_id(dealer_up)
  r <- rank_id(hand)
  sum(next_probs(c, up) * vapply(1:10, function(j)
    hand_score(sum(r)+j, sum(r==1)+(j==1)) > 21, logical(1)))
}
calc_ev <- function(player, dealer_up, unknown_pool) {
  up <- rank_id(dealer_up); r <- rank_id(player); c0 <- counts(unknown_pool)
  dm <- new.env(hash=TRUE, parent=emptyenv())
  pm <- new.env(hash=TRUE, parent=emptyenv())
  # Dealer distribution: 17..21 and bust; S17, without replacement.
  dealer <- function(raw, aces, c) {
    sc <- hand_score(raw, aces)
    if (sc >= 17) { z <- numeric(6); z[if(sc>21) 6 else sc-16] <- 1; return(z) }
    key <- paste(c(raw, aces, c), collapse=',')
    if (exists(key, dm, inherits=FALSE)) return(dm[[key]])
    z <- numeric(6); n <- sum(c)
    for(j in which(c>0)) { d <- c; d[j] <- d[j]-1; z <- z + c[j]/n * dealer(raw+j, aces+(j==1), d) }
    dm[[key]] <- z; z
  }
  stand <- function(sc, c) {
    w <- hole_weights(c, up); z <- 0
    payoff <- c(sign(sc-(17:21)), 1)
    for(h in which(w>0)) { d <- c; d[h] <- d[h]-1
      z <- z + w[h]*sum(payoff*dealer(up+h, (up==1)+(h==1), d)) }
    z
  }
  value <- function(raw, aces, n, c) {
    sc <- hand_score(raw, aces)
    if(sc>21) return(list(value=-1, stand=NA_real_, hit=NA_real_))
    if(n>=5) return(list(value=2, stand=NA_real_, hit=NA_real_))
    key <- paste(c(raw, aces, n, c), collapse=',')
    if(exists(key, pm, inherits=FALSE)) return(pm[[key]])
    st <- stand(sc,c); hi <- 0; p <- next_probs(c,up)
    for(j in which(p>0)) { d <- c; d[j] <- d[j]-1
      hi <- hi + p[j]*value(raw+j, aces+(j==1), n+1,d)$value }
    z <- list(stand=st, hit=hi, value=max(st,hi)); pm[[key]] <- z; z
  }
  value(sum(r),sum(r==1),length(r),c0)
}
initial_ev <- function(player, dealer_up, unknown_pool) {
  if(natural(player)) return(1.5)
  c <- counts(unknown_pool); up <- rank_id(dealer_up)
  p <- if(up==1) c[10]/sum(c) else if(up==10) c[1]/sum(c) else 0
  if(p==1) return(-1)
  -p + (1-p)*calc_ev(player,dealer_up,unknown_pool)$value
}

card_ui <- function(rank, suit, hidden = FALSE) {
  if (hidden) {
    return(div(class = 'playing-card card-back', span('◆')))
  }
  is_red <- suit %in% c('♥', '♦')
  div(class = paste('playing-card', if (is_red) 'red-card' else 'black-card'),
      div(class = 'card-top', rank),
      div(class = 'card-suit', suit))
}

ui <- fluidPage(
  tags$head(tags$style(HTML("
    body { background-color: #133c29; color: #f8f9fa; font-family: 'Segoe UI', 'Microsoft JhengHei', sans-serif; }
    .main-container { max-width: 1280px; margin: 20px auto; padding: 0 15px; }
    .header-bar { border-bottom: 2px solid #2d6a4f; padding-bottom: 12px; margin-bottom: 20px; }
    .header-title { font-size: 28px; font-weight: 800; letter-spacing: 1px; margin: 0; }
    .modal-content { background-color: #1b4d36; color: #f8f9fa; }
    .modal-header, .modal-footer { border-color: #40916c; }
    .header-sub { color: #b7e4c7; font-size: 14px; margin-top: 4px; }
    .panel-box { background-color: #1b4d36; border: 1px solid #2d6a4f; border-radius: 10px; padding: 18px; margin-bottom: 18px; }
    .bet-row { display: flex; align-items: center; justify-content: space-between; flex-wrap: wrap; gap: 15px; }
    .game-controls { display: flex; align-items: flex-end; gap: 12px; flex-wrap: wrap; }
    .game-controls .form-group { margin-bottom: 0; }
    .game-controls .btn-action { min-height: 38px; }
    .chips-display { font-size: 22px; font-weight: 700; color: #ffd166; }
    .cards-area { display: flex; gap: 12px; min-height: 125px; margin: 12px 0; flex-wrap: wrap; }
    .playing-card { width: 82px; height: 118px; background: #ffffff; border-radius: 8px; padding: 8px 10px;
                    box-shadow: 0 4px 8px rgba(0,0,0,0.3); display: flex; flex-direction: column; justify-content: space-between; }
    .red-card { color: #d62828; }
    .black-card { color: #1d3557; }
    .card-top { font-size: 22px; font-weight: 800; line-height: 1; }
    .card-suit { font-size: 26px; align-self: flex-start; }
    .card-back { background: #1d3557; border: 3px solid #ffffff; color: #ffffff; align-items: center; justify-content: center; font-size: 24px; }
    .badge-safe { background-color: #2d6a4f; color: #ffffff; padding: 3px 8px; border-radius: 5px; font-weight: 700; }
    .badge-warn { background-color: #e63946; color: #ffffff; padding: 3px 8px; border-radius: 5px; font-weight: 700; }
    .btn-action { font-weight: 700; border-radius: 6px; padding: 8px 18px; border: none; }
    .btn-bet { background-color: #2ecc71; color: #0b291b; }
    .btn-hit { background-color: #3a86ff; color: #ffffff; }
    .btn-stand { background-color: #ffb703; color: #1d1e2c; }
    .status-banner { background-color: #143d2b; border: 1px solid #40916c; border-radius: 8px; padding: 14px; font-size: 16px; font-weight: 600; margin-top: 15px; min-height: 52px; }
    .table { color: #e9ecef; font-size: 13px; }
    .record-table-wrap { display: block; width: 100%; max-width: 100%; min-width: 0; overflow-x: auto; overflow-y: hidden; box-sizing: border-box; }
    .record-table-wrap > div { display: block; width: 100%; min-width: 0; max-width: 100%; }
    .record-table-wrap table { width: 100% !important; table-layout: auto !important; margin: 0 !important; font-size: 13px; }
    #round_log table { min-width: 430px !important; }
    #research_log table { min-width: 360px !important; }
    #round_log th, #round_log td, #research_log th, #research_log td { white-space: nowrap !important; word-break: normal !important; overflow-wrap: normal !important; padding: 7px 5px !important; vertical-align: middle !important; text-align: center !important; }
    .record-table-wrap th { font-weight: 600; }
    .record-panel { display: block; width: 100%; max-width: 100%; min-width: 0; box-sizing: border-box; overflow: hidden; }
    .record-panel h5 { margin-top: 4px; margin-bottom: 14px; font-size: 16px; }


    .table > thead > tr > th { border-bottom: 1px solid #40916c; color: #b7e4c7; }
    .table > tbody > tr > td { border-top: 1px solid #2d6a4f; color: #f8f9fa; }
    .table-striped > tbody > tr:nth-of-type(odd) { background-color: #143d2b; }
    .table-striped > tbody > tr:nth-of-type(even) { background-color: #1b4d36; }
  "))),
  div(class = 'main-container',
      div(class = 'header-bar',
          h1(class = 'header-title', 'BLACKJACK | 21 點決策分析系統'),
          div(class = 'header-sub', '籌碼賠率 × 過五關（2倍獎金） × 即時條件爆牌率 × 期望值決策輔助'),
          actionButton('rules', '遊戲規則', class = 'btn-action', style = 'margin-top:10px;')
      ),
      div(class = 'panel-box bet-row',
          div(class = 'chips-display', textOutput('chips_text', inline = TRUE)),
          div(class = 'game-controls',
              numericInput('bet_amt', '本局下注金額：', value = 100, min = 10, step = 10, width = '160px'),
              actionButton('deal', '下注並開始新一局', class = 'btn-action btn-bet'),
              actionButton('hit', '抽牌 Hit', class = 'btn-action btn-hit'),
              actionButton('stand', '停牌 Stand', class = 'btn-action btn-stand')
          )
      ),
      fluidRow(
        column(5,
               div(style = 'padding: 10px 5px;',
                   h3('莊家 Dealer', style = 'font-weight:700; margin-top:0;'),
                   uiOutput('dealer_cards'),
                   div(textOutput('dealer_info'), style = 'color:#b7e4c7; font-size:15px; margin-bottom:20px;'),
                   hr(style = 'border-color: #2d6a4f;'),
                   h3('玩家 Player', style = 'font-weight:700;'),
                   uiOutput('player_cards'),
                   div(textOutput('player_info'), style = 'color:#b7e4c7; font-size:15px; margin-bottom:18px;'),
                   div(class = 'status-banner', textOutput('msg'))
               )
        ),
        column(7,
               div(class = 'panel-box',
                   h4('📊 即時機率與期望值分析', style = 'font-weight:700; margin-top:0; color:#ffd166;'),
                   p('依據未知牌池即時計算條件機率與遞迴期望值（含過五關 2 倍獎金）', style = 'font-size:13px; color:#b7e4c7;'),
                   hr(style = 'border-color: #2d6a4f;'),
                   uiOutput('ev_panel'),
                   hr(style = 'border-color: #2d6a4f;'),
                   div(class = 'record-panel',
                       h5('📜 歷局遊戲紀錄（近 5 局）', style = 'font-weight:700; color:#b7e4c7;'),
                       uiOutput('round_summary'),
                       div(class = 'record-table-wrap', tableOutput('round_log')),
                       hr(style = 'border-color: #2d6a4f;'),
                       h5('每局初始期望值與實際損益（研究驗證）', style = 'font-weight:700; color:#b7e4c7;'),
                       p('僅顯示已結算牌局；初始期望值以本局下注金額計算。', style = 'font-size:12px; color:#b7e4c7;'),
                       div(class = 'record-table-wrap', style = 'max-height:260px; overflow-y:auto;', tableOutput('research_log'))
                   )
               )
        )
      )
  )
)

server <- function(input, output, session) {
  g <- reactiveValues(
    exited = FALSE,
    bankrupt = FALSE,
    chips = 1000,
    initial = NA_real_,
    before = 1000,
    rounds = data.frame(Round=integer(), Bet=numeric(), InitialEV=numeric(), Profit=numeric(), Balance=numeric()),
    bet = 100,
    deck = NULL,
    player = NULL,
    dealer = NULL,
    over = TRUE,
    msg = '請輸入下注金額並點擊「下注並開始新一局」。',
    log = data.frame(局數 = integer(), 點數 = integer(), 張數 = integer(), 爆牌率 = character(), 決策 = character(), stringsAsFactors = FALSE)
  )
  
  show_bankruptcy <- function() {
    showModal(modalDialog(
      title = '破產了！',
      p(sprintf('目前剩餘籌碼：%g 點，已不足最低下注金額 10 點。', g$chips)),
      p('是否清除本次遊戲紀錄，恢復 1000 點籌碼並重新開始？'),
      easyClose = FALSE,
      footer = tagList(actionButton('restart_game', '重新開始', class = 'btn-success'),
                       actionButton('exit_game', '退出遊戲', class = 'btn-danger'))
    ))
  }
  observeEvent(input$rules, {
    if (g$exited || g$bankrupt) return()
    showModal(modalDialog(title = '遊戲規則', size = 'l', easyClose = TRUE,
      tags$ol(
        tags$li('每次開始遊戲有 1000 點虛擬籌碼。每局下注至少 10 點，須為整數且不得超過剩餘籌碼。'),
        tags$li('每局重新洗一副 52 張牌，不放回抽牌。玩家兩張明牌，莊家一張明牌及一張暗牌。'),
        tags$li('A 算 1 或 11 點；J、Q、K 算 10 點；其餘依牌面點數。超過 21 點即爆牌。'),
        tags$li('玩家可選擇抽牌或停牌，非起手的 21 點仍可選擇抽牌。莊家未滿 17 點必須抽牌，17 點以上停牌（含軟 17）。'),
        tags$li('起手兩張牌為 21 點即 Blackjack，玩家淨賺下注的 1.5 倍，即使雙方同時 Blackjack 亦然。只有莊家 Blackjack 時玩家輸掉下注。'),
        tags$li('過五關：玩家取得五張牌且未爆牌，立即獲勝，淨賺下注的 2 倍。'),
        tags$li('一般結算：玩家爆牌即輸；否則莊家爆牌或玩家點數較高則贏，淨賺下注的 1 倍；點數相同退回本金；輸牌損失下注。'),
        tags$li('不提供分牌、加倍或保險。即時面板顯示下一張爆牌機率及抽牌、停牌的每單位下注期望值，供決策參考。'),
        tags$li('研究驗證表格於結算後顯示初始期望損益及實際損益。籌碼不足 10 點時可重新開始或退出遊戲。')
      ), footer = modalButton('關閉')))
  })
  observeEvent(input$restart_game, {
    if (!g$bankrupt || g$exited) return()
    g$chips <- 1000; g$before <- 1000; g$bet <- 100
    g$initial <- NA_real_; g$deck <- NULL; g$player <- NULL; g$dealer <- NULL
    g$over <- TRUE; g$bankrupt <- FALSE
    g$rounds <- g$rounds[0, , drop = FALSE]
    g$log <- g$log[0, , drop = FALSE]
    g$msg <- '已重新開始，請下注。'
    updateNumericInput(session, 'bet_amt', value = 100)
    removeModal()
  })
  observeEvent(input$exit_game, {
    if (!g$bankrupt || g$exited) return()
    g$exited <- TRUE
    showModal(modalDialog(title = '已退出遊戲', p('本次遊戲已結束，您可以關閉此視窗。'),
      easyClose = FALSE, footer = NULL))
    session$onFlushed(function() session$close(), once = TRUE)
  })

  record_round <- function() {
    g$rounds <- rbind(g$rounds, data.frame(Round=nrow(g$rounds)+1L,
      Bet=g$bet, InitialEV=g$initial, Profit=g$chips-g$before, Balance=g$chips))
    if (g$chips < 10) {
      g$bankrupt <- TRUE
      show_bankruptcy()
    }
  }
  output$round_log <- renderTable({
    rows <- head(g$rounds[rev(seq_len(nrow(g$rounds))), , drop = FALSE], 5)
    if (nrow(rows) == 0) return(NULL)
    data.frame(
      局數 = rows$Round,
      下注金額 = sprintf('%g', rows$Bet),
      勝負 = ifelse(rows$Profit > 0, '贏', ifelse(rows$Profit < 0, '輸', '平手')),
      實際損益 = ifelse(rows$Profit == 0, '0', sprintf('%+g', rows$Profit)),
      結算後籌碼 = sprintf('%g', rows$Balance),
      check.names = FALSE
    )
  }, striped = TRUE, bordered = FALSE, spacing = 'xs', width = '100%', align = 'ccccc')
  output$research_log <- renderTable({
    rows <- g$rounds[rev(seq_len(nrow(g$rounds))), , drop = FALSE]
    if (nrow(rows) == 0) return(NULL)
    data.frame(
      局數 = rows$Round,
      下注金額 = sprintf('%g', rows$Bet),
      初始期望值 = sprintf('%.3f', rows$InitialEV),
      實際損益 = ifelse(rows$Profit == 0, '0', sprintf('%+g', rows$Profit)),
      check.names = FALSE
    )
  }, striped = TRUE, bordered = FALSE, spacing = 'xs', width = '100%', align = 'cccc')
  output$round_summary <- renderUI({
    current_round <- nrow(g$rounds) + if (g$over) 0L else 1L
    tagList(
      p(strong('目前局數：'), if (current_round == 0L) '尚未開始' else sprintf('第 %d 局', current_round)),
      p(strong('目前剩餘籌碼：'), sprintf('%g 點', g$chips))
    )
  })
  log_decision <- function(action_name) {
    if (is.null(g$player) || is.null(g$dealer) || is.null(g$deck)) return()
    unknown_pool <- rbind(g$deck, g$dealer[2, , drop = FALSE])
    bp <- calc_bust_prob(g$player, unknown_pool, g$dealer[1,,drop=FALSE])
    new_row <- data.frame(
      局數 = nrow(g$rounds) + 1L,
      點數 = as.integer(score(g$player)),
      張數 = as.integer(nrow(g$player)),
      爆牌率 = sprintf('%.1f%%', bp * 100),
      決策 = action_name,
      stringsAsFactors = FALSE
    )
    g$log <- rbind(new_row, g$log)
  }
  
  observeEvent(input$deal, {
    if (g$exited || g$bankrupt || !g$over) return()
    bet_val <- input$bet_amt
    if (is.null(bet_val) || !is.finite(bet_val) || bet_val < 10 || bet_val != floor(bet_val)) {
      g$msg <- '請輸入至少 10 點的整數下注金額！'
      return()
    }
    if (bet_val > g$chips) {
      g$msg <- sprintf('籌碼不足！目前僅剩 %g 元，請調降下注金額。', g$chips)
      return()
    }
    g$before <- g$chips
    g$bet <- bet_val
    g$chips <- g$chips - bet_val
    d <- make_deck()
    g$player <- d[1:2, , drop = FALSE]
    g$dealer <- d[3:4, , drop = FALSE]
    g$deck <- d[-(1:4), , drop = FALSE]
    g$over <- FALSE
    
    g$initial <- g$bet * initial_ev(g$player, g$dealer[1,,drop=FALSE], rbind(g$deck,g$dealer[2,,drop=FALSE]))
    p_nat <- natural(g$player)
    d_nat <- natural(g$dealer)
    if (p_nat || d_nat) {
      g$over <- TRUE
      if (p_nat && d_nat) {
        g$chips <- g$chips + 2.5*g$bet
        g$msg <- sprintf('雙方皆為 Blackjack！玩家獲勝，取回 %g 點。', 2.5*g$bet)
      } else if (p_nat) {
        win_amt <- g$bet * 2.5
        g$chips <- g$chips + win_amt
        g$msg <- sprintf('天生 21 點 Blackjack！贏得 1.5 倍獎金（共取回 %g 元）。', win_amt)
      } else {
        g$msg <- sprintf('莊家天生 21 點 Blackjack！損失本局下注 %g 元。', g$bet)
      }
    } else {
      g$msg <- '請參考右側機率面板，選擇抽牌或停牌。'
    }
    if(g$over) {
      g$log <- rbind(data.frame(局數=nrow(g$rounds)+1L, 點數=as.integer(score(g$player)),
        張數=as.integer(nrow(g$player)), 爆牌率='—', 決策='Blackjack 自動結算',
        stringsAsFactors=FALSE), g$log)
      record_round()
    }
  })
  
  observeEvent(input$hit, {
    if (g$exited || g$bankrupt || g$over) return()
    log_decision('Hit 抽牌')
    g$player <- rbind(g$player, g$deck[1, , drop = FALSE])
    g$deck <- g$deck[-1, , drop = FALSE]
    p_sc <- score(g$player)
    
    if (p_sc > 21) {
      g$over <- TRUE
      g$msg <- sprintf('玩家 %d 點爆牌！損失下注 %g 元。', p_sc, g$bet)
    } else if (is_five_card(g$player)) {
      g$over <- TRUE
      win_total <- g$bet * 3 # 本金 1 倍 + 2 倍獎金
      g$chips <- g$chips + win_total
      g$msg <- sprintf('🎉 恭喜過五關（5 張牌共 %d 點）！獲得 2 倍獎金（共取回 %g 元）！', p_sc, win_total)
    } else if (p_sc == 21) {
      g$msg <- '玩家已達 21 點！仍可依期望值選擇抽牌或停牌。'
    } else if (nrow(g$player) == 4) {
      g$msg <- sprintf('目前已抽 4 張牌（%d 點），再抽一張不爆牌即可觸發「過五關 2 倍獎金」！', p_sc)
    } else {
      g$msg <- sprintf('玩家目前 %d 點（共 %d 張），請繼續選擇抽牌或停牌。', p_sc, nrow(g$player))
    }
    if(g$over) record_round()
  })
  
  observeEvent(input$stand, {
    if (g$exited || g$bankrupt || g$over) return()
    log_decision('Stand 停牌')
    g$over <- TRUE
    while (score(g$dealer) < 17 && nrow(g$deck) > 0) {
      g$dealer <- rbind(g$dealer, g$deck[1, , drop = FALSE])
      g$deck <- g$deck[-1, , drop = FALSE]
    }
    p_sc <- score(g$player)
    d_sc <- score(g$dealer)
    if (d_sc > 21 || p_sc > d_sc) {
      g$chips <- g$chips + g$bet * 2
      g$msg <- sprintf('玩家 %d 點勝莊家 %d 點！贏得 %g 元。', p_sc, d_sc, g$bet)
    } else if (p_sc < d_sc) {
      g$msg <- sprintf('玩家 %d 點負莊家 %d 點！損失 %g 元。', p_sc, d_sc, g$bet)
    } else {
      g$chips <- g$chips + g$bet
      g$msg <- sprintf('雙方同為 %d 點平手！退還本金 %g 元。', p_sc, g$bet)
    }
    record_round()
  })
  
  output$chips_text <- renderText({ sprintf('目前籌碼：%g 元', g$chips) })
  
  output$dealer_cards <- renderUI({
    if (is.null(g$dealer)) return(NULL)
    cards <- lapply(seq_len(nrow(g$dealer)), function(i) {
      hide <- (!g$over && i == 2)
      card_ui(g$dealer$rank[i], g$dealer$suit[i], hidden = hide)
    })
    div(class = 'cards-area', cards)
  })
  
  output$player_cards <- renderUI({
    if (is.null(g$player)) return(NULL)
    cards <- lapply(seq_len(nrow(g$player)), function(i) {
      card_ui(g$player$rank[i], g$player$suit[i], hidden = FALSE)
    })
    div(class = 'cards-area', cards)
  })
  
  output$dealer_info <- renderText({
    if (is.null(g$dealer)) return('')
    if (g$over) sprintf('莊家最終點數：%d', score(g$dealer))
    else sprintf('莊家明牌點數：%d', score(g$dealer[1, , drop = FALSE]))
  })
  
  output$player_info <- renderText({
    if (is.null(g$player)) return('')
    sprintf('玩家目前點數：%d（目前 %d 張牌）', score(g$player), nrow(g$player))
  })
  
  output$ev_panel <- renderUI({
    if (is.null(g$player) || is.null(g$dealer) || is.null(g$deck)) {
      return(p('尚未發牌，開始新局後將即時計算條件機率與期望值。', style = 'color:#adb5bd;'))
    }
    if (g$over) {
      return(p('本局已結束。點擊「下注並開始新一局」以重新計算。', style = 'color:#adb5bd;'))
    }
    unknown_pool <- rbind(g$deck, g$dealer[2, , drop = FALSE])
    bp <- calc_bust_prob(g$player, unknown_pool, g$dealer[1,,drop=FALSE])
    evs <- calc_ev(g$player, g$dealer[1, , drop = FALSE], unknown_pool)
    
    badge_cls <- if (bp >= 0.5) 'badge-warn' else 'badge-safe'
    is_4_cards <- (nrow(g$player) == 4)
    
    advice <- if (evs$hit > evs$stand) {
      if (is_4_cards) {
        sprintf('建議：Hit 抽牌（下一張不爆牌即過五關拿 2 倍獎金，成功率 %.1f%%！）', (1 - bp) * 100)
      } else {
        '建議：Hit 抽牌（抽牌期望值較高）'
      }
    } else {
      '建議：Stand 停牌（繼續抽牌期望值下降）'
    }
    advice_color <- if (evs$hit > evs$stand) '#81c784' else '#ffd166'
    
    tagList(
      p(strong('剩餘未知牌數：'), paste0(nrow(unknown_pool), ' 張')),
      p(strong('下一張爆牌機率：'), span(class = badge_cls, sprintf('%.1f%%', bp * 100))),
      p(strong('停牌期望值：'), sprintf('%+.3f', evs$stand)),
      p(strong('抽牌期望值：'), sprintf('%+.3f', evs$hit)),
      div(style = paste0('margin-top:10px;padding:10px;background:#143d2b;border-radius:6px;color:', advice_color, ';font-weight:700;'),
          advice)
    )
  })
  

}


shinyApp(ui, server)