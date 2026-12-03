install.packages("shiny")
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

# 計算剩餘未知牌池中的精確爆牌機率
calc_bust_prob <- function(hand, deck) {
  if (is.null(hand) || is.null(deck) || nrow(deck) == 0) return(0)
  if (score(hand) >= 21) return(1)
  bust_count <- sum(vapply(seq_len(nrow(deck)), function(i) {
    score(rbind(hand, deck[i, , drop = FALSE])) > 21
  }, logical(1)))
  bust_count / nrow(deck)
}

# 輔助函式：給定一組模擬牌序，計算莊家補牌後的最終點數
sim_dealer_final <- function(dealer_upcard, sim_deck, start_idx = 1) {
  d_hand <- dealer_upcard
  idx <- start_idx
  while (score(d_hand) < 17 && idx <= nrow(sim_deck)) {
    d_hand <- rbind(d_hand, sim_deck[idx, , drop = FALSE])
    idx <- idx + 1
  }
  score(d_hand)
}

# 同時計算「停牌 (Stand)」與「抽牌 (Hit)」期望值（使用相同隨機牌序消除雜訊，並模擬後續合理補牌）
calc_evs <- function(hand, dealer_upcard, deck, n_sim = 600) {
  p_sc <- score(hand)
  if (p_sc > 21) return(list(stand = -1, hit = -1))
  if (nrow(deck) == 0) return(list(stand = 0, hit = -1))
  
  # 決定繼續補牌的安全門檻（莊家明牌弱時 13 點以上可停，明牌強時補到 17 點）
  d_up_val <- score(dealer_upcard)
  stop_threshold <- if (d_up_val %in% 2:6) 13 else 17
  
  stand_outcomes <- numeric(n_sim)
  hit_outcomes <- numeric(n_sim)
  
  for (i in seq_len(n_sim)) {
    sim_deck <- deck[sample(nrow(deck)), , drop = FALSE]
    
    # 1. 模擬「現在就停牌 (Stand)」的結果
    d_final_stand <- sim_dealer_final(dealer_upcard, sim_deck, start_idx = 1)
    if (d_final_stand > 21 || p_sc > d_final_stand) stand_outcomes[i] <- 1
    else if (p_sc < d_final_stand) stand_outcomes[i] <- -1
    else stand_outcomes[i] <- 0
    
    # 2. 模擬「選擇抽牌 (Hit)」的結果（至少抽一張，若點數仍太小則繼續合理補牌至門檻）
    p_hand_hit <- rbind(hand, sim_deck[1, , drop = FALSE])
    idx <- 2
    while (score(p_hand_hit) < stop_threshold && idx <= nrow(sim_deck)) {
      p_hand_hit <- rbind(p_hand_hit, sim_deck[idx, , drop = FALSE])
      idx <- idx + 1
    }
    p_final_hit <- score(p_hand_hit)
    
    if (p_final_hit > 21) {
      hit_outcomes[i] <- -1
    } else {
      d_final_hit <- sim_dealer_final(dealer_upcard, sim_deck, start_idx = idx)
      if (d_final_hit > 21 || p_final_hit > d_final_hit) hit_outcomes[i] <- 1
      else if (p_final_hit < d_final_hit) hit_outcomes[i] <- -1
      else hit_outcomes[i] <- 0
    }
  }
  
  list(stand = mean(stand_outcomes), hit = mean(hit_outcomes))
}

ui <- fluidPage(
  tags$head(tags$style(HTML('
    body {background:#103d32;color:#fff;font-family:Arial,sans-serif;}
    .tabletop {max-width:920px;margin:25px auto;padding:28px;background:#175844;border:1px solid #44816b;border-radius:20px;}
    .playing-card {display:inline-flex;flex-direction:column;justify-content:space-between;width:74px;height:104px;background:#fff;color:#17251f;border-radius:9px;padding:9px;margin:5px;font-size:22px;font-weight:bold;box-shadow:0 3px 8px #0004;}
    .red {color:#c52836;} .back {background:#243d68;color:white;align-items:center;justify-content:center;border:4px solid white;}
    .status {background:#0d342b;padding:14px;border-radius:10px;margin:16px 0;font-size:17px;}
    .stat-box {background:#0d342b;padding:16px;border-radius:12px;border:1px solid #2e6f59;margin-top:10px;}
    .chip-bar {display:flex;justify-content:space-between;align-items:center;background:#0d342b;padding:12px 18px;border-radius:10px;margin-bottom:16px;}
    .btn {margin:4px;padding:9px 20px;font-weight:bold;}
    .badge-safe {background:#2e7d32;padding:4px 10px;border-radius:6px;}
    .badge-warn {background:#f57c00;padding:4px 10px;border-radius:6px;}
    .badge-danger {background:#c62828;padding:4px 10px;border-radius:6px;}
  '))),
  div(class='tabletop',
      h1('BLACKJACK | 21 點決策分析系統'),
      p('V0.2 · 籌碼賠率 × 即時條件爆牌率 × 期望值 (EV) 決策輔助'),
      
      div(class='chip-bar',
          div(style='font-size:18px;', strong('目前籌碼：'), textOutput('chips_text', inline=TRUE)),
          div(style='display:flex;align-items:center;gap:10px;',
              numericInput('bet_input', '本局下注金額：', value = 100, min = 10, max = 1000, step = 10, width = '140px'),
              actionButton('new', '下注並開始新一局', class='btn-success')
          )
      ),
      
      fluidRow(
        column(7,
               h3('莊家 Dealer'), uiOutput('dealer_cards'), textOutput('dealer_score'),
               tags$hr(),
               h3('玩家 Player'), uiOutput('player_cards'), textOutput('player_score'),
               div(class='status', textOutput('message')),
               actionButton('hit', 'Hit 抽牌', class='btn-warning'),
               actionButton('stand', 'Stand 停牌', class='btn-primary')
        ),
        column(5,
               div(class='stat-box',
                   h4('📊 即時機率與期望值分析', style='margin-top:0;color:#80cbc4;'),
                   p(style='font-size:13px;color:#b2dfdb;', '依據未知牌池即時計算條件機率與模擬期望值'),
                   tags$hr(style='border-color:#2e6f59;'),
                   uiOutput('prob_panel'),
                   tags$hr(style='border-color:#2e6f59;'),
                   h5('📝 玩家決策紀錄（近 5 次）'),
                   tableOutput('decision_log')
               )
        )
      )
  )
)

server <- function(input, output, session) {
  g <- reactiveValues(
    deck = NULL, player = NULL, dealer = NULL,
    finished = TRUE, message = '請設定下注金額並點擊「下注並開始新一局」。',
    chips = 1000, current_bet = 100,
    log = data.frame(點數 = integer(), 爆牌率 = character(), 選擇 = character(), stringsAsFactors = FALSE)
  )
  
  draw <- function() {
    stopifnot(nrow(g$deck) > 0)
    card <- g$deck[1, , drop = FALSE]
    g$deck <- g$deck[-1, , drop = FALSE]
    card
  }
  
  record_decision <- function(action_label) {
    if (is.null(g$player) || g$finished) return()
    unknown_pool <- rbind(g$deck, g$dealer[2, , drop = FALSE])
    p_sc <- score(g$player)
    b_prob <- calc_bust_prob(g$player, unknown_pool)
    new_row <- data.frame(
      點數 = p_sc,
      爆牌率 = sprintf('%.1f%%', b_prob * 100),
      選擇 = action_label,
      stringsAsFactors = FALSE
    )
    g$log <- rbind(new_row, g$log)
  }
  
  finish <- function(msg, payout_mult = 0) {
    g$finished <- TRUE
    g$chips <- g$chips + round(g$current_bet * payout_mult)
    g$message <- msg
  }
  
  settle <- function() {
    p <- score(g$player); d <- score(g$dealer)
    if (p > 21) finish(paste0('玩家爆牌，莊家獲勝。（-', g$current_bet, ' 籌碼）'), -1)
    else if (d > 21) finish(paste0('莊家爆牌，玩家獲勝！（+', g$current_bet, ' 籌碼）'), 1)
    else if (p > d) finish(paste0('玩家獲勝！（+', g$current_bet, ' 籌碼）'), 1)
    else if (p < d) finish(paste0('莊家獲勝。（-', g$current_bet, ' 籌碼）'), -1)
    else finish('平手（Push），退回下注籌碼。', 0)
  }
  
  start <- function() {
    bet <- input$bet_input
    if (is.na(bet) || bet <= 0) { g$message <- '請輸入有效的下注金額！'; return() }
    if (g$chips <= 0) { g$chips <- 1000; g$message <- '籌碼已歸零，系統自動補充 1000 籌碼！' }
    if (bet > g$chips) { g$message <- '籌碼不足，請調降下注金額！'; return() }
    
    g$current_bet <- bet
    g$deck <- make_deck()
    p1 <- draw(); d1 <- draw(); p2 <- draw(); d2 <- draw()
    g$player <- rbind(p1, p2); g$dealer <- rbind(d1, d2)
    g$finished <- FALSE
    g$message <- '請參考右側機率面板，選擇抽牌或停牌。'
    
    if (natural(g$player) && natural(g$dealer)) {
      finish('雙方皆為起手 Blackjack，平手（Push）。', 0)
    } else if (natural(g$player)) {
      win_amt <- round(g$current_bet * 1.5)
      finish(paste0('起手 Blackjack！享 3:2 賠率獲勝（+', win_amt, ' 籌碼）'), 1.5)
    } else if (natural(g$dealer)) {
      finish(paste0('莊家起手 Blackjack，莊家獲勝。（-', g$current_bet, ' 籌碼）'), -1)
    }
  }
  
  dealer_turn <- function() {
    while (score(g$dealer) < 17) g$dealer <- rbind(g$dealer, draw())
    settle()
  }
  
  observeEvent(input$new, { if (g$finished) start() }, ignoreInit = TRUE)
  
  observeEvent(input$hit, {
    if (!g$finished) {
      record_decision('Hit 抽牌')
      g$player <- rbind(g$player, draw())
      if (score(g$player) > 21) settle()
      else if (score(g$player) == 21) dealer_turn()
    }
  }, ignoreInit = TRUE)
  
  observeEvent(input$stand, {
    if (!g$finished) {
      record_decision('Stand 停牌')
      dealer_turn()
    }
  }, ignoreInit = TRUE)
  
  cards <- function(hand, hide = FALSE) {
    tagList(lapply(seq_len(nrow(hand)), function(i) {
      if (hide && i == 2) return(div(class = 'playing-card back', '◆'))
      div(class = paste('playing-card', if (hand$suit[i] %in% c('♥', '♦')) 'red' else ''),
          span(hand$rank[i]), span(hand$suit[i]))
    }))
  }
  
  output$chips_text <- renderText({ paste0(g$chips, ' 元') })
  output$dealer_cards <- renderUI({ req(g$dealer); cards(g$dealer, !g$finished) })
  output$player_cards <- renderUI({ req(g$player); cards(g$player) })
  output$dealer_score <- renderText({
    req(g$dealer)
    if (g$finished) paste('莊家最終點數：', score(g$dealer))
    else paste('莊家明牌點數：', score(g$dealer[1, , drop = FALSE]))
  })
  output$player_score <- renderText({ req(g$player); paste('玩家目前點數：', score(g$player)) })
  output$message <- renderText(g$message)
  
  output$prob_panel <- renderUI({
    req(g$player, g$dealer, g$deck)
    if (g$finished) {
      return(p(style='color:#cfd8dc;', '本局已結束。點擊上方「下注並開始新一局」繼續收集決策數據。'))
    }
    
    unknown_pool <- rbind(g$deck, g$dealer[2, , drop = FALSE])
    b_prob <- calc_bust_prob(g$player, unknown_pool)
    evs <- calc_evs(g$player, g$dealer[1, , drop = FALSE], unknown_pool, n_sim = 600)
    
    badge_cls <- if (b_prob < 0.3) 'badge-safe' else if (b_prob <= 0.5) 'badge-warn' else 'badge-danger'
    advice <- if (evs$hit > evs$stand) '建議：Hit 抽牌（抽牌期望值較高）' else '建議：Stand 停牌（繼續抽牌期望值下降）'
    advice_color <- if (evs$hit > evs$stand) '#81c784' else '#ffb74d'
    
    tagList(
      p(strong('剩餘未知牌數：'), paste0(nrow(unknown_pool), ' 張')),
      p(strong('下一張爆牌機率：'), span(class = badge_cls, sprintf('%.1f%%', b_prob * 100))),
      p(strong('停牌期望值 (EV_Stand)：'), sprintf('%+.3f', evs$stand)),
      p(strong('抽牌期望值 (EV_Hit)：'), sprintf('%+.3f', evs$hit)),
      div(style = paste0('margin-top:10px;padding:10px;background:#175844;border-radius:8px;font-weight:bold;color:', advice_color, ';'),
          advice)
    )
  })
  
  output$decision_log <- renderTable({
    if (nrow(g$log) == 0) return(NULL)
    head(g$log, 5)
  }, striped = TRUE, bordered = FALSE, spacing = 'xs', width = '100%')
}

shinyApp(ui, server)
