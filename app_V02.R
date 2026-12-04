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
is_five_card <- function(hand) nrow(hand) >= 5 && score(hand) <= 21

# 計算剩餘未知牌池中的精確爆牌機率
calc_bust_prob <- function(hand, deck) {
  if (is.null(hand) || is.null(deck) || nrow(deck) == 0) return(0)
  if (score(hand) >= 21 || nrow(hand) >= 5) return(0)
  bust_count <- sum(vapply(seq_len(nrow(deck)), function(i) {
    score(rbind(hand, deck[i, , drop = FALSE])) > 21
  }, logical(1)))
  bust_count / nrow(deck)
}

# 蒙地卡羅模擬計算 EV_Stand 與 EV_Hit（含過五關 2 倍獎金規則）
calc_ev <- function(player, dealer_up, unknown_pool, n_sim = 800) {
  if (is.null(player) || is.null(dealer_up) || nrow(unknown_pool) < 2) {
    return(list(stand = 0, hit = 0))
  }
  p_score_now <- score(player)
  if (p_score_now > 21) return(list(stand = -1, hit = -1))
  if (is_five_card(player)) return(list(stand = 2, hit = 2))
  
  sim_dealer_and_payoff <- function(p_hand, pool) {
    p_sc <- score(p_hand)
    if (p_sc > 21) return(-1)
    if (is_five_card(p_hand)) return(2) # 過五關直接獲勝，淨賺 2 倍獎金
    
    d_hand <- dealer_up
    idx <- 1
    while (score(d_hand) < 17 && idx <= nrow(pool)) {
      d_hand <- rbind(d_hand, pool[idx, , drop = FALSE])
      idx <- idx + 1
    }
    d_sc <- score(d_hand)
    if (d_sc > 21 || p_sc > d_sc) return(1)
    if (p_sc < d_sc) return(-1)
    return(0)
  }
  
  stand_res <- numeric(n_sim)
  hit_res <- numeric(n_sim)
  n_pool <- nrow(unknown_pool)
  
  for (s in seq_len(n_sim)) {
    perm <- unknown_pool[sample.int(n_pool), , drop = FALSE]
    # 1. 模擬停牌 (Stand)
    stand_res[s] <- sim_dealer_and_payoff(player, perm)
    
    # 2. 模擬抽一張牌 (Hit) 後依基本策略繼續或停牌
    p_next <- rbind(player, perm[1, , drop = FALSE])
    rem_pool <- perm[-1, , drop = FALSE]
    if (score(p_next) > 21) {
      hit_res[s] <- -1
    } else if (is_five_card(p_next)) {
      hit_res[s] <- 2 # 抽這張剛好過五關，淨賺 2 倍獎金
    } else {
      # 若已有 4 張牌且點數 <= 18，模擬嘗試再拚一張過五關；否則依基本策略補到 17 點
      idx <- 1
      target_sc <- if (nrow(p_next) == 4) 19 else 17
      while (score(p_next) < target_sc && nrow(p_next) < 5 && idx <= nrow(rem_pool)) {
        p_next <- rbind(p_next, rem_pool[idx, , drop = FALSE])
        idx <- idx + 1
      }
      rem_after_p <- if (idx <= nrow(rem_pool)) rem_pool[idx:nrow(rem_pool), , drop = FALSE] else rem_pool[0, , drop = FALSE]
      hit_res[s] <- sim_dealer_and_payoff(p_next, rem_after_p)
    }
  }
  list(stand = mean(stand_res), hit = mean(hit_res))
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
    .main-container { max-width: 1100px; margin: 20px auto; padding: 0 15px; }
    .header-bar { border-bottom: 2px solid #2d6a4f; padding-bottom: 12px; margin-bottom: 20px; }
    .header-title { font-size: 28px; font-weight: 800; letter-spacing: 1px; margin: 0; }
    .header-sub { color: #b7e4c7; font-size: 14px; margin-top: 4px; }
    .panel-box { background-color: #1b4d36; border: 1px solid #2d6a4f; border-radius: 10px; padding: 18px; margin-bottom: 18px; }
    .bet-row { display: flex; align-items: center; justify-content: space-between; flex-wrap: wrap; gap: 15px; }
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
    .table > thead > tr > th { border-bottom: 1px solid #40916c; color: #b7e4c7; }
    .table > tbody > tr > td { border-top: 1px solid #2d6a4f; color: #f8f9fa; }
    .table-striped > tbody > tr:nth-of-type(odd) { background-color: #143d2b; }
    .table-striped > tbody > tr:nth-of-type(even) { background-color: #1b4d36; }
  "))),
  div(class = 'main-container',
      div(class = 'header-bar',
          h1(class = 'header-title', 'BLACKJACK | 21 點決策分析系統'),
          div(class = 'header-sub', 'V0.2 · 籌碼賠率 × 過五關(2倍獎金) × 即時條件爆牌率 × 期望值 (EV) 決策輔助')
      ),
      div(class = 'panel-box bet-row',
          div(class = 'chips-display', textOutput('chips_text', inline = TRUE)),
          div(style = 'display:flex; align-items:flex-end; gap:12px;',
              numericInput('bet_amt', '本局下注金額：', value = 100, min = 10, step = 10, width = '160px'),
              actionButton('deal', '下注並開始新一局', class = 'btn-action btn-bet', style = 'margin-bottom: 15px;')
          )
      ),
      fluidRow(
        column(7,
               div(style = 'padding: 10px 5px;',
                   h3('莊家 Dealer', style = 'font-weight:700; margin-top:0;'),
                   uiOutput('dealer_cards'),
                   div(textOutput('dealer_info'), style = 'color:#b7e4c7; font-size:15px; margin-bottom:20px;'),
                   hr(style = 'border-color: #2d6a4f;'),
                   h3('玩家 Player', style = 'font-weight:700;'),
                   uiOutput('player_cards'),
                   div(textOutput('player_info'), style = 'color:#b7e4c7; font-size:15px; margin-bottom:18px;'),
                   div(style = 'display:flex; gap:12px;',
                       actionButton('hit', '抽牌 Hit', class = 'btn-action btn-hit'),
                       actionButton('stand', '停牌 Stand', class = 'btn-action btn-stand')
                   ),
                   div(class = 'status-banner', textOutput('msg'))
               )
        ),
        column(5,
               div(class = 'panel-box',
                   h4('📊 即時機率與期望值分析', style = 'font-weight:700; margin-top:0; color:#ffd166;'),
                   p('依據未知牌池即時計算條件機率與模擬期望值（含過五關 2 倍獎金）', style = 'font-size:13px; color:#b7e4c7;'),
                   hr(style = 'border-color: #2d6a4f;'),
                   uiOutput('ev_panel'),
                   hr(style = 'border-color: #2d6a4f;'),
                   h5('📜 玩家決策紀錄（近 5 次）', style = 'font-weight:700; color:#b7e4c7;'),
                   tableOutput('decision_log')
               )
        )
      )
  )
)

server <- function(input, output, session) {
  g <- reactiveValues(
    chips = 1000,
    bet = 100,
    deck = NULL,
    player = NULL,
    dealer = NULL,
    over = TRUE,
    msg = '請輸入下注金額並點擊「下注並開始新一局」。',
    log = data.frame(點數 = integer(), 張數 = integer(), 爆牌率 = character(), 決策 = character(), stringsAsFactors = FALSE)
  )
  
  log_decision <- function(action_name) {
    if (is.null(g$player) || is.null(g$dealer) || is.null(g$deck)) return()
    unknown_pool <- rbind(g$deck, g$dealer[2, , drop = FALSE])
    bp <- calc_bust_prob(g$player, unknown_pool)
    new_row <- data.frame(
      點數 = as.integer(score(g$player)),
      張數 = as.integer(nrow(g$player)),
      爆牌率 = sprintf('%.1f%%', bp * 100),
      決策 = action_name,
      stringsAsFactors = FALSE
    )
    g$log <- rbind(new_row, g$log)
  }
  
  observeEvent(input$deal, {
    bet_val <- input$bet_amt
    if (is.na(bet_val) || bet_val <= 0) {
      g$msg <- '請輸入大於 0 的有效下注金額！'
      return()
    }
    if (bet_val > g$chips) {
      g$msg <- sprintf('籌碼不足！目前僅剩 %d 元，請調降下注金額。', g$chips)
      return()
    }
    g$bet <- bet_val
    g$chips <- g$chips - bet_val
    d <- make_deck()
    g$player <- d[1:2, , drop = FALSE]
    g$dealer <- d[3:4, , drop = FALSE]
    g$deck <- d[-(1:4), , drop = FALSE]
    g$over <- FALSE
    
    p_nat <- natural(g$player)
    d_nat <- natural(g$dealer)
    if (p_nat || d_nat) {
      g$over <- TRUE
      if (p_nat && d_nat) {
        g$chips <- g$chips + g$bet
        g$msg <- sprintf('雙方皆為 Blackjack！平手退還本金 %d 元。', g$bet)
      } else if (p_nat) {
        win_amt <- floor(g$bet * 2.5)
        g$chips <- g$chips + win_amt
        g$msg <- sprintf('天生 21 點 Blackjack！贏得 1.5 倍獎金（共取回 %d 元）。', win_amt)
      } else {
        g$msg <- sprintf('莊家天生 21 點 Blackjack！損失本局下注 %d 元。', g$bet)
      }
    } else {
      g$msg <- '請參考右側機率面板，選擇抽牌或停牌。'
    }
  })
  
  observeEvent(input$hit, {
    if (g$over) return()
    log_decision('Hit 抽牌')
    g$player <- rbind(g$player, g$deck[1, , drop = FALSE])
    g$deck <- g$deck[-1, , drop = FALSE]
    p_sc <- score(g$player)
    
    if (p_sc > 21) {
      g$over <- TRUE
      g$msg <- sprintf('玩家 %d 點爆牌！損失下注 %d 元。', p_sc, g$bet)
    } else if (is_five_card(g$player)) {
      g$over <- TRUE
      win_total <- g$bet * 3 # 本金 1 倍 + 2 倍獎金
      g$chips <- g$chips + win_total
      g$msg <- sprintf('🎉 恭喜過五關（5 張牌共 %d 點）！獲得 2 倍獎金（共取回 %d 元）！', p_sc, win_total)
    } else if (p_sc == 21) {
      g$msg <- '玩家已達 21 點！建議點擊「停牌 Stand」進行結算。'
    } else if (nrow(g$player) == 4) {
      g$msg <- sprintf('目前已抽 4 張牌（%d 點），再抽一張不爆牌即可觸發「過五關 2 倍獎金」！', p_sc)
    } else {
      g$msg <- sprintf('玩家目前 %d 點（共 %d 張），請繼續選擇抽牌或停牌。', p_sc, nrow(g$player))
    }
  })
  
  observeEvent(input$stand, {
    if (g$over) return()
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
      g$msg <- sprintf('玩家 %d 點勝莊家 %d 點！贏得 %d 元。', p_sc, d_sc, g$bet)
    } else if (p_sc < d_sc) {
      g$msg <- sprintf('玩家 %d 點負莊家 %d 點！損失 %d 元。', p_sc, d_sc, g$bet)
    } else {
      g$chips <- g$chips + g$bet
      g$msg <- sprintf('雙方同為 %d 點平手！退還本金 %d 元。', p_sc, g$bet)
    }
  })
  
  output$chips_text <- renderText({ sprintf('目前籌碼：%d 元', g$chips) })
  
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
    bp <- calc_bust_prob(g$player, unknown_pool)
    evs <- calc_ev(g$player, g$dealer[1, , drop = FALSE], unknown_pool, n_sim = 800)
    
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
      p(strong('停牌期望值 (EV_Stand)：'), sprintf('%+.3f', evs$stand)),
      p(strong('抽牌期望值 (EV_Hit)：'), sprintf('%+.3f', evs$hit)),
      div(style = paste0('margin-top:10px;padding:10px;background:#143d2b;border-radius:6px;color:', advice_color, ';font-weight:700;'),
          advice)
    )
  })
  
  output$decision_log <- renderTable({
    if (nrow(g$log) == 0) return(NULL)
    head(g$log, 5)
  }, striped = TRUE, bordered = FALSE, spacing = 'xs', width = '100%')
}

shinyApp(ui, server)