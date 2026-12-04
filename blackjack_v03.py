from __future__ import annotations

import argparse
import csv
import math
import random
from dataclasses import dataclass
from functools import lru_cache
from pathlib import Path
from typing import List, Tuple

# ------------------------------------------------------------
# 規則設定：與目前 app_V03.R 對齊
# ------------------------------------------------------------
BET = 10.0
STARTING_COUNTS = (4, 4, 4, 4, 4, 4, 4, 4, 4, 16)  # A,2,...,9,10/J/Q/K


def hand_score(cards: List[int] | Tuple[int, ...]) -> int:
    raw = sum(cards)
    aces = sum(1 for x in cards if x == 1)
    return raw + (10 if aces > 0 and raw <= 11 else 0)


def natural(cards: List[int] | Tuple[int, ...]) -> bool:
    return len(cards) == 2 and hand_score(cards) == 21


def five_card(cards: List[int] | Tuple[int, ...]) -> bool:
    return len(cards) >= 5 and hand_score(cards) <= 21


def card_name(v: int) -> str:
    return "A" if v == 1 else ("10" if v == 10 else str(v))


def tuple_dec(c: Tuple[int, ...], idx: int) -> Tuple[int, ...]:
    z = list(c)
    z[idx] -= 1
    return tuple(z)


def score_from_raw(raw: int, aces: int) -> int:
    return raw + (10 if aces > 0 and raw <= 11 else 0)


def hole_weights(counts: Tuple[int, ...], dealer_up: int) -> Tuple[float, ...]:
    """莊家 peek 後確認不是 natural 時，暗牌的條件分布。"""
    w = [float(x) for x in counts]
    if dealer_up == 1:
        w[9] = 0.0   # A 明牌時，hole 不可能是 10-value
    if dealer_up == 10:
        w[0] = 0.0   # 10-value 明牌時，hole 不可能是 A
    s = sum(w)
    if s <= 0:
        return tuple(0.0 for _ in w)
    return tuple(x / s for x in w)


def next_probs(counts: Tuple[int, ...], dealer_up: int) -> Tuple[float, ...]:
    """條件於莊家沒有 natural，玩家下一張牌的分布。"""
    hw = hole_weights(counts, dealer_up)
    denom = sum(counts) - 1
    return tuple((counts[i] - hw[i]) / denom for i in range(10))


@lru_cache(maxsize=None)
def dealer_dist(raw: int, aces: int, counts: Tuple[int, ...]) -> Tuple[float, ...]:
    """莊家最終 17,18,19,20,21,bust 的分布；S17。"""
    sc = score_from_raw(raw, aces)
    if sc >= 17:
        z = [0.0] * 6
        z[5 if sc > 21 else sc - 17] = 1.0
        return tuple(z)

    n = sum(counts)
    z = [0.0] * 6
    for idx, cnt in enumerate(counts):
        if cnt <= 0:
            continue
        v = idx + 1
        d = tuple_dec(counts, idx)
        child = dealer_dist(raw + v, aces + (1 if v == 1 else 0), d)
        p = cnt / n
        for k in range(6):
            z[k] += p * child[k]
    return tuple(z)


@lru_cache(maxsize=None)
def stand_value(player_score: int, dealer_up: int, counts: Tuple[int, ...]) -> float:
    hw = hole_weights(counts, dealer_up)
    total = 0.0
    for idx, p_hole in enumerate(hw):
        if p_hole <= 0:
            continue
        h = idx + 1
        d = tuple_dec(counts, idx)
        dist = dealer_dist(
            dealer_up + h,
            (1 if dealer_up == 1 else 0) + (1 if h == 1 else 0),
            d,
        )
        payoff = []
        for dealer_score in range(17, 22):
            payoff.append(1.0 if player_score > dealer_score else (-1.0 if player_score < dealer_score else 0.0))
        payoff.append(1.0)  # dealer bust
        total += p_hole * sum(a * b for a, b in zip(payoff, dist))
    return total


@lru_cache(maxsize=None)
def bellman_value(raw: int, aces: int, n_cards: int, dealer_up: int, counts: Tuple[int, ...]) -> Tuple[float, float, float]:
    """回傳 (optimal value, stand EV, hit EV)，單位為 1 倍下注。"""
    sc = score_from_raw(raw, aces)
    if sc > 21:
        return -1.0, math.nan, math.nan
    if n_cards >= 5:
        return 2.0, math.nan, math.nan

    st = stand_value(sc, dealer_up, counts)
    probs = next_probs(counts, dealer_up)
    hi = 0.0
    for idx, p in enumerate(probs):
        if p <= 0 or counts[idx] <= 0:
            continue
        v = idx + 1
        d = tuple_dec(counts, idx)
        child, _, _ = bellman_value(
            raw + v,
            aces + (1 if v == 1 else 0),
            n_cards + 1,
            dealer_up,
            d,
        )
        hi += p * child

    return max(st, hi), st, hi


def initial_ev_units(player: List[int], dealer_up: int, unknown_counts: Tuple[int, ...]) -> float:
    """起手牌發完、莊家 peek 結果揭曉前的初始 EV。"""
    if natural(player):
        return 1.5

    total_unknown = sum(unknown_counts)
    if dealer_up == 1:
        p_dealer_bj = unknown_counts[9] / total_unknown
    elif dealer_up == 10:
        p_dealer_bj = unknown_counts[0] / total_unknown
    else:
        p_dealer_bj = 0.0

    if p_dealer_bj == 1.0:
        return -1.0

    raw = sum(player)
    aces = sum(1 for x in player if x == 1)
    v_no_bj, _, _ = bellman_value(raw, aces, len(player), dealer_up, unknown_counts)
    return -p_dealer_bj + (1.0 - p_dealer_bj) * v_no_bj


def remove_known_from_fresh(cards: List[int]) -> Tuple[int, ...]:
    c = list(STARTING_COUNTS)
    for v in cards:
        c[v - 1] -= 1
    return tuple(c)


def fresh_deck(rng: random.Random) -> List[int]:
    deck = []
    for v, n in enumerate(STARTING_COUNTS, start=1):
        deck.extend([v] * n)
    rng.shuffle(deck)
    return deck


@dataclass
class RoundResult:
    round_no: int
    player_start: str
    dealer_up: str
    dealer_hole: str
    initial_ev: float
    actual_profit: float
    difference: float
    actions: str
    result: str


def simulate_round(round_no: int, rng: random.Random, bet: float = BET) -> RoundResult:
    deck = fresh_deck(rng)

    # 與 R V03 發牌順序一致：player 兩張，dealer 兩張
    player = [deck.pop(0), deck.pop(0)]
    dealer = [deck.pop(0), deck.pop(0)]
    player_start = "+".join(card_name(x) for x in player)
    dealer_up = dealer[0]
    dealer_hole = dealer[1]

    # 玩家已知：自己的兩張牌 + 莊家明牌；其餘 49 張皆未知（包含 hole）
    unknown_counts = remove_known_from_fresh(player + [dealer_up])
    iev = initial_ev_units(player, dealer_up, unknown_counts) * bet

    # V03 規則：玩家 natural 優先，雙方 natural 也算玩家 +1.5 倍
    p_nat = natural(player)
    d_nat = natural(dealer)
    if p_nat:
        actual = 1.5 * bet
        result = "玩家Blackjack"
        return RoundResult(round_no, player_start, card_name(dealer_up), card_name(dealer_hole), iev, actual, actual - iev, "自動結算", result)
    if d_nat:
        actual = -1.0 * bet
        result = "莊家Blackjack"
        return RoundResult(round_no, player_start, card_name(dealer_up), card_name(dealer_hole), iev, actual, actual - iev, "自動結算", result)

    # 莊家 peek 後確認沒有 natural，開始依 Bellman 最佳策略自動操作
    actions = []
    terminal = False
    while True:
        sc = hand_score(player)
        if sc > 21:
            actual = -1.0 * bet
            result = "玩家爆牌"
            terminal = True
            break
        if five_card(player):
            actual = 2.0 * bet
            result = "過五關"
            terminal = True
            break

        # 當下未知牌 = 實際 deck + dealer hole，但演算法不知道哪張是 hole
        # 只用牌數組成，不把 dealer_hole 身分洩漏給策略。
        counts_now = [0] * 10
        for x in deck:
            counts_now[x - 1] += 1
        counts_now[dealer_hole - 1] += 1
        counts_now = tuple(counts_now)

        raw = sum(player)
        aces = sum(1 for x in player if x == 1)
        _, st, hi = bellman_value(raw, aces, len(player), dealer_up, counts_now)

        if hi > st:
            actions.append("Hit")
            player.append(deck.pop(0))
            continue
        else:
            actions.append("Stand")
            break

    # 若玩家沒有因爆牌／過五關直接結束，則代表選擇 Stand，進入莊家流程
    if not terminal:
        while hand_score(dealer) < 17 and deck:
            dealer.append(deck.pop(0))
        p_sc = hand_score(player)
        d_sc = hand_score(dealer)
        if d_sc > 21 or p_sc > d_sc:
            actual = 1.0 * bet
            result = "一般勝"
        elif p_sc < d_sc:
            actual = -1.0 * bet
            result = "一般負"
        else:
            actual = 0.0
            result = "平手"

    return RoundResult(
        round_no,
        player_start,
        card_name(dealer_up),
        card_name(dealer_hole),
        iev,
        actual,
        actual - iev,
        " → ".join(actions) if actions else "—",
        result,
    )


def simulate(n: int, seed: int | None = None, bet: float = BET, out_csv: str | None = None, rng=None):
    if rng is None:
        rng = random.Random(seed)
    rows: List[RoundResult] = []
    cum_ev = 0.0
    cum_actual = 0.0

    for i in range(1, n + 1):
        r = simulate_round(i, rng, bet)
        cum_ev += r.initial_ev
        cum_actual += r.actual_profit
        rows.append(r)

    if out_csv:
        path = Path(out_csv)
        with path.open("w", newline="", encoding="utf-8-sig") as f:
            w = csv.writer(f)
            w.writerow([
                "Round", "PlayerStart", "DealerUp", "DealerHole",
                "InitialEV", "ActualProfit", "Difference",
                "CumulativeEV", "CumulativeActual", "CumulativeDifference",
                "Actions", "Result"
            ])
            ce = ca = 0.0
            for r in rows:
                ce += r.initial_ev
                ca += r.actual_profit
                w.writerow([
                    r.round_no, r.player_start, r.dealer_up, r.dealer_hole,
                    round(r.initial_ev, 6), round(r.actual_profit, 6), round(r.difference, 6),
                    round(ce, 6), round(ca, 6), round(ca - ce, 6),
                    r.actions, r.result,
                ])

    mean_ev = cum_ev / n
    mean_actual = cum_actual / n
    mean_diff = (cum_actual - cum_ev) / n
    mean_abs_diff = abs((cum_actual - cum_ev) / n)
    rmse = math.sqrt(sum((r.difference ** 2) for r in rows) / n)

    print(f"模擬局數: {n}")
    print(f"固定下注: {bet:g}")
    print(f"累積初始期望損益: {cum_ev:.3f}")
    print(f"累積實際損益: {cum_actual:.3f}")
    print(f"累積差異(實際-EV): {cum_actual - cum_ev:.3f}")
    print(f"平均初始EV/局: {mean_ev:.3f}")
    print(f"平均實際損益/局: {mean_actual:.3f}")
    print(f"平均差異/局: {mean_diff:.3f}")
    print(f"平均差異絕對值/局: {mean_abs_diff:.3f}")
    print(f"單局差異 RMSE: {rmse:.3f}")
    if out_csv:
        print(f"CSV 已輸出: {out_csv}")

    return rows



def main():
    p = argparse.ArgumentParser(
        description="Blackjack V03 多局數模擬器"
    )

    p.add_argument(
        "--bet",
        type=float,
        default=10,
        help="固定下注金額，預設 10"
    )

    args = p.parse_args()

    # 一次執行三種模擬局數
    round_counts = [100, 1000, 10000]

    # 使用同一個隨機產生器，但不重複使用相同牌序
    rng = random.Random()

    for n in round_counts:
        print("\n" + "=" * 50)
        print(f"開始模擬 {n} 局")
        print("=" * 50)

        # 每個規模分別輸出 CSV
        filename = f"blackjack_{n}_results.csv"

        # 直接使用同一個 rng，避免每次重新設定相同 seed
        simulate(
          n,
          bet=args.bet,
          out_csv=filename,
          rng=rng
)
        )


if __name__ == "__main__":
    main()

#想要執行就在遊戲下方的Terminal打: python blackjack_v02.py --bet 10
