import os
import time
import numpy as np
from numba import njit

# --- 0. Точная таблица префлоп-эквити (синхронизирована с PreflopData в BASIC) ---
PF_RAW = """
99, 92, 86, 80, 76, 66, 62, 58, 56, 52, 48, 45, 42
88, 96, 82, 75, 70, 60, 54, 50, 46, 42, 38, 35, 32
80, 76, 92, 72, 68, 58, 50, 44, 40, 36, 32, 29, 26
74, 68, 65, 88, 66, 58, 50, 42, 36, 32, 28, 25, 22
68, 62, 58, 56, 84, 58, 52, 45, 38, 30, 26, 23, 20
58, 50, 46, 46, 48, 78, 50, 44, 38, 30, 24, 20, 17
52, 42, 38, 36, 40, 38, 72, 46, 40, 34, 26, 20, 16
48, 38, 32, 30, 32, 32, 34, 66, 42, 36, 28, 22, 16
44, 34, 28, 24, 26, 24, 28, 30, 60, 38, 32, 24, 18
40, 30, 24, 20, 18, 18, 22, 24, 26, 55, 34, 26, 20
36, 26, 20, 16, 14, 12, 14, 16, 20, 22, 50, 28, 22
32, 22, 16, 14, 12, 10, 10, 12, 14, 16, 18, 46, 24
28, 18, 14, 12, 10,  8,  8,  8, 10, 12, 14, 16, 42
"""
PF_TABLE = np.array(
    [[int(x) for x in line.split(",")] for line in PF_RAW.strip().splitlines()],
    dtype=np.int32
)

BLIND_LEVELS = np.array([20.0, 30.0, 50.0, 80.0, 120.0, 200.0, 300.0], dtype=np.float64)

RANK_BIT = np.array([1 << i for i in range(13)], dtype=np.int32)
STRAIGHT_LUT = np.zeros(8192, dtype=np.int32)
for msk in range(8192):
    hi = 5 if (msk & 0b1000000001111) == 0b1000000001111 else 0
    for r in range(6, 15):
        if ((msk >> (r - 6)) & 31) == 31:
            hi = r
    STRAIGHT_LUT[msk] = hi


@njit
def get_preflop_score_jit(c1, c2):
    r1 = c1 % 13; s1 = c1 // 13
    r2 = c2 % 13; s2 = c2 // 13
    idx1 = 12 - r1; idx2 = 12 - r2
    if idx1 == idx2:
        return PF_TABLE[idx1, idx2]
    elif s1 == s2:
        return PF_TABLE[idx1, idx2] if idx1 < idx2 else PF_TABLE[idx2, idx1]
    else:
        return PF_TABLE[idx1, idx2] if idx1 > idx2 else PF_TABLE[idx2, idx1]


@njit
def eval_7_jit(c0, c1, b0, b1, b2, b3, b4):
    cards = (c0, c1, b0, b1, b2, b3, b4)
    s0 = 0; s1 = 0; s2 = 0; s3 = 0
    m0 = 0; m1 = 0; m2 = 0; m3 = 0
    r_cnt = np.zeros(15, dtype=np.int32)
    r_msk = 0

    for i in range(7):
        c = cards[i]
        r = (c % 13) + 2
        s = c // 13
        rb = RANK_BIT[r - 2]
        r_cnt[r] += 1
        r_msk |= rb
        if s == 0: s0 += 1; m0 |= rb
        elif s == 1: s1 += 1; m1 |= rb
        elif s == 2: s2 += 1; m2 |= rb
        else: s3 += 1; m3 |= rb

    fl_m = 0
    if s0 >= 5: fl_m = m0
    elif s1 >= 5: fl_m = m1
    elif s2 >= 5: fl_m = m2
    elif s3 >= 5: fl_m = m3

    if fl_m > 0:
        st = STRAIGHT_LUT[fl_m]
        if st > 0:
            return 8000000 + st
        sc = 5000000; cnt = 0
        for r in range(14, 1, -1):
            if (fl_m & RANK_BIT[r - 2]) != 0:
                sc = sc * 15 + r
                cnt += 1
                if cnt == 5:
                    break
        return sc

    q = 0; t = 0; p1 = 0; p2 = 0
    for r in range(14, 1, -1):
        cnt = r_cnt[r]
        if cnt == 4: q = r
        elif cnt == 3:
            if t == 0: t = r
            elif p1 == 0: p1 = r
        elif cnt == 2:
            if p1 == 0: p1 = r
            elif p2 == 0: p2 = r

    if q > 0:
        for r in range(14, 1, -1):
            if r != q and r_cnt[r] > 0:
                return 7000000 + q * 20 + r
    if t > 0 and p1 > 0:
        return 6000000 + t * 20 + p1
    st = STRAIGHT_LUT[r_msk]
    if st > 0:
        return 4000000 + st
    if t > 0:
        k1 = 0; k2 = 0
        for r in range(14, 1, -1):
            if r != t and r_cnt[r] > 0:
                if k1 == 0: k1 = r
                else: k2 = r; break
        return 3000000 + t * 400 + k1 * 20 + k2
    if p1 > 0 and p2 > 0:
        for r in range(14, 1, -1):
            if r != p1 and r != p2 and r_cnt[r] > 0:
                return 2000000 + p1 * 400 + p2 * 20 + r
    if p1 > 0:
        k1 = 0; k2 = 0; k3 = 0
        for r in range(14, 1, -1):
            if r != p1 and r_cnt[r] > 0:
                if k1 == 0: k1 = r
                elif k2 == 0: k2 = r
                else: k3 = r; break
        return 1000000 + p1 * 8000 + k1 * 400 + k2 * 20 + k3

    sc = 0; cnt = 0
    for r in range(14, 1, -1):
        if (r_msk & RANK_BIT[r - 2]) != 0:
            sc = sc * 15 + r
            cnt += 1
            if cnt == 5:
                break
    return sc
@njit
def calc_features_jit(h0, h1, b0, b1, b2, b3, b4, street, to_call, pot, eff_stack, ema_agg, ema_fold, dealer, pf_aggr, momentum):
    if street == 0:
        eq = get_preflop_score_jit(h0, h1) / 100.0
        if dealer == 1:
            eq += 0.05
        if eq > 0.95:
            eq = 0.95
    else:
        known = (np.int64(1) << h0) | (np.int64(1) << h1)
        b_cnt = street + 2
        b_arr = (b0, b1, b2, b3, b4)
        for i in range(b_cnt):
            known |= (np.int64(1) << b_arr[i])

        rem = np.empty(52, dtype=np.int32)
        rem_cnt = 0
        for c in range(52):
            if (known & (np.int64(1) << c)) == 0:
                rem[rem_cnt] = c
                rem_cnt += 1

        # ИСПРАВЛЕНО: min_pf = 46 при pf_aggr == 0 (синхронно с BASIC)
        min_pf = 24
        if pf_aggr == 0:
            min_pf = 46
        if to_call > 0.0:
            min_pf += 10

        wins = 0.0
        sims = 120
        for _ in range(sims):
            tries = 0
            op0 = rem[0]; op1 = rem[1]
            while tries < 12:
                i1 = np.random.randint(0, rem_cnt)
                i2 = np.random.randint(0, rem_cnt - 1)
                if i2 >= i1:
                    i2 += 1
                op0 = rem[i1]; op1 = rem[i2]
                if get_preflop_score_jit(op0, op1) >= min_pf:
                    break
                tries += 1

            tb3 = b3; tb4 = b4
            if b_cnt == 3:
                while True:
                    c3 = rem[np.random.randint(0, rem_cnt)]
                    if c3 != op0 and c3 != op1:
                        tb3 = c3; break
                while True:
                    c4 = rem[np.random.randint(0, rem_cnt)]
                    if c4 != op0 and c4 != op1 and c4 != tb3:
                        tb4 = c4; break
            elif b_cnt == 4:
                while True:
                    c4 = rem[np.random.randint(0, rem_cnt)]
                    if c4 != op0 and c4 != op1:
                        tb4 = c4; break

            s_ai = eval_7_jit(h0, h1, b0, b1, b2, tb3, tb4)
            s_op = eval_7_jit(op0, op1, b0, b1, b2, tb3, tb4)
            if s_ai > s_op:
                wins += 1.0
            elif s_ai == s_op:
                wins += 0.5
        eq = wins / sims

    pot_odds = to_call / (pot + to_call) if (pot + to_call) > 0.0 else 0.0
    spr = min(eff_stack / max(pot, 1.0), 10.0) / 10.0

    draw_pot = 0.0
    wetness = 0.0
    b_arr = (b0, b1, b2, b3, b4)
    b_cnt = 0 if street == 0 else street + 2

    if street == 1 or street == 2:
        sc = np.zeros(4, dtype=np.int32)
        rm = 0
        for c in (h0, h1):
            sc[c // 13] += 1; rm |= RANK_BIT[c % 13]
        for i in range(b_cnt):
            c = b_arr[i]
            sc[c // 13] += 1; rm |= RANK_BIT[c % 13]
        if max(sc[0], sc[1], sc[2], sc[3]) == 4:
            draw_pot += 0.16
        rm_ext = (rm << 1) | (1 if (rm & (1 << 12)) != 0 else 0)
        for r in range(10):
            bits = (rm_ext >> r) & 31
            cnt_b = (bits & 1) + ((bits >> 1) & 1) + ((bits >> 2) & 1) + ((bits >> 3) & 1) + ((bits >> 4) & 1)
            if cnt_b == 4:
                is_oesd = ((bits & 15) == 15) or (((bits >> 1) & 15) == 15)
                draw_pot += 0.12 if is_oesd else 0.06
                break

    if street >= 1:
        bsc = np.zeros(4, dtype=np.int32)
        brc = np.zeros(13, dtype=np.int32)
        brm = 0
        for i in range(b_cnt):
            c = b_arr[i]
            bsc[c // 13] += 1; brc[c % 13] += 1; brm |= RANK_BIT[c % 13]
        max_bs = max(bsc[0], bsc[1], bsc[2], bsc[3])
        if max_bs >= 3: wetness += 0.45
        elif max_bs == 2: wetness += 0.20
        for r in range(13):
            if brc[r] >= 2:
                wetness += 0.25; break
        for r in range(10):
            bits = (brm >> r) & 15
            cnt_b = (bits & 1) + ((bits >> 1) & 1) + ((bits >> 2) & 1) + ((bits >> 3) & 1)
            if cnt_b >= 3:
                wetness += 0.30; break
        if wetness > 1.0:
            wetness = 1.0

    nn_in = np.zeros(10, dtype=np.float64)
    nn_in[0] = eq
    nn_in[1] = pot_odds
    nn_in[2] = spr
    nn_in[3] = ema_agg
    nn_in[4] = ema_fold
    nn_in[5] = float(dealer)
    nn_in[6] = 1.0 if pf_aggr == 1 else 0.0
    nn_in[7] = street / 3.0
    nn_in[8] = wetness
    nn_in[9] = momentum

    return eq, pot_odds, draw_pot, nn_in


@njit
def snap_bet(target_bet, min_raise_to, ai_bet, eff_stack):
    # ИСПРАВЛЕНО: точное повторение округления до 10 и проверки minRaiseTo из BASIC
    if target_bet < min_raise_to:
        target_bet = min_raise_to
    target_bet = float(int(target_bet) // 10 * 10)
    if target_bet < min_raise_to:
        target_bet = min_raise_to
    if target_bet > ai_bet + eff_stack:
        target_bet = ai_bet + eff_stack
    return target_bet


@njit
def brain_decide_jit(eq, pot_odds, draw_pot, street, to_call, pot, ai_bet, p_bet, eff_stack, bb_cur, min_raise_to, street_raises, aggro_mod, bluff_drive, sizing_mod):
    bb_left = eff_stack / bb_cur
    if street == 0 and bb_left <= 10.0 and eff_stack > 0.0:
        if to_call <= bb_cur:
            thresh = 0.48 - (10.0 - bb_left) * 0.015 - aggro_mod * 0.05
            if eq >= thresh:
                return 2, eff_stack
            elif to_call <= 0.001:
                return 1, 0.0
            else:
                return 0, 0.0
        else:
            if eq >= (0.58 - (10.0 - bb_left) * 0.015):
                return 1, 0.0
            else:
                return 0, 0.0

    eff_eq = min(0.98, eq + draw_pot)

    if street_raises >= 1:
        if eff_eq >= 0.80 and eff_stack > to_call:
            raw_bet = p_bet + int((pot + to_call) * 0.75)
            target_bet = snap_bet(raw_bet, min_raise_to, ai_bet, eff_stack)
            add_amt = target_bet - ai_bet
            if add_amt > to_call:
                return 2, add_amt
        if eff_eq >= pot_odds + 0.03:
            return 1, 0.0
        return 0, 0.0

    value_thresh = 0.64 - aggro_mod * 0.12
    bluff_chance = max(0.0, (bluff_drive + 0.35) * 0.35)

    bet_mult = 0.65 + sizing_mod * 0.32
    if bet_mult < 0.35: bet_mult = 0.35
    if bet_mult > 1.00: bet_mult = 1.00

    if to_call <= 0.001:
        if eff_stack <= 0.001:
            return 1, 0.0
        want_bet = False
        if eff_eq >= value_thresh:
            want_bet = True
        elif street <= 2 and np.random.random() < bluff_chance:
            want_bet = True

        if want_bet:
            if street == 0:
                raw_bet = float(int(bb_cur * (2.2 + max(0.0, sizing_mod) * 0.6)))
            else:
                raw_bet = ai_bet + float(int(pot * bet_mult))
            target_bet = snap_bet(raw_bet, min_raise_to, ai_bet, eff_stack)
            add_amt = target_bet - ai_bet
            if add_amt > 0.0:
                return 2, add_amt
        return 1, 0.0

    if eff_eq < pot_odds - 0.04:
        if street <= 2 and draw_pot >= 0.12 and bluff_drive > 0.55 and eff_stack > to_call * 2.5:
            if np.random.random() < 0.25:
                raw_bet = p_bet + float(int((pot + to_call) * 0.65))
                target_bet = snap_bet(raw_bet, min_raise_to, ai_bet, eff_stack)
                add_amt = target_bet - ai_bet
                if add_amt > to_call:
                    return 2, add_amt
        return 0, 0.0

    if eff_eq >= value_thresh + 0.06 and eff_stack > to_call:
        if street == 0:
            raw_bet = float(int(p_bet * 2.4))
        else:
            raw_bet = p_bet + float(int((pot + to_call) * bet_mult))
        target_bet = snap_bet(raw_bet, min_raise_to, ai_bet, eff_stack)
        add_amt = target_bet - ai_bet
        if add_amt > to_call:
            return 2, add_amt

    call_margin = -aggro_mod * 0.03
    if eff_eq >= pot_odds + call_margin:
        return 1, 0.0

    return 0, 0.0
@njit
def play_episode_jit(ep_idx, W1, B1, W2, B2, W3, B3, sigma):
    np.random.seed(50000 + ep_idx)

    op_type = ep_idx % 4
    if op_type == 0:   true_agg = 0.20; true_fold = 0.68
    elif op_type == 1: true_agg = 0.78; true_fold = 0.28
    elif op_type == 2: true_agg = 0.18; true_fold = 0.18
    else:              true_agg = 0.45; true_fold = 0.45

    ema_agg = 0.35
    ema_fold = 0.40
    momentum = 0.0

    # ИСПРАВЛЕНО: стартовый стек 1000.0 (синхронно с START_STACK = 1000 в BASIC)
    ai_stack = 1000.0
    op_stack = 1000.0
    dealer = ep_idx % 2

    max_steps = 80
    states = np.zeros((max_steps, 10), dtype=np.float64)
    h1_buf = np.zeros((max_steps, 12), dtype=np.float64)
    h2_buf = np.zeros((max_steps, 6), dtype=np.float64)
    mu_buf = np.zeros((max_steps, 3), dtype=np.float64)
    act_buf = np.zeros((max_steps, 3), dtype=np.float64)
    step_cnt = 0

    deck = np.arange(52, dtype=np.int32)

    # ИСПРАВЛЕНО: до 36 раздач с полной сеткой 7 уровней блайндов (по 6 раздач на уровень)
    for h in range(36):
        if ai_stack <= 0.0 or op_stack <= 0.0:
            break
        lvl_idx = min(h // 6, 6)
        bb_cur = BLIND_LEVELS[lvl_idx]
        sb_cur = bb_cur * 0.5

        for i in range(9):
            j = i + np.random.randint(0, 52 - i)
            tmp = deck[i]; deck[i] = deck[j]; deck[j] = tmp

        h0, h1, op0, op1 = deck[0], deck[1], deck[2], deck[3]
        b0, b1, b2, b3, b4 = deck[4], deck[5], deck[6], deck[7], deck[8]

        start_ai_stack = ai_stack
        ai_bet = min(ai_stack, sb_cur if dealer == 1 else bb_cur)
        op_bet = min(op_stack, bb_cur if dealer == 1 else sb_cur)
        ai_stack -= ai_bet
        op_stack -= op_bet
        pot = ai_bet + op_bet
        pf_aggr = -1
        op_pf_str = get_preflop_score_jit(op0, op1) / 100.0
        hand_over = False

        for street in range(4):
            if ai_stack <= 0.01 or op_stack <= 0.01:
                break
            if street > 0:
                ai_bet = 0.0; op_bet = 0.0
            street_raises = 0
            raise_step = bb_cur
            min_raise_to = bb_cur * 2.0 if street == 0 else bb_cur

            if street == 0 and dealer == 0:
                if op_pf_str > (0.60 - true_agg * 0.35) and op_stack > bb_cur:
                    open_to = float(int(min(op_bet + op_stack, bb_cur * 2.5)) // 10 * 10)
                    if open_to < min_raise_to:
                        open_to = min(op_bet + op_stack, min_raise_to)
                    add_op = open_to - op_bet
                    op_stack -= add_op; op_bet += add_op; pot += add_op
                    raise_step = max(raise_step, op_bet - ai_bet)
                    min_raise_to = op_bet + raise_step
                    pf_aggr = 0; street_raises = 1
                    ema_agg = ema_agg * 0.85 + 0.15
                else:
                    add_op = min(op_stack, bb_cur - op_bet)
                    op_stack -= add_op; op_bet += add_op; pot += add_op
                    ema_agg = ema_agg * 0.92
            elif street > 0 and dealer == 1:
                if np.random.random() < true_agg * (0.45 + op_pf_str * 0.45) and op_stack > 1.0:
                    bet_sz = float(int(min(op_stack, max(bb_cur, pot * 0.6))) // 10 * 10)
                    if bet_sz < min(op_stack, bb_cur):
                        bet_sz = min(op_stack, bb_cur)
                    op_stack -= bet_sz; op_bet += bet_sz; pot += bet_sz
                    raise_step = max(raise_step, op_bet - ai_bet)
                    min_raise_to = op_bet + raise_step
                    street_raises = 1
                    ema_agg = ema_agg * 0.85 + 0.15

            to_call = max(0.0, op_bet - ai_bet)
            eff_stack = min(ai_stack, op_stack + to_call)

            eq, pot_odds, draw_pot, nn_in = calc_features_jit(
                h0, h1, b0, b1, b2, b3, b4, street, to_call, pot, eff_stack,
                ema_agg, ema_fold, dealer, pf_aggr, momentum
            )

            z1 = np.tanh(np.clip(nn_in @ W1 + B1, -15.0, 15.0))
            z2 = np.tanh(np.clip(z1 @ W2 + B2, -15.0, 15.0))
            mu = np.tanh(np.clip(z2 @ W3 + B3, -15.0, 15.0))

            noise = np.random.normal(0.0, sigma, 3)
            act_vec = np.clip(mu + noise, -1.0, 1.0)

            if step_cnt < max_steps:
                states[step_cnt] = nn_in
                h1_buf[step_cnt] = z1
                h2_buf[step_cnt] = z2
                mu_buf[step_cnt] = mu
                act_buf[step_cnt] = act_vec
                step_cnt += 1

            act, add_amt = brain_decide_jit(
                eq, pot_odds, draw_pot, street, to_call, pot, ai_bet, op_bet,
                eff_stack, bb_cur, min_raise_to, street_raises, act_vec[0], act_vec[1], act_vec[2]
            )

            if act == 0:
                op_stack += pot
                hand_over = True
                break
            elif act == 1:
                pay = min(ai_stack, to_call)
                ai_stack -= pay; ai_bet += pay; pot += pay
            else:
                pay = min(ai_stack, add_amt)
                ai_stack -= pay; ai_bet += pay; pot += pay
                raise_step = max(raise_step, ai_bet - op_bet)
                min_raise_to = ai_bet + raise_step
                street_raises += 1
                if street == 0:
                    pf_aggr = 1

                need_op = max(0.0, ai_bet - op_bet)
                op_odds = need_op / max(pot + need_op, 1.0)
                fold_p = true_fold * (0.95 - op_pf_str) * (0.60 + op_odds)
                if np.random.random() < min(0.90, max(0.05, fold_p)):
                    ema_fold = ema_fold * 0.85 + 0.15
                    ai_stack += pot
                    hand_over = True
                    break
                else:
                    ema_fold = ema_fold * 0.85
                    if op_pf_str > 0.70 and np.random.random() < (true_agg * 0.45) and op_stack > need_op + bb_cur:
                        ema_agg = ema_agg * 0.85 + 0.15
                        reraise_to = float(int(min(op_bet + op_stack, ai_bet * 2.2)) // 10 * 10)
                        if reraise_to < min_raise_to:
                            reraise_to = min(op_bet + op_stack, min_raise_to)
                        add_op = reraise_to - op_bet
                        op_stack -= add_op; op_bet += add_op; pot += add_op
                        raise_step = max(raise_step, op_bet - ai_bet)
                        min_raise_to = op_bet + raise_step
                        street_raises += 1

                        to_call2 = max(0.0, op_bet - ai_bet)
                        eff2 = min(ai_stack, op_stack + to_call2)
                        po2 = to_call2 / max(pot + to_call2, 1.0)
                        act2, add2 = brain_decide_jit(
                            eq, po2, draw_pot, street, to_call2, pot, ai_bet, op_bet,
                            eff2, bb_cur, min_raise_to, street_raises, act_vec[0], act_vec[1], act_vec[2]
                        )
                        if act2 == 0:
                            op_stack += pot; hand_over = True; break
                        elif act2 == 1:
                            p2 = min(ai_stack, to_call2)
                            ai_stack -= p2; ai_bet += p2; pot += p2
                        else:
                            p2 = min(ai_stack, add2)
                            ai_stack -= p2; ai_bet += p2; pot += p2
                            c_op = min(op_stack, max(0.0, ai_bet - op_bet))
                            op_stack -= c_op; op_bet += c_op; pot += c_op
                    else:
                        c_op = min(op_stack, need_op)
                        op_stack -= c_op; op_bet += c_op; pot += c_op

        if not hand_over:
            s_ai = eval_7_jit(h0, h1, b0, b1, b2, b3, b4)
            s_op = eval_7_jit(op0, op1, b0, b1, b2, b3, b4)
            if s_ai > s_op:
                ai_stack += pot
            elif s_ai == s_op:
                ai_stack += pot * 0.5
                op_stack += pot * 0.5
            else:
                op_stack += pot

        hand_delta = (ai_stack - start_ai_stack) / (bb_cur * 10.0)
        momentum = max(-1.0, min(1.0, momentum * 0.65 + hand_delta * 0.35))
        dealer = 1 - dealer

    ep_reward = (ai_stack - 1000.0) / 500.0
    return ep_reward, step_cnt, states, h1_buf, h2_buf, mu_buf, act_buf
def train_and_save(episodes=45000, out_file="poker_weights.bas"):
    print("[1/2] Компиляция Numba JIT...")
    rng = np.random.default_rng(42)
    W1 = rng.normal(0, 0.35, (10, 12))
    B1 = np.zeros(12)
    W2 = rng.normal(0, 0.35, (12, 6))
    B2 = np.zeros(6)
    W3 = rng.normal(0, 0.25, (6, 3))
    B3 = np.zeros(3)

    play_episode_jit(1, W1, B1, W2, B2, W3, B3, 0.25)

    print(f"[2/2] Обучение Характера на {episodes} турнирах (стек 1000, 7 уровней блайндов)...")
    t_start = time.time()
    baseline = 0.0
    var_est = 0.5
    total_profit = 0.0

    # ИСПРАВЛЕНО: сниженный lr + регуляризация против насыщения выходов (anti-collapse)
    lr = 0.0012
    weight_decay = 0.0
    sat_penalty = 0.003

    for ep in range(1, episodes + 1):
        sigma = max(0.12, 0.32 * (1.0 - 0.75 * (ep / episodes)))
        rew, steps, states, h1_buf, h2_buf, mu_buf, act_buf = play_episode_jit(
            ep, W1, B1, W2, B2, W3, B3, sigma
        )
        total_profit += rew

        diff = rew - baseline
        baseline += 0.01 * diff
        var_est = 0.99 * var_est + 0.01 * (diff ** 2)
        adv = np.clip(diff / (np.sqrt(var_est) + 1e-6), -2.5, 2.5)

        inv_var = 1.0 / (sigma ** 2)
        for s in range(steps):
            x = states[s]; h1 = h1_buf[s]; h2 = h2_buf[s]
            mu = mu_buf[s]; a = act_buf[s]

            # Штраф -sat_penalty * mu удерживает выходы от залипания в +-1.0
            grad_mu = (a - mu) * inv_var * adv - sat_penalty * mu
            grad_z3 = grad_mu * (1.0 - mu ** 2)

            dW3 = np.outer(h2, grad_z3)
            dh2 = grad_z3 @ W3.T
            dz2 = dh2 * (1.0 - h2 ** 2)
            dW2 = np.outer(h1, dz2)
            dh1 = dz2 @ W2.T
            dz1 = dh1 * (1.0 - h1 ** 2)
            dW1 = np.outer(x, dz1)

            W1 = W1 * (1.0 - weight_decay) + lr * np.clip(dW1, -0.3, 0.3)
            B1 = B1 * (1.0 - weight_decay) + lr * np.clip(dz1, -0.3, 0.3)
            W2 = W2 * (1.0 - weight_decay) + lr * np.clip(dW2, -0.3, 0.3)
            B2 = B2 * (1.0 - weight_decay) + lr * np.clip(dz2, -0.3, 0.3)
            W3 = W3 * (1.0 - weight_decay) + lr * np.clip(dW3, -0.3, 0.3)
            B3 = B3 * (1.0 - weight_decay) + lr * np.clip(grad_z3, -0.3, 0.3)

        if ep % 1500 == 0:
            pct = (ep / episodes) * 100.0
            el = time.time() - t_start
            avg_chips = (total_profit / ep) * 500.0
            max_b3 = np.max(np.abs(B3))
            print(
                f"\r      Прогресс: {pct:6.2f}% ({ep}/{episodes} | "
                f"Ср. профит: {avg_chips:+6.1f} фишек/матч | MaxB3: {max_b3:4.2f} | {el:.1f}с)",
                end="", flush=True
            )

    print(f"\n      Готово за {time.time() - t_start:.1f} сек!")

    # Проверка разброса выходов на 1000 случайных состояний (контроль от Mode Collapse)
    test_x = rng.uniform(0.0, 1.0, (1000, 10))
    test_x[:, 9] = rng.uniform(-1.0, 1.0, 1000)
    t_z1 = np.tanh(test_x @ W1 + B1)
    t_z2 = np.tanh(t_z1 @ W2 + B2)
    t_mu = np.tanh(t_z2 @ W3 + B3)
    print("      Диапазон выходов сети на тесте (должен быть живым, не константой):")
    for idx, name in enumerate(["aggroMod", "bluffDrive", "sizingMod"]):
        print(f"        - {name:10s}: min={t_mu[:, idx].min():+.2f}, mean={t_mu[:, idx].mean():+.2f}, max={t_mu[:, idx].max():+.2f}")

    with open(out_file, "w", encoding="utf-8") as f:
        f.write("HybridNNData:\n")
        for r in range(10):
            f.write("DATA " + ", ".join(f"{v:6.2f}" for v in W1[r]) + "\n")
        f.write("DATA " + ", ".join(f"{v:6.2f}" for v in B1) + "\n")
        for r in range(12):
            f.write("DATA " + ", ".join(f"{v:6.2f}" for v in W2[r]) + "\n")
        f.write("DATA " + ", ".join(f"{v:6.2f}" for v in B2) + "\n")
        for r in range(6):
            f.write("DATA " + ", ".join(f"{v:6.2f}" for v in W3[r]) + "\n")
        f.write("DATA " + ", ".join(f"{v:6.2f}" for v in B3) + "\n")

    print(f"      Веса сохранены в '{out_file}' ({os.path.getsize(out_file)} байт, 231 параметр).")


if __name__ == "__main__":
    train_and_save(episodes=45000, out_file="poker_weights.bas")