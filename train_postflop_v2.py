import time
import copy
import numpy as np
import torch
import torch.nn as nn
import torch.nn.functional as F
from torch.utils.data import TensorDataset, DataLoader
from numba import njit, prange

from cognitive_and_preflop import CognitiveEngine, PreflopSolver, clamp_int

SCALE = 128

START_STACK = 1000
TOTAL_CHIPS = 2000
HANDS_PER_LVL = 6
BLIND_LEVELS = (
    (10, 20),    # L1 (раздачи 1..6)
    (15, 30),    # L2 (раздачи 7..12)
    (25, 50),    # L3 (раздачи 13..18)
    (40, 80),    # L4 (раздачи 19..24)
    (60, 120),   # L5 (раздачи 25..30)
    (100, 200),  # L6 (раздачи 31..36)
    (150, 300),  # L7 (раздачи 37+)
)

def print_progress(stage, current, total, start_time, extra=""):
    pct = (current / max(1, total)) * 100.0
    bar_len = 24
    filled = int(round(bar_len * current / max(1, total)))
    bar = "█" * filled + "░" * (bar_len - filled)
    elapsed = time.time() - start_time
    eta = (elapsed / max(1, current)) * (total - current) if current > 0 else 0.0
    msg = f"\r  [{stage:<14}] |{bar}| {pct:5.1f}% ({current}/{total}) | {elapsed:4.1f}s (ETA {eta:4.1f}s) {extra}"
    print(msg, end="" if current < total else "\n", flush=True)

# ==============================================================================
# 1. БАЗОВЫЕ ТАБЛИЦЫ И 7-КАРТОЧНЫЙ ОЦЕНЩИК (100% ИДЕНТИЧНЫ MMBASIC)
# ==============================================================================

STRAIGHT_LUT = np.zeros(8192, dtype=np.int32)
for _msk in range(8192):
    _hi = 0
    if (_msk & 0b1000000001111) == 0b1000000001111:
        _hi = 5
    for _r in range(6, 15):
        if ((_msk >> (_r - 6)) & 31) == 31:
            _hi = _r
    STRAIGHT_LUT[_msk] = _hi

_cache = np.load("nash_cache.npz")
_eq_mat_169 = _cache["eq_mat"]
_weights_169 = np.zeros(169, dtype=np.float32)
for _r1 in range(13):
    for _r2 in range(13):
        _weights_169[_r1 * 13 + _r2] = 6.0 if _r1 == _r2 else (4.0 if _r1 < _r2 else 12.0)
_rand_eq = np.array([np.sum(_eq_mat_169[i] * _weights_169) / 1326.0 for i in range(169)], dtype=np.float32)
_min_e, _max_e = float(np.min(_rand_eq)), float(np.max(_rand_eq))
PF_TABLE_13x13 = np.round(8.0 + ((_rand_eq - _min_e) / (_max_e - _min_e)) * 91.0).astype(np.int32).reshape((13, 13))

PF_SCORE_52 = np.zeros((52, 52), dtype=np.int32)
for _ti in range(52):
    for _tj in range(52):
        _idx1 = 12 - (_ti % 13)
        _idx2 = 12 - (_tj % 13)
        if _idx1 == _idx2:
            PF_SCORE_52[_ti, _tj] = PF_TABLE_13x13[_idx1, _idx2]
        elif (_ti // 13) == (_tj // 13):
            PF_SCORE_52[_ti, _tj] = PF_TABLE_13x13[min(_idx1, _idx2), max(_idx1, _idx2)]
        else:
            PF_SCORE_52[_ti, _tj] = PF_TABLE_13x13[max(_idx1, _idx2), min(_idx1, _idx2)]

@njit(inline='always')
def eval_fast7_numba(c0, c1, b0, b1, b2, b3, b4):
    """Оценщик комбинаций от 5 до 7 карт (если b3 или b4 == -1, оценивает 5 или 6 карт)."""
    cards = (
        np.int32(c0), np.int32(c1),
        np.int32(b0), np.int32(b1), np.int32(b2), np.int32(b3), np.int32(b4)
    )
    r_cnt = np.zeros(15, dtype=np.int32)
    s_cnt = np.zeros(4, dtype=np.int32)
    s_msk = np.zeros(4, dtype=np.int32)
    r_msk = 0

    for i in range(7):
        c = cards[i]
        if c < 0:
            continue
        r = (c % 13) + 2
        s = c // 13
        rb = 1 << (c % 13)
        r_cnt[r] += 1
        s_cnt[s] += 1
        s_msk[s] |= rb
        r_msk |= rb

    fl_msk = 0
    for s in range(4):
        if s_cnt[s] >= 5:
            fl_msk = s_msk[s]
            break

    if fl_msk > 0:
        st_hi = STRAIGHT_LUT[fl_msk]
        if st_hi > 0:
            return 8000000 + st_hi * 1000
        k1 = k2 = k3 = k4 = k5 = 0
        for r in range(14, 1, -1):
            if (fl_msk & (1 << (r - 2))) != 0:
                if k1 == 0: k1 = r
                elif k2 == 0: k2 = r
                elif k3 == 0: k3 = r
                elif k4 == 0: k4 = r
                else: k5 = r; break
        return 5000000 + k1 * 50000 + k2 * 3000 + k3 * 200 + k4 * 14 + k5

    q_r = t1 = t2 = p1 = p2 = 0
    for r in range(14, 1, -1):
        cnt = r_cnt[r]
        if cnt == 4:
            q_r = r
        elif cnt == 3:
            if t1 == 0: t1 = r
            elif t2 == 0: t2 = r
        elif cnt == 2:
            if p1 == 0: p1 = r
            elif p2 == 0: p2 = r

    if q_r > 0:
        for r in range(14, 1, -1):
            if r != q_r and r_cnt[r] > 0:
                return 7000000 + q_r * 1000 + r

    if t1 > 0 and (t2 > 0 or p1 > 0):
        return 6000000 + t1 * 1000 + max(t2, p1)

    st_hi = STRAIGHT_LUT[r_msk]
    if st_hi > 0:
        return 4000000 + st_hi * 1000

    if t1 > 0:
        k1 = k2 = 0
        for r in range(14, 1, -1):
            if r != t1 and r_cnt[r] > 0:
                if k1 == 0: k1 = r
                else: k2 = r; break
        return 3000000 + t1 * 1000 + k1 * 20 + k2

    if p1 > 0 and p2 > 0:
        for r in range(14, 1, -1):
            if r != p1 and r != p2 and r_cnt[r] > 0:
                return 2000000 + p1 * 2000 + p2 * 100 + r

    if p1 > 0:
        k1 = k2 = k3 = 0
        for r in range(14, 1, -1):
            if r != p1 and r_cnt[r] > 0:
                if k1 == 0: k1 = r
                elif k2 == 0: k2 = r
                else: k3 = r; break
        return 1000000 + p1 * 5000 + k1 * 200 + k2 * 15 + k3

    k1 = k2 = k3 = k4 = k5 = 0
    for r in range(14, 1, -1):
        if r_cnt[r] > 0:
            if k1 == 0: k1 = r
            elif k2 == 0: k2 = r
            elif k3 == 0: k3 = r
            elif k4 == 0: k4 = r
            else: k5 = r; break
    return k1 * 50000 + k2 * 3000 + k3 * 200 + k4 * 14 + k5

@njit(inline='always')
def compute_board_features_numba(c0, c1, board, b_cnt):
    """Вычисляет wetness [0..1] и blocker_score [0..1] идентично MMBasic."""
    b_suit = np.zeros(4, dtype=np.int32)
    b_rank = np.zeros(15, dtype=np.int32)
    br_msk = 0
    top_brd_r = 0

    for i in range(b_cnt):
        c = board[i]
        r = (c % 13) + 2
        s = c // 13
        b_suit[s] += 1
        b_rank[r] += 1
        br_msk |= (1 << (c % 13))
        if r > top_brd_r:
            top_brd_r = r

    wet = 0
    if b_suit[0] >= 3 or b_suit[1] >= 3 or b_suit[2] >= 3 or b_suit[3] >= 3:
        wet += 58
    elif b_suit[0] == 2 or b_suit[1] == 2 or b_suit[2] == 2 or b_suit[3] == 2:
        wet += 26

    for r in range(2, 15):
        if b_rank[r] >= 2:
            wet += 32
            break

    for w in range(10):
        r_bit = (br_msk >> w) & 15
        k_run = (r_bit & 1) + ((r_bit >> 1) & 1) + ((r_bit >> 2) & 1) + ((r_bit >> 3) & 1)
        if k_run >= 3:
            wet += 38
            break
    wet_norm = min(128, wet) / 128.0

    blk = 0
    fl_suit = -1
    for s in range(4):
        if b_suit[s] >= 3:
            fl_suit = s
            break

    ai_cards = (np.int32(c0), np.int32(c1))
    if fl_suit >= 0:
        for c in ai_cards:
            if (c // 13) == fl_suit:
                r = (c % 13) + 2
                if r == 14: blk += 95
                elif r == 13: blk += 70
                elif r >= 11: blk += 42
                else: blk += 22

    full_msk = br_msk | (1 << (c0 % 13)) | (1 << (c1 % 13))
    full_msk_w = (full_msk << 1) | ((full_msk >> 12) & 1)
    for w in range(10):
        r_bit = (full_msk_w >> w) & 31
        k_run = (r_bit & 1) + ((r_bit >> 1) & 1) + ((r_bit >> 2) & 1) + ((r_bit >> 3) & 1) + ((r_bit >> 4) & 1)
        if k_run == 5 and STRAIGHT_LUT[br_msk] == 0:
            blk += 64
            break

    if ((c0 % 13) + 2) == top_brd_r or ((c1 % 13) + 2) == top_brd_r:
        blk += 28
    blk_norm = min(128, blk) / 128.0

    return wet_norm, blk_norm
# ==============================================================================
# 2. ТОЧНЫЙ МАТЕМАТИЧЕСКИЙ ГЕНЕРАТОР ПОСТФЛОП-ДАТАСЕТА (26 ВХОДОВ -> 4 EV)
# ==============================================================================

@njit(parallel=True)
def generate_postflop_dataset_v11(num_samples, seed_offset):
    X_out = np.zeros((num_samples, 26), dtype=np.float32)
    Y_out = np.zeros((num_samples, 4), dtype=np.float32)

    for idx in prange(num_samples):
        np.random.seed(seed_offset + idx * 1777)

        deck = np.arange(52, dtype=np.int32)
        for i in range(7):
            j = np.random.randint(i, 52)
            tmp = deck[i]; deck[i] = deck[j]; deck[j] = tmp

        c0, c1 = deck[0], deck[1]
        board = deck[2:7]

        street_idx = idx % 3
        b_cnt = 3 + street_idx
        street_norm = 0.33 if street_idx == 0 else (0.66 if street_idx == 1 else 1.00)

        wetness, blocker_score = compute_board_features_numba(c0, c1, board, b_cnt)

        tight = np.random.uniform(0.10, 0.92)
        bluff = np.random.uniform(0.10, 0.90)
        fold_p = np.random.uniform(0.10, 0.90)
        uncertainty = np.random.uniform(0.08, 0.95)

        pressure = np.random.uniform(0.10, 0.95)
        initiative = np.random.uniform(0.10, 0.95)
        story_cred = np.random.uniform(0.15, 0.95)
        self_img = np.random.uniform(0.15, 0.95)

        trust_prof = np.random.uniform(0.15, 0.95)
        trust_mem = np.random.uniform(0.15, 0.95)
        deception = np.random.uniform(0.08, 0.92)
        rng_tight = np.random.uniform(0.12, 0.90)
        commit = np.random.uniform(0.12, 0.92)
        probe_drive = np.random.uniform(0.05, 0.92)

        pf_aggr = 1.0 if (np.random.random() < 0.55) else 0.0
        r_act = np.random.random()
        if r_act < 0.48:
            pot_odds = 0.0; raises = 0
        elif r_act < 0.84:
            bet_rel = np.random.uniform(0.25, 2.20)
            pot_odds = bet_rel / (1.0 + 2.0 * bet_rel)
            raises = 1
        else:
            bet_rel = np.random.uniform(0.75, 2.50)
            pot_odds = bet_rel / (1.0 + 2.0 * bet_rel)
            raises = 2

        raises_norm = min(1.0, raises / 3.0)
        momentum = np.random.uniform(-1.0, 1.0)
        dealer = 1.0 if (idx & 1) == 0 else 0.0

        min_pf_score = 14 + int(rng_tight * 60)
        if pf_aggr == 0:
            min_pf_score += 8
        if raises > 0:
            min_pf_score += raises * 10
        if min_pf_score > 82:
            min_pf_score = 82

        mc_sims = 36
        wins_now = 0.0
        wins_river = 0.0
        opp_riv_eqs = np.empty(mc_sims, dtype=np.float32)
        ai_beats_op = np.empty(mc_sims, dtype=np.float32)

        cur_b3 = board[3] if b_cnt >= 4 else np.int32(-1)
        cur_b4 = board[4] if b_cnt >= 5 else np.int32(-1)
        sc_ai_now = eval_fast7_numba(c0, c1, board[0], board[1], board[2], cur_b3, cur_b4)

        for sim in range(mc_sims):
            p0_idx = 7
            p1_idx = 8
            for _ in range(16):
                i0 = np.random.randint(7, 52)
                i1 = np.random.randint(7, 51)
                if i1 >= i0:
                    i1 += 1
                ca, cb = deck[i0], deck[i1]
                is_p = ((ca % 13) == (cb % 13))
                if PF_SCORE_52[ca, cb] >= min_pf_score or (is_p and np.random.random() < 0.5) or (np.random.random() < 0.125):
                    p0_idx, p1_idx = i0, i1
                    break
            p0, p1 = deck[p0_idx], deck[p1_idx]

            sc_op_now = eval_fast7_numba(p0, p1, board[0], board[1], board[2], cur_b3, cur_b4)
            if sc_ai_now > sc_op_now:
                wins_now += 1.0
            elif sc_ai_now == sc_op_now:
                wins_now += 0.5

            b3, b4 = board[3], board[4]
            if b_cnt == 3:
                r3 = np.random.randint(7, 52)
                while r3 == p0_idx or r3 == p1_idx:
                    r3 = (r3 + 1) if r3 < 51 else 7
                r4 = np.random.randint(7, 52)
                while r4 == p0_idx or r4 == p1_idx or r4 == r3:
                    r4 = (r4 + 1) if r4 < 51 else 7
                b3, b4 = deck[r3], deck[r4]
            elif b_cnt == 4:
                r4 = np.random.randint(7, 52)
                while r4 == p0_idx or r4 == p1_idx:
                    r4 = (r4 + 1) if r4 < 51 else 7
                b4 = deck[r4]

            sc_ai_riv = eval_fast7_numba(c0, c1, board[0], board[1], board[2], b3, b4)
            sc_op_riv = eval_fast7_numba(p0, p1, board[0], board[1], board[2], b3, b4)

            res = 1.0 if sc_ai_riv > sc_op_riv else (0.5 if sc_ai_riv == sc_op_riv else 0.0)
            wins_river += res
            ai_beats_op[sim] = res
            opp_riv_eqs[sim] = min(1.0, sc_op_riv / 5500000.0)
        eq_now = wins_now / float(mc_sims)
        eq_river = wins_river / float(mc_sims)
        draw_pot = max(0.0, eq_river - eq_now)

        r_lvl = np.random.random()
        bb_val = 20.0 if r_lvl < 0.25 else (30.0 if r_lvl < 0.50 else (50.0 if r_lvl < 0.75 else (80.0 if r_lvl < 0.90 else 150.0)))
        eff_bb = (200.0 + np.random.random() * 1600.0) / bb_val
        pot_bb = 4.5 + raises * 5.0 + np.random.uniform(0.0, 4.0)
        spr = min(1.0, max(0.05, (eff_bb / pot_bb) / 10.0))

        to_call_pot = pot_odds / max(1e-4, 1.0 - pot_odds) if pot_odds > 0.0 else 0.0
        cur_pot = 1.0 + to_call_pot
        mdf = 1.0 / (1.0 + to_call_pot) if to_call_pot > 0.0 else 1.0

        eff_tight = tight * trust_prof + 0.50 * (1.0 - trust_prof)
        eff_bluff = bluff * trust_prof + 0.45 * (1.0 - trust_prof)
        eff_fold = fold_p * trust_prof + 0.45 * (1.0 - trust_prof)
        eff_init = initiative * trust_mem + 0.50 * (1.0 - trust_mem)
        eff_cred = story_cred * trust_mem + 0.70 * (1.0 - trust_mem)

        ev_fold = 0.0
        pos_bonus = 0.05 if dealer > 0.5 else -0.04
        oop_tax = 0.05 if (dealer < 0.5 and draw_pot < 0.04 and 0.35 < eq_now < 0.68) else 0.0
        eff_eq = min(0.98, max(0.02, eq_river - oop_tax))
        is_sd_value = (0.42 <= eq_now <= 0.70) and (draw_pot < 0.04)

        # 1. CHECK / CALL
        if to_call_pot <= 0.001:
            trap_bonus = deception * max(0.0, eq_now - 0.80) * 0.35 * (1.0 - max(0.0, self_img - 0.5))
            protect_need = min(1.0, max(0.0, (eq_now - 0.30) * 1.5))
            free_card_tax = (0.07 + wetness * 0.14) * (1.0 - street_norm * 0.45) * protect_need
            river_sd_bonus = 0.18 if (street_norm > 0.85 and is_sd_value) else 0.0
            free_check_floor = 0.06 if eq_river < 0.35 else 0.0
            ev_call = free_check_floor + eff_eq * (0.82 + pos_bonus) + trap_bonus + river_sd_bonus - free_card_tax
        else:
            blocker_catch = blocker_score * 0.11 if street_norm > 0.8 else blocker_score * 0.05
            cred_pen = max(0.0, 0.62 - eff_cred) * (0.72 if eff_bluff > 0.45 else -0.22)
            catch_gate = min(1.0, max(0.0, (eq_now - 0.25) * 4.5))
            bluff_catch = (eff_bluff * (0.12 if street_norm > 0.8 else 0.05) + cred_pen - momentum * 0.05 + blocker_catch) * catch_gate

            mdf_bonus = 0.0
            if to_call_pot >= 1.15:
                top_req = 1.0 - max(0.28, mdf)
                if (eq_now + blocker_score * 0.20) >= top_req and eff_bluff > 0.48:
                    mdf_bonus = 0.16 * (eff_bluff - 0.45) * 2.0 + blocker_score * 0.08
                elif eq_river < 0.40:
                    mdf_bonus = -0.18

            adj_eq = min(0.96, max(0.04, eff_eq + bluff_catch + mdf_bonus + pos_bonus * 0.5))
            implied = draw_pot * (1.0 - eff_fold * 0.7) * min(spr, 0.85) * 1.10 * (1.0 - street_norm * 0.5) if street_norm < 0.85 else 0.0
            ev_call = cur_pot * adj_eq - to_call_pot + implied

        # 2. BET SMALL (50% пота / мин-рейз)
        bet_small = min(spr * 10.0, max(to_call_pot * 2.0, 0.48))
        if bet_small <= to_call_pot + 0.05:
            ev_bet_small = -3.5
        else:
            cbet_boost = 0.11 if (pf_aggr > 0.5 and street_norm < 0.4) else (eff_init - 0.5) * 0.14
            img_drop = max(0.0, (self_img - 0.55) * 0.45)
            fe_small = eff_fold * (0.55 - wetness * 0.10) + cbet_boost - raises_norm * 0.24 - img_drop + pos_bonus + momentum * 0.04
            if to_call_pot > 0.0:
                fe_small *= 0.68
            fe_small = min(0.80, max(0.05, fe_small))

            order = np.argsort(opp_riv_eqs)
            keep_cnt = max(3, int(round(mc_sims * (1.0 - fe_small * 0.85))))
            sum_w = 0.0
            for k in range(mc_sims - keep_cnt, mc_sims):
                sum_w += ai_beats_op[order[k]]
            called_eq_small = max(0.04, (sum_w / float(keep_cnt)) - oop_tax * 0.5)

            value_ext = max(0.0, eq_now - 0.56) * (1.0 - eff_fold + img_drop * 0.5) * 0.45
            barrel_brake = max(0.0, (pressure - 0.60) * 0.38)
            has_pot_or_blk = (draw_pot >= 0.06) or (blocker_score >= 0.45)
            semibluff = max(0.0, draw_pot * 0.65 + blocker_score * 0.14 - barrel_brake) if (street_norm < 0.8 and has_pot_or_blk) else 0.0
            probe_b = probe_drive * 0.34 * (1.0 - barrel_brake) if (to_call_pot == 0.0 and raises_norm == 0.0 and street_norm < 0.7 and wetness < 0.48) else 0.0

            ev_called_s = (1.0 + bet_small * 2.0) * called_eq_small - bet_small + value_ext + semibluff
            ev_bet_small = max(-3.5, fe_small * cur_pot + (1.0 - fe_small) * ev_called_s + probe_b)

            if street_norm > 0.8:
                if eq_now < 0.28 and blocker_score < 0.45:
                    ev_bet_small -= 0.38
                elif is_sd_value:
                    ev_bet_small -= 0.24
            elif eq_river < 0.32 and not has_pot_or_blk:
                ev_bet_small -= 0.16

        # 3. BET BIG / OVERBET / ALL-IN (115%+ пота)
        bet_big = min(spr * 10.0, max(to_call_pot * 3.1, 1.10))
        if spr * 10.0 < to_call_pot + 0.15:
            ev_bet_big = -99.0
        else:
            img_drop = max(0.0, (self_img - 0.55) * 0.45)
            fe_big = eff_fold * (0.64 - wetness * 0.08) + eff_tight * 0.14 + blocker_score * 0.12 * wetness - raises_norm * 0.22 - img_drop + pos_bonus
            if to_call_pot > 0.0:
                fe_big *= 0.75
            fe_big = min(0.86, max(0.05, fe_big))

            order = np.argsort(opp_riv_eqs)
            keep_cnt_b = max(2, int(round(mc_sims * (1.0 - fe_big * 0.90))))
            sum_wb = 0.0
            for k in range(mc_sims - keep_cnt_b, mc_sims):
                sum_wb += ai_beats_op[order[k]]
            called_eq_big = max(0.03, (sum_wb / float(keep_cnt_b)) - oop_tax * 0.5)

            protect_b = (0.12 + wetness * 0.35) * max(0.0, eq_now - 0.68)
            low_spr_jam = 0.30 if (spr <= 0.18 and (eq_river > 0.56)) else 0.0
            img_trap = max(0.0, (self_img - 0.55)) * max(0.0, eq_now - 0.72) * 0.85
            thin_tax = (0.72 if street_norm > 0.8 else 0.42) if (eq_now < 0.76 and draw_pot < 0.06 and spr > 0.25) else 0.0

            river_bluff = 0.0
            if street_norm > 0.8:
                if eq_now < 0.28:
                    if blocker_score >= 0.55 and eff_fold > 0.52 and pressure < 0.70 and img_drop < 0.15:
                        river_bluff = (0.30 + blocker_score * 0.36) * (0.5 + deception * 0.5)
                    elif blocker_score < 0.45:
                        river_bluff = -0.42
                elif is_sd_value:
                    river_bluff = -0.34

            ev_called_b = (1.0 + bet_big * 2.0) * called_eq_big - bet_big + protect_b + low_spr_jam + img_trap - thin_tax
            ev_bet_big = max(-4.5, fe_big * cur_pot + (1.0 - fe_big) * ev_called_b + river_bluff)

        X_out[idx, 0] = eq_now; X_out[idx, 1] = eq_river; X_out[idx, 2] = blocker_score
        X_out[idx, 3] = wetness; X_out[idx, 4] = pot_odds; X_out[idx, 5] = mdf
        X_out[idx, 6] = spr; X_out[idx, 7] = street_norm; X_out[idx, 8] = pf_aggr
        X_out[idx, 9] = raises_norm; X_out[idx, 10] = momentum; X_out[idx, 11] = dealer

        X_out[idx, 12] = tight; X_out[idx, 13] = bluff; X_out[idx, 14] = fold_p; X_out[idx, 15] = uncertainty
        X_out[idx, 16] = pressure; X_out[idx, 17] = initiative; X_out[idx, 18] = story_cred; X_out[idx, 19] = self_img
        X_out[idx, 20] = trust_prof; X_out[idx, 21] = trust_mem; X_out[idx, 22] = deception
        X_out[idx, 23] = rng_tight; X_out[idx, 24] = commit; X_out[idx, 25] = probe_drive

        Y_out[idx, 0] = ev_fold; Y_out[idx, 1] = ev_call; Y_out[idx, 2] = ev_bet_small; Y_out[idx, 3] = ev_bet_big

    return X_out, Y_out
# ==============================================================================
# 3. НЕЙРОСЕТЕВАЯ АРХИТЕКТУРА (FP32-УЧИТЕЛЬ + QAT KAN-FiLM СТУДЕНТ)
# ==============================================================================

def ste_clamp(x, min_v, max_v):
    return (torch.clamp(x, min_v, max_v) - x).detach() + x

def leaky_unit_clamp(x, slope=0.05):
    y_hard = torch.clamp(x, 0.0, 1.0)
    y_soft = torch.where(x < 0.0, x * slope, torch.where(x > 1.0, 1.0 + (x - 1.0) * slope, x))
    return (y_hard - y_soft).detach() + y_soft

class QATLinear(nn.Module):
    def __init__(self, in_features, out_features, w_std=0.18, b_init=0.0):
        super().__init__()
        self.fc = nn.Linear(in_features, out_features)
        nn.init.normal_(self.fc.weight, mean=0.0, std=w_std)
        nn.init.constant_(self.fc.bias, b_init)

    def forward(self, x, is_output=False):
        w_q = ste_clamp(self.fc.weight, -127.0 / SCALE, 127.0 / SCALE)
        b_q = ste_clamp(self.fc.bias, -12.0, 12.0)
        z = F.linear(x, w_q, b_q)
        if is_output:
            return z
        return leaky_unit_clamp(z)

class PiecewiseKAN_QAT(nn.Module):
    def __init__(self, num_features=6, num_bins=8):
        super().__init__()
        self.num_features = num_features
        self.num_bins = num_bins
        init_knots = torch.linspace(0.05, 0.95, num_bins + 1).unsqueeze(0).repeat(num_features, 1)
        self.knots = nn.Parameter(init_knots)

    def forward(self, x):
        knots_q = ste_clamp(self.knots, 0.0, 1.0)
        x_clamped = torch.clamp(x, 0.0, 1.0)
        scaled = x_clamped * self.num_bins
        idx0 = torch.clamp(torch.floor(scaled).long(), 0, self.num_bins - 1)
        idx1 = idx0 + 1
        frac = scaled - idx0.float()

        k_exp = knots_q.unsqueeze(0).expand(x.shape[0], -1, -1)
        v0 = torch.gather(k_exp, 2, idx0.unsqueeze(-1)).squeeze(-1)
        v1 = torch.gather(k_exp, 2, idx1.unsqueeze(-1)).squeeze(-1)
        return v0 + (v1 - v0) * frac

    def smoothness_loss(self):
        d1 = self.knots[:, 1:] - self.knots[:, :-1]
        d2 = d1[:, 1:] - d1[:, :-1]
        return (d2 ** 2).mean()

class FiLMBlock_QAT(nn.Module):
    def __init__(self, ctx_features=14, target_features=48):
        super().__init__()
        self.fc_gamma = QATLinear(ctx_features, target_features, w_std=0.12, b_init=0.65)

    def forward(self, h, x_ctx):
        w_q = ste_clamp(self.fc_gamma.fc.weight, -127.0 / SCALE, 127.0 / SCALE)
        zg = F.linear(x_ctx, w_q, self.fc_gamma.fc.bias)
        gamma = ste_clamp(zg, 0.0, 2.0)
        return leaky_unit_clamp(h * gamma)

class PostflopTeacher_FP32(nn.Module):
    def __init__(self, in_features=26, h1=256, h2=128, out_actions=4):
        super().__init__()
        self.net = nn.Sequential(
            nn.Linear(in_features, h1),
            nn.GELU(),
            nn.Linear(h1, h2),
            nn.GELU(),
            nn.Linear(h2, out_actions)
        )

    def forward(self, x):
        return self.net(x)

class PostflopKANFiLMNet_QAT(nn.Module):
    def __init__(self, kan_f=6, tact_f=17, ctx_f=14, h1_size=48, h2_size=24, out_actions=4):
        super().__init__()
        self.kan_f = kan_f
        self.kan = PiecewiseKAN_QAT(kan_f, num_bins=8)
        self.fc_tact1 = QATLinear(tact_f, h1_size, w_std=0.18, b_init=0.25)
        self.film = FiLMBlock_QAT(ctx_f, h1_size)
        self.fc_tact2 = QATLinear(h1_size, h2_size, w_std=0.18, b_init=0.25)
        self.fc_out = QATLinear(h2_size, out_actions, w_std=0.15, b_init=0.0)

    def forward(self, x):
        x_kan_mapped = self.kan(x[:, :self.kan_f])
        x_tact_rest = x[:, self.kan_f:12]
        x_direct_ctx = torch.stack([x[:, 13], x[:, 14], x[:, 18], x[:, 22], x[:, 25]], dim=1)
        x_ctx = x[:, 12:]

        x_tact = torch.cat([x_kan_mapped, x_tact_rest, x_direct_ctx], dim=-1)
        h1 = self.fc_tact1(x_tact, is_output=False)
        h1_mod = self.film(h1, x_ctx)
        h2 = self.fc_tact2(h1_mod, is_output=False)
        return self.fc_out(h2, is_output=True)

def eval_kan_pico_int(x_int, knots_i):
    out = np.zeros(len(x_int), dtype=np.int64)
    for i in range(len(x_int)):
        v = int(np.clip(x_int[i], 0, SCALE))
        if v >= SCALE:
            out[i] = knots_i[i, 8]
        else:
            b = v >> 4
            rem = v & 15
            k0 = int(knots_i[i, b])
            k1 = int(knots_i[i, b + 1])
            out[i] = k0 + ((k1 - k0) * rem) // 16
    return out

def eval_postflop_pico_int(x_vec, knots_i, wt1, bt1, wf, bf, wt2, bt2, wo, bo):
    x_int = np.round(x_vec * SCALE).astype(np.int64)
    x_kan_mapped = eval_kan_pico_int(x_int[:6], knots_i)
    x_direct_ctx = np.array([x_int[13], x_int[14], x_int[18], x_int[22], x_int[25]], dtype=np.int64)
    x_tact = np.concatenate([x_kan_mapped, x_int[6:12], x_direct_ctx])
    x_ctx = x_int[12:]

    z1 = (x_tact @ wt1 + bt1) // SCALE
    h1 = np.clip(z1, 0, SCALE)

    zg = (x_ctx @ wf + bf) // SCALE
    gamma = np.clip(zg, 0, SCALE * 2)

    h1_mod = np.clip((h1 * gamma) // SCALE, 0, SCALE)

    z2 = (h1_mod @ wt2 + bt2) // SCALE
    h2 = np.clip(z2, 0, SCALE)

    q_vals_scaled = h2 @ wo + bo
    return q_vals_scaled / float(SCALE * SCALE)
# ==============================================================================
# 4. ВЕРИФИКАЦИЯ ПОКЕРНОЙ ЛОГИКИ (10 ЮНИТ-ТЕСТОВ) И БЫСТРЫЙ МОНТЕ-КАРЛО
# ==============================================================================

def verify_postflop_model(predict_fn, tag="Учитель"):
    """Проверяет адекватность решений на 10 эталонных постфлоп-сценариях."""
    # 1. Контбет на сухом флопе с топ-парой -> BetSmall или BetBig (2, 3)
    q_cb = predict_fn([0.70, 0.72, 0.20, 0.15, 0.00, 1.00, 0.70, 0.33, 1.00, 0.00, 0.00, 1.00,
                       0.50, 0.50, 0.50, 0.20, 0.30, 0.80, 0.85, 0.50, 0.85, 0.85, 0.50, 0.50, 0.60, 0.25])
    assert np.argmax(q_cb) in (2, 3), f"[{tag}] ТЕСТ 1: Нет контбета с топ-парой (Q={q_cb})"

    # 2. Мусор на ривере без блокеров -> Чек/Фолд (0, 1), а с топ-блокером блеф сильнее
    tr = [0.08, 0.08, 0.05, 0.75, 0.00, 1.00, 0.60, 1.00, 1.00, 0.00, 0.00, 1.00,
          0.65, 0.25, 0.72, 0.15, 0.35, 0.75, 0.80, 0.45, 0.85, 0.85, 0.75, 0.55, 0.50, 0.10]
    bl = list(tr); bl[2] = 0.88
    q_tr, q_bl = predict_fn(tr), predict_fn(bl)
    assert np.argmax(q_tr) in (0, 1), f"[{tag}] ТЕСТ 2А: Блеф мусором без блокеров (Q={q_tr})"
    assert q_bl[3] > q_tr[3] + 0.10, f"[{tag}] ТЕСТ 2Б: Блокер не усилил блеф ({q_bl[3]:.2f} vs {q_tr[3]:.2f})"

    # 3. Воздух на мокром флопе без позиции -> Check (0, 1)
    q_wfa = predict_fn([0.10, 0.14, 0.05, 0.80, 0.00, 1.00, 0.75, 0.33, 0.00, 0.00, 0.00, 0.00,
                        0.30, 0.40, 0.30, 0.20, 0.30, 0.50, 0.85, 0.50, 0.85, 0.85, 0.35, 0.50, 0.50, 0.05])
    assert np.argmax(q_wfa) in (0, 1), f"[{tag}] ТЕСТ 3: Ставка с воздухом в мокрый борд (Q={q_wfa})"

    # 4. Средняя пара на ривере -> Check (1) ради шоудаун-велью
    q_mp = predict_fn([0.54, 0.54, 0.15, 0.40, 0.00, 1.00, 0.65, 1.00, 1.00, 0.00, 0.00, 1.00,
                       0.55, 0.35, 0.50, 0.20, 0.40, 0.65, 0.80, 0.50, 0.85, 0.85, 0.40, 0.55, 0.50, 0.15])
    assert np.argmax(q_mp) == 1, f"[{tag}] ТЕСТ 4: Не чекает среднюю пару на ривере (Q={q_mp})"

    # 5. Сильное комбо-дро на флопе (eq_now=0.25, eq_river=0.54) -> не фолдит (1, 2, 3)
    q_fd = predict_fn([0.25, 0.54, 0.30, 0.55, 0.25, 0.66, 0.85, 0.33, 0.00, 0.33, 0.00, 1.00,
                       0.45, 0.40, 0.35, 0.20, 0.45, 0.35, 0.85, 0.50, 0.85, 0.85, 0.45, 0.45, 0.55, 0.20])
    assert np.argmax(q_fd) in (1, 2, 3), f"[{tag}] ТЕСТ 5: Выкидывает сильное комбо-дро (Q={q_fd})"

    # 6. Защита по MDF против овербет-спамера на ривере с блокером -> не фолдит
    q_ob = predict_fn([0.64, 0.64, 0.78, 0.60, 0.42, 0.36, 0.50, 1.00, 0.00, 0.33, 0.00, 1.00,
                       0.42, 0.85, 0.60, 0.15, 0.80, 0.20, 0.30, 0.50, 0.88, 0.85, 0.55, 0.45, 0.65, 0.20])
    assert np.argmax(q_ob) in (1, 2, 3), f"[{tag}] ТЕСТ 6: Выбросил блафкетчер по MDF (Q={q_ob})"

    # 7. Велью-бет против Автоответчика на ривере (eq=0.76) -> Bet (2, 3)
    q_vb = predict_fn([0.76, 0.76, 0.25, 0.25, 0.00, 1.00, 0.60, 1.00, 1.00, 0.00, 0.00, 1.00,
                       0.25, 0.15, 0.12, 0.15, 0.30, 0.75, 0.85, 0.50, 0.88, 0.85, 0.25, 0.25, 0.55, 0.20])
    assert np.argmax(q_vb) in (2, 3), f"[{tag}] ТЕСТ 7: Не добирает с автоответчика (Q={q_vb})"

    # 8. Учет правдоподобности линии (story_cred)
    q_c_low = predict_fn([0.56, 0.56, 0.40, 0.50, 0.33, 0.50, 0.55, 1.00, 0.00, 0.33, 0.00, 1.00,
                          0.35, 0.85, 0.45, 0.15, 0.75, 0.25, 0.15, 0.50, 0.88, 0.88, 0.50, 0.40, 0.60, 0.20])
    q_c_hi  = predict_fn([0.56, 0.56, 0.40, 0.50, 0.33, 0.50, 0.55, 1.00, 0.00, 0.33, 0.00, 1.00,
                          0.75, 0.15, 0.60, 0.15, 0.75, 0.25, 0.92, 0.50, 0.88, 0.88, 0.20, 0.75, 0.60, 0.20])
    assert q_c_low[1] > q_c_hi[1] + 0.18, f"[{tag}] ТЕСТ 8: Не учитывает story_cred ({q_c_low[1]:.2f} vs {q_c_hi[1]:.2f})"

    # 9. Низкий SPR (0.12) с флеш-дро (eq_now=0.35, eq_riv=0.60) -> пуш/ставка (2, 3)
    q_ls = predict_fn([0.35, 0.60, 0.35, 0.45, 0.00, 1.00, 0.12, 0.33, 1.00, 0.00, 0.00, 1.00,
                       0.50, 0.40, 0.55, 0.20, 0.40, 0.75, 0.85, 0.50, 0.85, 0.85, 0.45, 0.50, 0.82, 0.25])
    assert np.argmax(q_ls) in (2, 3), f"[{tag}] ТЕСТ 9: Не пушит на низком SPR с дро (Q={q_ls})"

    # 10. Слоуплей натсов (eq=0.94) на сухом флопе против Маньяка vs Скалы -> чек привлекательнее
    q_nm = predict_fn([0.94, 0.94, 0.20, 0.10, 0.00, 1.00, 0.85, 0.33, 1.00, 0.00, 0.00, 1.00,
                       0.20, 0.88, 0.25, 0.15, 0.30, 0.75, 0.85, 0.35, 0.90, 0.88, 0.85, 0.25, 0.55, 0.15])
    q_nn = predict_fn([0.94, 0.94, 0.20, 0.10, 0.00, 1.00, 0.85, 0.33, 1.00, 0.00, 0.00, 1.00,
                       0.85, 0.10, 0.80, 0.15, 0.30, 0.75, 0.85, 0.50, 0.90, 0.88, 0.15, 0.80, 0.55, 0.15])
    assert q_nm[1] > q_nn[1] + 0.015, f"[{tag}] ТЕСТ 10: Не провоцирует блеф маньяка с натсами ({q_nm[1]:.2f} vs {q_nn[1]:.2f})"

    print(f"      [OK] Все 10 покерных юнит-тестов ({tag}) пройдены успешно!")

@njit
def mc_dual_equity_numba(c0, c1, board, b_cnt, rng_tight_f, pf_aggr, street_raises, sims=24):
    """Одновременно вычисляет (eq_now, eq_river) против отфильтрованного диапазона оппонента."""
    used = np.zeros(52, dtype=np.int8)
    used[c0] = 1
    used[c1] = 1
    for i in range(b_cnt):
        used[board[i]] = 1

    rem = np.empty(52 - 2 - b_cnt, dtype=np.int32)
    rem_cnt = 0
    for c in range(52):
        if used[c] == 0:
            rem[rem_cnt] = c
            rem_cnt += 1

    min_pf_score = 14 + int(rng_tight_f * 60)
    if pf_aggr == 0:
        min_pf_score += 8
    if street_raises > 0:
        min_pf_score += street_raises * 10
    if min_pf_score > 82:
        min_pf_score = 82

    cur_b3 = board[3] if b_cnt >= 4 else np.int32(-1)
    cur_b4 = board[4] if b_cnt >= 5 else np.int32(-1)
    sc_a_now = eval_fast7_numba(c0, c1, board[0], board[1], board[2], cur_b3, cur_b4)

    wins_now = 0.0
    wins_riv = 0.0

    for _ in range(sims):
        p0 = rem[0]; p1 = rem[1]
        for _attempt in range(16):
            i0 = np.random.randint(0, rem_cnt)
            i1 = np.random.randint(0, rem_cnt - 1)
            if i1 >= i0:
                i1 += 1
            ca, cb = rem[i0], rem[i1]
            is_pair = ((ca % 13) == (cb % 13))
            if PF_SCORE_52[ca, cb] >= min_pf_score or (is_pair and np.random.random() < 0.5) or (np.random.random() < 0.125):
                p0, p1 = ca, cb
                break

        sc_b_now = eval_fast7_numba(p0, p1, board[0], board[1], board[2], cur_b3, cur_b4)
        if sc_a_now > sc_b_now:
            wins_now += 1.0
        elif sc_a_now == sc_b_now:
            wins_now += 0.5

        b3 = cur_b3; b4 = cur_b4
        if b_cnt == 3:
            i3 = np.random.randint(0, rem_cnt)
            while rem[i3] == p0 or rem[i3] == p1:
                i3 = (i3 + 1) % rem_cnt
            i4 = np.random.randint(0, rem_cnt)
            while rem[i4] == p0 or rem[i4] == p1 or i4 == i3:
                i4 = (i4 + 1) % rem_cnt
            b3, b4 = rem[i3], rem[i4]
        elif b_cnt == 4:
            i4 = np.random.randint(0, rem_cnt)
            while rem[i4] == p0 or rem[i4] == p1:
                i4 = (i4 + 1) % rem_cnt
            b4 = rem[i4]

        sc_a_riv = eval_fast7_numba(c0, c1, board[0], board[1], board[2], b3, b4)
        sc_b_riv = eval_fast7_numba(p0, p1, board[0], board[1], board[2], b3, b4)
        if sc_a_riv > sc_b_riv:
            wins_riv += 1.0
        elif sc_a_riv == sc_b_riv:
            wins_riv += 0.5

    return wins_now / float(sims), wins_riv / float(sims)
@njit
def sim_archetype_policy(arch, street, pf_eq, post_eq, draw_p, call_val, pot, p_stack, can_raise, min_raise_to, p_bet, bb_cur):
    """Симуляция 10 архетипов оппонента для турнирного RL."""
    eq = pf_eq if street == 0 else min(0.98, post_eq + draw_p * 0.35)
    pot_odds = call_val / max(1.0, float(pot + call_val))
    act = 1; target_bet = 0

    if arch == 0:    # Скала
        if call_val > 0 and eq < 0.58 + pot_odds * 0.42:
            act = 0
        elif can_raise and eq > 0.80:
            act = 2; target_bet = p_bet + int((pot + call_val) * 0.85)
    elif arch == 1:  # Маньяк
        if call_val > 0 and eq < 0.22 and np.random.random() < 0.45:
            act = 0
        elif can_raise and np.random.random() < 0.62:
            act = 2; target_bet = p_bet + int((pot + call_val) * (1.35 if np.random.random() < 0.35 else 0.75))
    elif arch == 2:  # Автоответчик
        if call_val > 0 and eq < 0.16:
            act = 0
        elif can_raise and eq > 0.88:
            act = 2; target_bet = p_bet + int((pot + call_val) * 0.65)
    elif arch == 4:  # Блеф-машина
        if call_val > 0 and eq < pot_odds + 0.06:
            act = 0
        elif can_raise and (eq > 0.74 or (street > 0 and eq < 0.30 and np.random.random() < 0.55)):
            act = 2; target_bet = p_bet + int((pot + call_val) * 0.90)
    elif arch == 5:  # Овербет-спамер
        if call_val > 0 and eq < pot_odds + 0.10:
            act = 0
        elif can_raise and (eq > 0.76 or (street > 0 and np.random.random() < 0.42)):
            act = 2; target_bet = p_bet + int((pot + call_val) * 1.65)
    elif arch == 7:  # Траппер
        if call_val > 0 and eq < 0.42:
            act = 0
        elif can_raise and street == 3 and eq > 0.75:
            act = 2; target_bet = p_bet + int((pot + call_val) * 1.25)
    elif arch == 8:  # Мин-рейзер
        if call_val > 0 and eq < pot_odds + 0.12:
            act = 0
        elif can_raise and ((street == 0 and np.random.random() < 0.75) or (street == 1 and np.random.random() < 0.60)):
            act = 2; target_bet = min_raise_to if street == 0 else (p_bet + int((pot + call_val) * 0.35))
    elif arch == 9:  # Ривер-овербеттер
        if call_val > 0 and eq < pot_odds + 0.07:
            act = 0
        elif can_raise and street == 3 and (eq > 0.80 or (eq < 0.28 and np.random.random() < 0.48)):
            act = 2; target_bet = p_bet + int((pot + call_val) * 1.80)
    else:            # ТАГ / Хамелеон
        if call_val > 0 and eq < pot_odds + 0.08:
            act = 0
        elif can_raise and (eq > 0.72 or (street > 0 and eq < 0.26 and np.random.random() < 0.25)):
            act = 2; target_bet = p_bet + int((pot + call_val) * 0.80)

    if act == 2:
        if target_bet < min_raise_to:
            target_bet = min_raise_to
        target_bet = ((target_bet + 5) // 10) * 10
        add_val = target_bet - p_bet
        if add_val > p_stack:
            add_val = p_stack
        if add_val <= call_val:
            return 1, call_val
        return 2, add_val
    return act, call_val
# ==============================================================================
# 5. СИМУЛЯТОР ТУРНИРОВ SNG (1000 VS 1000, РОСТ БЛАЙНДОВ КАЖДЫЕ 6 РАЗДАЧ)
# ==============================================================================

class SNGTournamentSimV11:
    """Точный симулятор Heads-Up SNG на базе CognitiveEngine и табличного PreflopSolver."""
    def __init__(self, cache_path="nash_cache.npz"):
        self.pf_solver = PreflopSolver(cache_path)

    @torch.no_grad()
    def play_match(self, post_net, device, opp_arch=10, temp=1.0, opp_post_net=None, match_seed=None):
        post_net.eval()
        if opp_post_net is not None:
            opp_post_net.eval()

        rng = np.random.RandomState(match_seed) if match_seed is not None else np.random

        p_stack = START_STACK
        ai_stack = START_STACK
        dealer = int(rng.randint(0, 2))
        hand_num = 0
        momentum = 0.0

        cog = CognitiveEngine()
        post_traj = []

        while p_stack > 0 and ai_stack > 0 and hand_num < 120:
            hand_num += 1
            lvl = min(6, (hand_num - 1) // HANDS_PER_LVL)
            sb_cur, bb_cur = BLIND_LEVELS[lvl]

            cur_arch = opp_arch
            if opp_arch == 6:
                cur_arch = 0 if hand_num < 10 else 1

            start_ai_stack = ai_stack
            deck = rng.permutation(52).astype(np.int32)
            p_card = (int(deck[0]), int(deck[1]))
            ai_card = (int(deck[2]), int(deck[3]))
            board = deck[4:9]

            cog.on_new_hand()
            p_bet, ai_bet, pot = 0, 0, 0
            pf_aggr = -1
            ai_barrels, p_barrels = 0, 0

            if dealer == 0:
                p_bet = min(sb_cur, p_stack); p_stack -= p_bet
                ai_bet = min(bb_cur, ai_stack); ai_stack -= ai_bet
                cur_turn = 0
            else:
                ai_bet = min(sb_cur, ai_stack); ai_stack -= ai_bet
                p_bet = min(bb_cur, p_stack); p_stack -= p_bet
                cur_turn = 1
            pot = p_bet + ai_bet

            hand_post_steps = []
            st_flag = 0

            for street in range(4):
                if st_flag == 2:
                    break
                if street > 0:
                    p_bet, ai_bet = 0, 0
                    cur_turn = 1 - dealer
                    b_cnt = 2 + street
                    wet_f, blk_f = compute_board_features_numba(ai_card[0], ai_card[1], board, b_cnt)
                    cog.on_board_wetness(int(round(wet_f * SCALE)))
                else:
                    b_cnt = 0
                    wet_f, blk_f = 0.0, 0.0

                raise_step = bb_cur
                min_raise_to = bb_cur if street > 0 else bb_cur * 2
                street_raises = 0

                if not ((p_stack == 0 and ai_stack == 0) or (p_stack == 0 and ai_bet >= p_bet) or (ai_stack == 0 and p_bet >= ai_bet)):
                    moves_cnt = 0
                    while moves_cnt < 8:
                        if cur_turn == 0:  # ХОД ОППОНЕНТА
                            if p_stack == 0:
                                if ai_bet >= p_bet:
                                    break
                                cur_turn = 1; moves_cnt += 1; continue

                            call_val = max(0, min(p_stack, ai_bet - p_bet))
                            faced_int = min(SCALE, (call_val * SCALE) // max(1, pot + call_val)) if call_val > 0 else 0
                            can_bet = (p_stack > call_val and ai_stack > 0)
                            max_bet_to = min(p_bet + p_stack, ai_bet + ai_stack)

                            if cur_arch == 10 and opp_post_net is not None:
                                eff_s = min(p_stack, ai_stack + call_val)
                                if street == 0:
                                    act_op, add_val = self.pf_solver.decide_preflop(
                                        p_card[0], p_card[1], 1 - dealer, eff_s, pot, call_val,
                                        street_raises, bb_cur, min_raise_to, p_bet, ai_bet, ai_stack,
                                        list((64, 45, 58, 25)), list((19, 64, 102, 64)), list((100, 109, 50, 64, 64, 64))

                                    )

                                else:
                                    w_op, b_op = compute_board_features_numba(p_card[0], p_card[1], board, b_cnt)
                                    eq_n_op, eq_r_op = mc_dual_equity_numba(p_card[0], p_card[1], board, b_cnt, 0.5, 1 if pf_aggr == 0 else 0, street_raises, 14)
                                    po_op = call_val / max(1.0, float(pot + call_val))
                                    mdf_op = 1.0 - po_op
                                    spr_op = min(1.0, eff_s / max(1.0, float(pot * 10)))
                                    sv = np.array([
                                        eq_n_op, eq_r_op, b_op, w_op, po_op, mdf_op, spr_op, street / 3.0,
                                        1.0 if pf_aggr == 0 else 0.0, min(street_raises, 3) / 3.0, -momentum, float(1 - dealer),
                                        0.50, 0.35, 0.45, 0.20, 0.20, 0.50, 0.80, 0.50, 0.80, 0.85, 0.40, 0.50, 0.50, 0.50
                                    ], dtype=np.float32)
                                    lg = opp_post_net(torch.from_numpy(sv).unsqueeze(0).to(device))[0]
                                    msk = torch.ones(4, dtype=torch.bool, device=device)
                                    if call_val == 0: msk[0] = False
                                    if not can_bet: msk[2] = False; msk[3] = False
                                    a_op = int(torch.multinomial(torch.softmax(lg.masked_fill(~msk, -1e9), dim=0), 1).item())
                                    if a_op == 0: act_op, add_val = 0, 0
                                    elif a_op == 1: act_op, add_val = 1, call_val
                                    else:
                                        act_op = 2
                                        t_bet = p_bet + int((pot + call_val) * (0.55 if a_op == 2 else 1.15))
                                        if t_bet < min_raise_to: t_bet = min_raise_to
                                        t_bet = min(max_bet_to, ((t_bet + 5) // 10) * 10)
                                        add_val = min(p_stack, max(call_val + 1, t_bet - p_bet))
                            else:
                                eq_op_pf, _ = self.pf_solver.get_hand_indices(p_card[0], p_card[1])
                                eq_op_pf_f = eq_op_pf / 100.0
                                if street > 0:
                                    en_o, er_o = mc_dual_equity_numba(p_card[0], p_card[1], board, b_cnt, 0.5, 1 if pf_aggr == 0 else 0, street_raises, 12)
                                    draw_o = max(0.0, er_o - en_o)
                                else:
                                    er_o, draw_o = 0.5, 0.0
                                act_op, add_val = sim_archetype_policy(cur_arch, street, eq_op_pf_f, er_o, draw_o, call_val, pot, p_stack, can_bet, min_raise_to, p_bet, bb_cur)

                            # Обновление аналитического когнитивного ядра после хода оппонента
                            if act_op == 0 and call_val > 0:
                                cog.style_shock = (cog.opp_state[1] * 3) // 10
                                cog.update_profiler(0, 0, street, faced_int, 0, p_barrels, pf_aggr)
                                cog.update_memory(0, 0, 0, street, 0, 0)
                                ai_stack += pot; pot = 0; st_flag = 2; break
                            elif act_op == 1:
                                cog.style_shock = max(0, cog.opp_state[1] - 83)
                                btp_i = min(SCALE, (call_val * SCALE) // max(1, pot + call_val)) if call_val > 0 else 0
                                bn_i = min(SCALE, (call_val * SCALE) // max(1, pot * 2)) if call_val > 0 else 0
                                cog.update_profiler(51 if call_val > 0 else 32, btp_i, street, faced_int, 0, p_barrels, pf_aggr)
                                cog.update_memory(0, 42, bn_i, street, 0, 0)
                                p_stack -= call_val; p_bet += call_val; pot += call_val
                            else:
                                btp_i = min(SCALE, (add_val * SCALE) // max(1, pot + add_val))
                                bn_i = min(SCALE, (add_val * SCALE) // max(1, pot * 2))
                                act_c = SCALE if bn_i >= 74 else 96
                                cog.style_shock = clamp_int(((cog.opp_state[0] - 58) * 14) // 10 + ((64 - cog.opp_state[1]) * 6) // 10, 0, SCALE)
                                if cog.mem_state[1] > 80 or cog.mem_state[2] < 60 or bn_i > 74:
                                    cog.mem_shock = max(cog.mem_shock, min(SCALE, 70 + (bn_i // 2)))
                                cog.update_profiler(act_c, btp_i, street, faced_int, 0, p_barrels, pf_aggr)
                                cog.update_memory(0, act_c, bn_i, street, 0, 0)

                                p_stack -= add_val; p_bet += add_val; pot += add_val
                                raise_step = max(raise_step, p_bet - ai_bet)
                                min_raise_to = p_bet + raise_step
                                street_raises += 1; p_barrels += 1
                                if street == 0: pf_aggr = 0

                            cur_turn = 1
                        else:  # ХОД БОТА
                            if ai_stack == 0:
                                if p_bet >= ai_bet:
                                    break
                                cur_turn = 0; moves_cnt += 1; continue

                            call_val = max(0, min(ai_stack, p_bet - ai_bet))
                            eff_s = min(ai_stack, p_stack + call_val)
                            cog.update_brain(eff_s, bb_cur, momentum)

                            if street == 0:
                                act_ai, ai_raise = self.pf_solver.decide_preflop(
                                    ai_card[0], ai_card[1], dealer, eff_s, pot, call_val,
                                    street_raises, bb_cur, min_raise_to, ai_bet, p_bet, p_stack,
                                    cog.opp_state, cog.mem_state, cog.brain_state
                                )
                            else:
                                can_raise = (eff_s > call_val and p_stack > 0)
                                po = call_val / max(1.0, float(pot + call_val))
                                mdf = 1.0 - po
                                spr = min(1.0, eff_s / max(1.0, float(pot * 10)))
                                rng_t_f = cog.brain_state[3] / float(SCALE)
                                eq_now, eq_riv = mc_dual_equity_numba(ai_card[0], ai_card[1], board, b_cnt, rng_t_f, 1 if pf_aggr == 1 else 0, street_raises, 18)

                                s_vec = np.array([
                                    eq_now, eq_riv, blk_f, wet_f, po, mdf, spr, street / 3.0,
                                    1.0 if pf_aggr == 1 else 0.0, min(street_raises, 3) / 3.0, momentum, float(dealer),
                                    cog.opp_state[0] / SCALE, cog.opp_state[1] / SCALE, cog.opp_state[2] / SCALE, cog.opp_state[3] / SCALE,
                                    cog.mem_state[0] / SCALE, cog.mem_state[1] / SCALE, cog.mem_state[2] / SCALE, cog.mem_state[3] / SCALE,
                                    cog.brain_state[0] / SCALE, cog.brain_state[1] / SCALE, cog.brain_state[2] / SCALE,
                                    cog.brain_state[3] / SCALE, cog.brain_state[4] / SCALE, cog.brain_state[5] / SCALE
                                ], dtype=np.float32)

                                logits = post_net(torch.from_numpy(s_vec).unsqueeze(0).to(device))[0]
                                mask = torch.ones(4, dtype=torch.bool, device=device)
                                if call_val == 0: mask[0] = False
                                if not can_raise: mask[2] = False; mask[3] = False

                                probs = torch.softmax(logits.masked_fill(~mask, -1e9) / temp, dim=0)
                                act_choice = int(torch.multinomial(probs, 1).item())
                                hand_post_steps.append([s_vec, act_choice, mask.cpu().numpy(), 0.0])

                                if act_choice == 0:
                                    act_ai, ai_raise = 0, 0
                                elif act_choice == 1:
                                    act_ai, ai_raise = 1, 0
                                else:
                                    if act_choice == 2:
                                        if call_val == 0:
                                            sm = 0.45 + wet_f * 0.15
                                            if eq_now < 0.64 and wet_f < 0.45:
                                                sm -= (cog.brain_state[5] / SCALE) * 0.15
                                            t_bet = int(pot * sm)
                                        else:
                                            t_bet = p_bet * 2 + int((pot + call_val) * 0.25)
                                    else:
                                        sm = 1.30 if (street == 3 and call_val == 0 and (eq_now > 0.75 or blk_f > 0.55)) else 1.05
                                        t_bet = p_bet + int((pot + call_val) * sm)
                                    if t_bet < min_raise_to and act_choice != 3:
                                        t_bet = min_raise_to
                                    t_bet = ((t_bet + 5) // 10) * 10
                                    if t_bet > ai_bet + eff_s:
                                        t_bet = ai_bet + eff_s
                                    ai_raise = int(t_bet - ai_bet)
                                    if (eff_s - ai_raise) < (pot + ai_raise) // 4:
                                        ai_raise = int(eff_s)
                                    if ai_raise > call_val:
                                        act_ai = 2
                                    else:
                                        act_ai, ai_raise = 1, 0

                            if act_ai == 0 and call_val > 0:
                                cog.update_memory(SCALE, 0, 0, street, 0, 0)
                                p_stack += pot; pot = 0; st_flag = 2; break
                            elif act_ai == 2 and ai_raise > call_val:
                                max_ai_add = min(ai_stack, (p_bet + p_stack) - ai_bet)
                                if ai_raise > max_ai_add: ai_raise = max_ai_add
                                bn_i = min(SCALE, (ai_raise * SCALE) // max(1, pot * 2))
                                cog.update_memory(SCALE, SCALE if bn_i >= 74 else 96, bn_i, street, 0, 0)
                                ai_stack -= ai_raise; ai_bet += ai_raise; pot += ai_raise
                                raise_step = max(raise_step, ai_bet - p_bet)
                                min_raise_to = ai_bet + raise_step
                                street_raises += 1; ai_barrels += 1
                                if street == 0: pf_aggr = 1
                            else:
                                bn_i = min(SCALE, (call_val * SCALE) // max(1, pot * 2))
                                cog.update_memory(SCALE, 42, bn_i, street, 0, 0)
                                ai_stack -= call_val; ai_bet += call_val; pot += call_val

                            cur_turn = 0

                        moves_cnt += 1
                        if p_bet == ai_bet and moves_cnt >= 2: break
                        if p_stack == 0 and ai_bet >= p_bet: break
                        if ai_stack == 0 and p_bet >= ai_bet: break

                    if p_bet > ai_bet:
                        diff = p_bet - ai_bet; p_stack += diff; pot -= diff; p_bet = ai_bet
                    elif ai_bet > p_bet:
                        diff = ai_bet - p_bet; ai_stack += diff; pot -= diff; ai_bet = p_bet

            if st_flag != 2:
                sc_p = eval_fast7_numba(p_card[0], p_card[1], board[0], board[1], board[2], board[3], board[4])
                sc_ai = eval_fast7_numba(ai_card[0], ai_card[1], board[0], board[1], board[2], board[3], board[4])
                sd_str_p = clamp_int(int(sc_p / 55000.0), 1, SCALE)
                sd_str_ai = clamp_int(int(sc_ai / 55000.0), 0, SCALE)

                cog.update_profiler(64, 0, 3, 0, sd_str_p, p_barrels, pf_aggr)
                if p_barrels >= 2:
                    cog.update_memory(0, 96, 64, 3, SCALE if sd_str_p < 35 else 0, SCALE if sd_str_p > 65 else 0)
                sd_b_ai = SCALE if (ai_barrels >= 2 and sd_str_ai < 35 and sc_p > sc_ai) else 0
                sd_n_ai = SCALE if (ai_barrels >= 2 and sd_str_ai > 65) else 0
                cog.update_memory(SCALE, 96, 64, 3, sd_b_ai, sd_n_ai)

                if sc_p > sc_ai: p_stack += pot
                elif sc_ai > sc_p: ai_stack += pot
                else:
                    p_stack += pot // 2; ai_stack += (pot - pot // 2)
                pot = 0

            hand_delta = (ai_stack - start_ai_stack) / (bb_cur * 10.0)
            momentum = min(1.0, max(-1.0, momentum * 0.65 + hand_delta * 0.35))
            dealer = 1 - dealer

            for item in hand_post_steps:
                item[3] = hand_delta
                post_traj.append(item)

        match_win = 1.0 if ai_stack > p_stack else (-1.0 if ai_stack < p_stack else 0.0)
        for item in post_traj:
            item[3] = 0.65 * match_win + 0.35 * np.clip(item[3], -1.5, 1.5)

        return post_traj, (1 if ai_stack > p_stack else 0), match_win
# ==============================================================================
# 6. ТУРНИРНЫЙ RL (GRPO + PSRO), ДИСТИЛЛЯЦИЯ В INT8 И ЭКСПОРТ В MMBASIC
# ==============================================================================

def run_grpo_psro_postflop(post_base, rl_epochs=65, groups_per_epoch=14, group_size=4, lr=8e-5):
    device = torch.device("cuda" if torch.cuda.is_available() else "cpu")
    cpu_dev = torch.device("cpu")
    sim = SNGTournamentSimV11("nash_cache.npz")

    post_anchor = PostflopTeacher_FP32(26, 256, 128, 4).to(device)
    post_anchor.load_state_dict(post_base.state_dict())
    post_anchor.eval()

    post_net = PostflopTeacher_FP32(26, 256, 128, 4).to(device)
    post_net.load_state_dict(post_base.state_dict())
    optimizer = torch.optim.AdamW(post_net.parameters(), lr=lr, weight_decay=1e-4)

    psro_pool = [copy.deepcopy(post_anchor).cpu().eval()]
    post_cpu = PostflopTeacher_FP32(26, 256, 128, 4).eval()
    league_archs = (1, 3, 4, 5, 6, 7, 8, 9, 0, 2)

    print(f"\n[2/4] Турнирное GRPO + PSRO RL-обучение Постфлопа (SNG 1000 vs 1000, G={group_size})...")
    t0 = time.time()

    for ep in range(1, rl_epochs + 1):
        base_temp = max(0.85, 1.15 - (ep / rl_epochs) * 0.30)
        post_batch = []
        ep_wins = 0
        tot_matches = groups_per_epoch * group_size

        post_cpu.load_state_dict(post_net.state_dict())
        if ep in (20, 42):
            psro_pool.append(copy.deepcopy(post_cpu).eval())

        for g in range(groups_per_epoch):
            match_seed = 700000 + ep * 1009 + g * 37
            is_psro = (g % 2 == 0)
            arch = 10 if is_psro else league_archs[g % len(league_archs)]
            opp_po = psro_pool[(ep + g) % len(psro_pool)]

            group_results = []
            group_wins = []
            for k in range(group_size):
                t_k = base_temp * (0.90 + 0.07 * k)
                pot, won, m_win = sim.play_match(
                    post_cpu, cpu_dev, opp_arch=arch, temp=t_k, opp_post_net=opp_po, match_seed=match_seed
                )
                group_results.append((pot, m_win))
                group_wins.append(won)
                ep_wins += won

            mean_win = float(np.mean(group_wins))
            for pot, m_win in group_results:
                grpo_adv = (m_win - (mean_win * 2.0 - 1.0))
                for step in pot:
                    step[3] = 0.70 * grpo_adv + 0.30 * step[3]
                    post_batch.append(step)

        if len(post_batch) > 32:
            post_net.train()
            bx = torch.from_numpy(np.array([x[0] for x in post_batch], dtype=np.float32)).to(device)
            ba = torch.from_numpy(np.array([x[1] for x in post_batch], dtype=np.int64)).to(device)
            bm = torch.from_numpy(np.array([x[2] for x in post_batch], dtype=np.bool_)).to(device)
            br = torch.from_numpy(np.array([x[3] for x in post_batch], dtype=np.float32)).to(device)
            br = (br - br.mean()) / (br.std() + 1e-6)

            logits = post_net(bx).masked_fill(~bm, -1e9)
            log_p = torch.log_softmax(logits, dim=1)
            probs = torch.softmax(logits, dim=1)
            with torch.no_grad():
                anc_p = torch.softmax(post_anchor(bx).masked_fill(~bm, -1e9), dim=1)

            pg_loss = -(log_p.gather(1, ba.unsqueeze(1)).squeeze(1) * br).mean()
            kl_loss = F.kl_div(log_p, anc_p, reduction="batchmean")
            ent = -(probs * torch.clamp(log_p, -20.0, 0.0)).sum(dim=1).mean()
            loss = pg_loss + 0.24 * kl_loss - 0.02 * ent

            optimizer.zero_grad(); loss.backward()
            torch.nn.utils.clip_grad_norm_(post_net.parameters(), 1.0)
            optimizer.step()

        wr = (ep_wins / float(tot_matches)) * 100.0
        print_progress("GRPO+PSRO RL", ep, rl_epochs, t0, f"WinRate лиги: {wr:5.1f}%")

    print("\n[3/4] Контрольный турнир V11-RL против V11-Base (200 матчей SNG)...")
    post_rl_c = post_net.cpu().eval()
    post_anc_c = post_anchor.cpu().eval()
    wins_rl = 0
    for _ in range(200):
        _, won, _ = sim.play_match(post_rl_c, cpu_dev, opp_arch=10, temp=0.75, opp_post_net=post_anc_c)
        wins_rl += won
    print(f"      Результат реванша: RL выиграл {wins_rl}/200 матчей ({wins_rl / 2.0:.1f}% винрейт)!")
    return post_rl_c

def _write_data_array(f, arr, max_line_len=190):
    flat = np.asarray(arr).flatten()
    cur_line = "DATA "
    first_in_line = True
    for v in flat:
        token = f"{int(v):d}"
        sep = "" if first_in_line else ", "
        if len(cur_line) + len(sep) + len(token) > max_line_len and not first_in_line:
            f.write(cur_line + "\n")
            cur_line = "DATA " + token
            first_in_line = False
        else:
            cur_line += sep + token
            first_in_line = False
    if not first_in_line:
        f.write(cur_line + "\n")

def export_postflop_to_basic(knots_i, wt1, bt1, wf, bf, wt2, bt2, wo, bo, filename="postflop_nn_weights.bas"):
    """Экспортирует веса единственной нейросети (Postflop KAN+FiLM, 2914 чисел) в формат MMBasic."""
    group = (knots_i, wt1, bt1, wf, bf, wt2, bt2, wo, bo)
    total_params = sum(np.asarray(arr).size for arr in group)
    assert total_params == 2914, f"ОШИБКА ОБЪЕМА ВЕСОВ: {total_params} != 2914"

    with open(filename, "w", encoding="utf-8") as f:
        f.write("' ==========================================================================\n")
        f.write("' POSTFLOP KAN+FiLM QAT WEIGHTS (EXACT EV + GRPO + PSRO) FOR PICOCALC\n")
        f.write(f"' SCALE = {SCALE} | TOTAL PARAMETERS = {total_params} | MAX LINE LEN <= 190\n")
        f.write("' ==========================================================================\n\n")
        f.write("PostflopNNData:\n")
        for arr in group:
            _write_data_array(f, arr)
        f.write("\n")

    print(f"\n[OK] Файл '{filename}' успешно создан! Всего параметров: {total_params}")
def main():
    torch.manual_seed(42)
    np.random.seed(42)
    t_start = time.time()
    print("==========================================================================")
    print("  ОБУЧЕНИЕ ПОСТФЛОП-НЕЙРОСЕТИ V11 (EXACT EV + GRPO + PSRO + QAT INT8)    ")
    print("==========================================================================")

    generate_postflop_dataset_v11(16, 42)
    print("\n[1/4] Генерация 550 000 раскладов и обучение базового FP32-Учителя...")
    X, Y = generate_postflop_dataset_v11(550000, 88811)

    device = torch.device("cuda" if torch.cuda.is_available() else "cpu")
    perm = np.random.permutation(len(X))
    X, Y = X[perm], Y[perm]
    split = int(len(X) * 0.9)

    train_loader = DataLoader(TensorDataset(torch.from_numpy(X[:split]), torch.from_numpy(Y[:split])), batch_size=2048, shuffle=True)
    val_loader = DataLoader(TensorDataset(torch.from_numpy(X[split:]), torch.from_numpy(Y[split:])), batch_size=4096, shuffle=False)

    t1 = time.time()
    teacher = PostflopTeacher_FP32(26, 256, 128, 4).to(device)
    t_opt = torch.optim.AdamW(teacher.parameters(), lr=0.003, weight_decay=1e-4)
    t_sched = torch.optim.lr_scheduler.CosineAnnealingLR(t_opt, T_max=24, eta_min=1e-4)
    criterion = nn.SmoothL1Loss(beta=0.15)

    best_t_acc = 0.0
    best_t_state = None
    for ep in range(1, 25):
        teacher.train()
        for bx, by in train_loader:
            bx, by = bx.to(device), by.to(device)
            target_safe = torch.where(by > -50.0, by, torch.full_like(by, -3.5))
            t_opt.zero_grad()
            loss = criterion(teacher(bx), target_safe)
            loss.backward(); t_opt.step()
        t_sched.step()

        teacher.eval()
        corr = 0; tot = 0
        with torch.no_grad():
            for bx, by in val_loader:
                bx, by = bx.to(device), by.to(device)
                pred_m = torch.where(by > -50.0, teacher(bx), torch.full_like(by, -999.0))
                corr += (pred_m.argmax(dim=1) == by.argmax(dim=1)).sum().item()
                tot += len(bx)
        t_acc = (corr / tot) * 100.0
        if t_acc > best_t_acc:
            best_t_acc = t_acc
            best_t_state = {k: v.cpu().clone() for k, v in teacher.state_dict().items()}
        print_progress("FP32-Учитель", ep, 24, t1, f"Точность: {t_acc:.2f}%")

    teacher.load_state_dict(best_t_state)
    teacher.eval()

    def ask_t(vec):
        with torch.no_grad():
            return teacher(torch.from_numpy(np.array(vec, dtype=np.float32)).unsqueeze(0).to(device))[0].cpu().numpy()

    verify_postflop_model(ask_t, tag="Базовый Учитель")

    # Этап 2: Турнирный RL (GRPO + PSRO)
    teacher_rl = run_grpo_psro_postflop(teacher.cpu(), rl_epochs=65, groups_per_epoch=14, group_size=4, lr=8e-5)
    teacher_rl = teacher_rl.to(device).eval()
    for p in teacher_rl.parameters():
        p.requires_grad = False

    def ask_rl(vec):
        with torch.no_grad():
            return teacher_rl(torch.from_numpy(np.array(vec, dtype=np.float32)).unsqueeze(0).to(device))[0].cpu().numpy()

    verify_postflop_model(ask_rl, tag="RL-Учитель")

    # Этап 4: Дистилляция RL-Учителя в компактного QAT-Студента (48 -> 24 -> 4)
    print("\n[4/4] Дистилляция RL-Учителя в QAT-Студента для PicoCalc (48 -> 24 -> 4, int8)...")
    t2 = time.time()
    model = PostflopKANFiLMNet_QAT(kan_f=6, tact_f=17, ctx_f=14, h1_size=48, h2_size=24, out_actions=4).to(device)
    optimizer = torch.optim.AdamW(model.parameters(), lr=0.004, weight_decay=1e-4)
    scheduler = torch.optim.lr_scheduler.CosineAnnealingLR(optimizer, T_max=48, eta_min=1e-4)
    kl_loss_fn = nn.KLDivLoss(reduction='batchmean')
    T_distill = 2.0

    best_acc = 0.0
    best_state = None
    for ep in range(1, 49):
        model.train()
        for bx, by in train_loader:
            bx, by = bx.to(device), by.to(device)
            valid_mask = (by > -50.0).float()

            with torch.no_grad():
                t_logits = torch.where(by > -50.0, teacher_rl(bx), torch.full_like(by, -50.0))
                t_probs = torch.softmax(t_logits / T_distill, dim=1)
                t_best = t_logits.argmax(dim=1)

            target_student = torch.where(by > -50.0, by, torch.full_like(by, -3.5))
            optimizer.zero_grad()
            pred = model(bx)
            loss_q = criterion(pred, target_student)
            pred_masked = torch.where(by > -50.0, pred, torch.full_like(pred, -50.0))
            loss_ce = F.cross_entropy(pred_masked, t_best)
            loss_kd = kl_loss_fn(torch.log_softmax(pred_masked / T_distill, dim=1), t_probs) * (T_distill * T_distill)

            collapse_pen = torch.relu(0.22 - pred[:, 1:].std(dim=0).min()) * 0.45
            logit_reg = (pred_masked * valid_mask).pow(2).mean() * 0.03
            kan_reg = model.kan.smoothness_loss() * 0.15

            loss = 0.60 * loss_kd + 0.25 * loss_ce + 0.15 * loss_q + collapse_pen + logit_reg + kan_reg
            loss.backward(); optimizer.step()
        scheduler.step()

        model.eval()
        corr = 0; tot = 0
        with torch.no_grad():
            for bx, by in val_loader:
                bx, by = bx.to(device), by.to(device)
                pred_m = torch.where(by > -50.0, model(bx), torch.full_like(by, -999.0))
                t_m = torch.where(by > -50.0, teacher_rl(bx), torch.full_like(by, -999.0))
                corr += (pred_m.argmax(dim=1) == t_m.argmax(dim=1)).sum().item()
                tot += len(bx)
        acc = (corr / tot) * 100.0
        if acc > best_acc:
            best_acc = acc
            best_state = {k: v.cpu().clone() for k, v in model.state_dict().items()}
        print_progress("QAT-Студент", ep, 48, t2, f"Точность: {acc:.2f}%")

    model.load_state_dict(best_state)
    model.cpu().eval()

    knots_i = np.clip(np.round(model.kan.knots.detach().numpy() * SCALE), 0, SCALE).astype(np.int32)
    wt1 = np.round(model.fc_tact1.fc.weight.detach().numpy().T * SCALE).astype(np.int32)
    bt1 = np.round(model.fc_tact1.fc.bias.detach().numpy() * (SCALE * SCALE)).astype(np.int32)
    wf = np.round(model.film.fc_gamma.fc.weight.detach().numpy().T * SCALE).astype(np.int32)
    bf = np.round(model.film.fc_gamma.fc.bias.detach().numpy() * (SCALE * SCALE)).astype(np.int32)
    wt2 = np.round(model.fc_tact2.fc.weight.detach().numpy().T * SCALE).astype(np.int32)
    bt2 = np.round(model.fc_tact2.fc.bias.detach().numpy() * (SCALE * SCALE)).astype(np.int32)
    wo = np.round(model.fc_out.fc.weight.detach().numpy().T * SCALE).astype(np.int32)
    bo = np.round(model.fc_out.fc.bias.detach().numpy() * (SCALE * SCALE)).astype(np.int32)

    def ask_int8_pico(vec):
        return eval_postflop_pico_int(np.array(vec, dtype=np.float32), knots_i, wt1, bt1, wf, bf, wt2, bt2, wo, bo)

    verify_postflop_model(ask_int8_pico, tag="QAT-INT8 PicoCalc")

    val_preds = np.array([ask_int8_pico(row) for row in X[split:split+3000]])
    chosen = np.argmax(val_preds, axis=1)
    dist = [np.mean(chosen == i) * 100.0 for i in range(4)]
    print(f"      Баланс действий (INT8): Fold={dist[0]:.1f}%, Check/Call={dist[1]:.1f}%, BetSmall={dist[2]:.1f}%, BetBig={dist[3]:.1f}%")

    export_postflop_to_basic(knots_i, wt1, bt1, wf, bf, wt2, bt2, wo, bo, filename="postflop_nn_weights.bas")
    print(f"\nГотово! Полный цикл обучения V11 (Exact EV + GRPO + PSRO + QAT) завершен за {(time.time() - t_start) / 60.0:.1f} мин.")

if __name__ == "__main__":
    main()