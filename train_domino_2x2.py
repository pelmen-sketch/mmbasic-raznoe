import os
import time
import math
import numpy as np
from numba import njit, prange
import torch
import torch.nn as nn
from torch.utils.data import TensorDataset, DataLoader

# ==============================================================================
# ЧАСТЬ 1/4: ГЕОМЕТРИЯ ДОМИНО 2x2 (28 КОСТЯШЕК НА BITBOARDS, NUMBA @njit)
# ==============================================================================

DOM_A = np.zeros(28, dtype=np.int32)
DOM_B = np.zeros(28, dtype=np.int32)
DOM_PIPS = np.zeros(28, dtype=np.int32)
DOM_IS_DOUBLE = np.zeros(28, dtype=np.int32)
SUIT_MASK = np.zeros(7, dtype=np.int32)
PAIR_TO_ID = np.full((7, 7), -1, dtype=np.int32)

def _init_domino():
    idx = 0
    for a in range(7):
        for b in range(a, 7):
            DOM_A[idx] = a
            DOM_B[idx] = b
            DOM_PIPS[idx] = a + b
            DOM_IS_DOUBLE[idx] = 1 if a == b else 0
            SUIT_MASK[a] |= (1 << idx)
            SUIT_MASK[b] |= (1 << idx)
            PAIR_TO_ID[a, b] = idx
            PAIR_TO_ID[b, a] = idx
            idx += 1

_init_domino()

ID_00 = int(PAIR_TO_ID[0, 0])
ID_11 = int(PAIR_TO_ID[1, 1])
ID_66 = int(PAIR_TO_ID[6, 6])

@njit(inline='always')
def popcnt28(x):
    c = 0
    v = x & 0x0FFFFFFF
    while v != 0:
        v &= v - 1
        c += 1
    return c
@njit(inline='always')
def calc_hand_score_2x2(mask):
    if mask == 0:
        return 0
    if mask == (1 << ID_00):
        return 25
    if mask == (1 << ID_66):
        return 50
    total = 0
    for i in range(28):
        if (mask & (1 << i)) != 0:
            total += DOM_PIPS[i]
    return total

@njit
def gen_moves_domino(hand, end_l, end_r, out_id, out_side):
    cnt = 0
    if end_l == -1:
        for i in range(28):
            if (hand & (1 << i)) != 0:
                out_id[cnt] = i
                out_side[cnt] = 2
                cnt += 1
        return cnt

    playable = hand & (SUIT_MASK[end_l] | SUIT_MASK[end_r])
    if playable == 0:
        return 0

    for i in range(28):
        if (playable & (1 << i)) != 0:
            a = DOM_A[i]
            b = DOM_B[i]
            can_l = (a == end_l) or (b == end_l)
            can_r = (a == end_r) or (b == end_r)
            if can_l:
                out_id[cnt] = i
                out_side[cnt] = 0
                cnt += 1
            if can_r and (end_l != end_r):
                out_id[cnt] = i
                out_side[cnt] = 1
                cnt += 1
    return cnt

@njit(inline='always')
def apply_move_domino(hand, end_l, end_r, dom_id, move_side):
    new_hand = hand & ~(1 << dom_id)
    a = DOM_A[dom_id]
    b = DOM_B[dom_id]
    if move_side == 2:
        return new_hand, a, b
    elif move_side == 0:
        new_l = b if a == end_l else a
        return new_hand, new_l, end_r
    else:
        new_r = b if a == end_r else a
        return new_hand, end_l, new_r
# ==============================================================================
# ЧАСТЬ 2/4: КОМАНДНЫЙ УЧИТЕЛЬ И ALPHA-БЕТА ПОИСК (КАЛИБРОВАННЫЙ МАСШТАБ)
# ==============================================================================

@njit
def eval_teacher_2x2(p_turn, h0, h1, h2, h3, end_l, end_r, m0, m1, m2, m3):
    c0 = popcnt28(h0); c1 = popcnt28(h1); c2 = popcnt28(h2); c3 = popcnt28(h3)
    s0 = calc_hand_score_2x2(h0)
    s1 = calc_hand_score_2x2(h1)
    s2 = calc_hand_score_2x2(h2)
    s3 = calc_hand_score_2x2(h3)

    team_a_pips = s0 + s2
    team_b_pips = s1 + s3

    if c0 == 0 or c2 == 0:
        gain = max(10, team_b_pips)
        val_a = 220 + gain * 3
        return val_a if (p_turn == 0 or p_turn == 2) else -val_a
    if c1 == 0 or c3 == 0:
        gain = max(10, team_a_pips)
        val_b = 220 + gain * 3
        return -val_b if (p_turn == 0 or p_turn == 2) else val_b

    scr_a = (team_b_pips - team_a_pips) * 4 + ((c1 + c3) - (c0 + c2)) * 14

    min_a = min(c0, c2)
    min_b = min(c1, c3)
    if min_a == 1: scr_a += 35
    elif min_a == 2: scr_a += 12
    if min_b == 1: scr_a -= 35
    elif min_b == 2: scr_a -= 12

    for i in range(28):
        bit = 1 << i
        if DOM_IS_DOUBLE[i] == 1:
            pen = 8 + DOM_PIPS[i]
            if (h0 & bit) != 0: scr_a -= pen
            if (h2 & bit) != 0: scr_a -= pen
            if (h1 & bit) != 0: scr_a += pen
            if (h3 & bit) != 0: scr_a += pen

    if end_l != -1:
        ends_mask = SUIT_MASK[end_l] | SUIT_MASK[end_r]
        mob_a = popcnt28(h0 & ends_mask) + popcnt28(h2 & ends_mask)
        mob_b = popcnt28(h1 & ends_mask) + popcnt28(h3 & ends_mask)
        scr_a += (mob_a - mob_b) * 8

        bit_l = 1 << end_l
        bit_r = 1 << end_r

        if (m1 & bit_l) != 0: scr_a += 20
        if (m1 & bit_r) != 0: scr_a += 20
        if (m3 & bit_l) != 0: scr_a += 20
        if (m3 & bit_r) != 0: scr_a += 20

        if (m0 & bit_l) != 0: scr_a -= 20
        if (m0 & bit_r) != 0: scr_a -= 20
        if (m2 & bit_l) != 0: scr_a -= 20
        if (m2 & bit_r) != 0: scr_a -= 20

    return scr_a if (p_turn == 0 or p_turn == 2) else -scr_a

@njit
def alpha_beta_2x2(p_turn, depth, alpha, beta, h0, h1, h2, h3, end_l, end_r, m0, m1, m2, m3, passes):
    if passes >= 4:
        sa = calc_hand_score_2x2(h0) + calc_hand_score_2x2(h2)
        sb = calc_hand_score_2x2(h1) + calc_hand_score_2x2(h3)
        tot_fish = sa + sb
        if sa < sb:
            res_a = 190 + tot_fish * 2
        elif sb < sa:
            res_a = -(190 + tot_fish * 2)
        else:
            res_a = 0
        return res_a if (p_turn == 0 or p_turn == 2) else -res_a

    if depth <= 0 or h0 == 0 or h1 == 0 or h2 == 0 or h3 == 0:
        return eval_teacher_2x2(p_turn, h0, h1, h2, h3, end_l, end_r, m0, m1, m2, m3)

    if p_turn == 0: cur_h = h0
    elif p_turn == 1: cur_h = h1
    elif p_turn == 2: cur_h = h2
    else: cur_h = h3

    m_id = np.empty(16, dtype=np.int32)
    m_side = np.empty(16, dtype=np.int32)
    cnt = gen_moves_domino(cur_h, end_l, end_r, m_id, m_side)
    nxt_p = (p_turn + 1) & 3

    if cnt == 0:
        nm0, nm1, nm2, nm3 = m0, m1, m2, m3
        if end_l != -1:
            mb = (1 << end_l) | (1 << end_r)
            if p_turn == 0: nm0 |= mb
            elif p_turn == 1: nm1 |= mb
            elif p_turn == 2: nm2 |= mb
            else: nm3 |= mb
        return -alpha_beta_2x2(nxt_p, depth - 1, -beta, -alpha, h0, h1, h2, h3, end_l, end_r, nm0, nm1, nm2, nm3, passes + 1)

    scores = np.zeros(cnt, dtype=np.int32)
    for i in range(cnt):
        did = m_id[i]
        scores[i] = DOM_PIPS[did] + DOM_IS_DOUBLE[did] * 10

    best_val = -99999
    for step in range(cnt):
        best_i = step
        for j in range(step + 1, cnt):
            if scores[j] > scores[best_i]:
                best_i = j
        if best_i != step:
            scores[step], scores[best_i] = scores[best_i], scores[step]
            m_id[step], m_id[best_i] = m_id[best_i], m_id[step]
            m_side[step], m_side[best_i] = m_side[best_i], m_side[step]

        nh, nl, nr = apply_move_domino(cur_h, end_l, end_r, m_id[step], m_side[step])
        nh0 = nh if p_turn == 0 else h0
        nh1 = nh if p_turn == 1 else h1
        nh2 = nh if p_turn == 2 else h2
        nh3 = nh if p_turn == 3 else h3

        val = -alpha_beta_2x2(nxt_p, depth - 1, -beta, -alpha, nh0, nh1, nh2, nh3, nl, nr, m0, m1, m2, m3, 0)
        if val > best_val:
            best_val = val
        if best_val > alpha:
            alpha = best_val
        if alpha >= beta:
            break

    return best_val
# ==============================================================================
# ЧАСТЬ 3А: КОДИРОВАНИЕ 87 ПРИЗНАКОВ И УМНЫЙ PIMC-УЧИТЕЛЬ (СКАЛЯРНЫЙ JIT)
# ==============================================================================

@njit
def encode_canonical_87(my_hand, played_mask, end_l, end_r, miss_partner, miss_next, miss_prev,
                        cnt_partner, cnt_next, cnt_prev, out_vec):
    for i in range(87):
        out_vec[i] = 0.0
    for i in range(28):
        bit = 1 << i
        if (my_hand & bit) != 0:
            out_vec[i] = 1.0
        if (played_mask & bit) != 0:
            out_vec[28 + i] = 1.0
    if end_l != -1:
        out_vec[56 + end_l] = 1.0
        out_vec[56 + end_r] = 1.0
    for s in range(7):
        bit = 1 << s
        if (miss_partner & bit) != 0: out_vec[63 + s] = 1.0
        if (miss_next & bit) != 0:    out_vec[70 + s] = 1.0
        if (miss_prev & bit) != 0:    out_vec[77 + s] = 1.0
    out_vec[84] = cnt_partner / 7.0
    out_vec[85] = cnt_next / 7.0
    out_vec[86] = cnt_prev / 7.0

@njit
def _deal_constrained(unk, unk_cnt, m_a, c_a, m_b, c_b, m_c, c_c):
    used = 0
    cand = np.empty(21, dtype=np.int32)

    ha = 0
    for k1 in range(c_a):
        cc = 0
        for i in range(unk_cnt):
            if (used & (1 << i)) == 0:
                did = unk[i]
                if (m_a & ((1 << DOM_A[did]) | (1 << DOM_B[did]))) == 0:
                    cand[cc] = i
                    cc += 1
        if cc == 0:
            return False, 0, 0, 0
        pick = cand[np.random.randint(0, cc)]
        used |= (1 << pick)
        ha |= (1 << unk[pick])

    hb = 0
    for k2 in range(c_b):
        cc = 0
        for i in range(unk_cnt):
            if (used & (1 << i)) == 0:
                did = unk[i]
                if (m_b & ((1 << DOM_A[did]) | (1 << DOM_B[did]))) == 0:
                    cand[cc] = i
                    cc += 1
        if cc == 0:
            return False, 0, 0, 0
        pick = cand[np.random.randint(0, cc)]
        used |= (1 << pick)
        hb |= (1 << unk[pick])

    hc = 0
    for k3 in range(c_c):
        cc = 0
        for i in range(unk_cnt):
            if (used & (1 << i)) == 0:
                did = unk[i]
                if (m_c & ((1 << DOM_A[did]) | (1 << DOM_B[did]))) == 0:
                    cand[cc] = i
                    cc += 1
        if cc == 0:
            return False, 0, 0, 0
        pick = cand[np.random.randint(0, cc)]
        used |= (1 << pick)
        hc |= (1 << unk[pick])

    return True, ha, hb, hc

@njit
def eval_pimc_teacher(p_turn, my_hand, played_mask, end_l, end_r, miss, cnts, n_worlds, depth):
    unknown_mask = (~(my_hand | played_mask)) & 0x0FFFFFFF
    unk = np.empty(21, dtype=np.int32)
    unk_cnt = 0
    for i in range(28):
        if (unknown_mask & (1 << i)) != 0:
            unk[unk_cnt] = i
            unk_cnt += 1

    id0 = (p_turn + 1) & 3
    id1 = (p_turn + 2) & 3
    id2 = (p_turn + 3) & 3

    c0 = cnts[id0]
    c1 = cnts[id1]
    c2 = cnts[id2]

    m0 = miss[id0]
    m1 = miss[id1]
    m2 = miss[id2]

    r0 = popcnt28(m0)
    r1 = popcnt28(m1)
    r2 = popcnt28(m2)

    if r1 > r0:
        id0, id1 = id1, id0; c0, c1 = c1, c0; m0, m1 = m1, m0; r0, r1 = r1, r0
    if r2 > r0:
        id0, id2 = id2, id0; c0, c2 = c2, c0; m0, m2 = m2, m0; r0, r2 = r2, r0
    if r2 > r1:
        id1, id2 = id2, id1; c1, c2 = c2, c1; m1, m2 = m2, m1; r1, r2 = r2, r1

    total_val = 0.0
    valid_worlds = 0
    

    for w in range(n_worlds * 4):
        if valid_worlds >= n_worlds:
            break
        ok, ha, hb, hc = _deal_constrained(unk, unk_cnt, m0, c0, m1, c1, m2, c2)
        if not ok:
            continue

        h0 = my_hand; h1 = my_hand; h2 = my_hand; h3 = my_hand
        if id0 == 0: h0 = ha
        elif id0 == 1: h1 = ha
        elif id0 == 2: h2 = ha
        else: h3 = ha

        if id1 == 0: h0 = hb
        elif id1 == 1: h1 = hb
        elif id1 == 2: h2 = hb
        else: h3 = hb

        if id2 == 0: h0 = hc
        elif id2 == 1: h1 = hc
        elif id2 == 2: h2 = hc
        else: h3 = hc

        v = alpha_beta_2x2(p_turn, depth, -99999, 99999,
                           h0, h1, h2, h3,
                           end_l, end_r, miss[0], miss[1], miss[2], miss[3], 0)

        if v > 380:
            v = 380
        elif v < -380:
            v = -380
        total_val += float(v)
        valid_worlds += 1

    if valid_worlds == 0:
        return 0.0
    return total_val / float(valid_worlds)
# ==============================================================================
# ЧАСТЬ 3Б: ГЕНЕРАТОР ОБУЧАЮЩЕЙ ВЫБОРКИ (NUMBA @njit parallel=True)
# ==============================================================================

@njit(parallel=True)
def generate_batch_2x2(batch_games, teacher_depth, seed_offset):
    max_per_game = 24
    X_buf = np.zeros((batch_games, max_per_game, 87), dtype=np.float32)
    Y_buf = np.zeros((batch_games, max_per_game), dtype=np.float32)
    counts = np.zeros(batch_games, dtype=np.int32)

    for g in prange(batch_games):
        np.random.seed(seed_offset + g * 2027)
        deck = np.arange(28, dtype=np.int32)
        for i in range(28):
            j = i + np.random.randint(0, 28 - i)
            deck[i], deck[j] = deck[j], deck[i]

        hands = np.zeros(4, dtype=np.int32)
        for p in range(4):
            for k in range(7):
                hands[p] |= (1 << deck[p * 7 + k])

        p_turn = g & 3
        for p in range(4):
            if (hands[p] & (1 << ID_11)) != 0:
                p_turn = p
                break

        miss = np.zeros(4, dtype=np.int32)
        played_mask = 0
        end_l = -1
        end_r = -1
        passes = 0
        local_cnt = 0

        m_id = np.empty(16, dtype=np.int32)
        m_side = np.empty(16, dtype=np.int32)
        cnts = np.empty(4, dtype=np.int32)

        for ply in range(40):
            if hands[0] == 0 or hands[1] == 0 or hands[2] == 0 or hands[3] == 0 or passes >= 4:
                break

            cur_h = hands[p_turn]
            cnt = gen_moves_domino(cur_h, end_l, end_r, m_id, m_side)

            if cnt == 0:
                if end_l != -1:
                    miss[p_turn] |= ((1 << end_l) | (1 << end_r))
                passes += 1
                p_turn = (p_turn + 1) & 3
                continue

            passes = 0

            if ply > 0 and local_cnt < max_per_game:
                for p in range(4):
                    cnts[p] = popcnt28(hands[p])

                val_clean = eval_pimc_teacher(p_turn, hands[p_turn], played_mask, end_l, end_r, miss, cnts, 10, teacher_depth)

                p_next = (p_turn + 1) & 3
                p_part = (p_turn + 2) & 3
                p_prev = (p_turn + 3) & 3

                encode_canonical_87(
                    hands[p_turn], played_mask, end_l, end_r,
                    miss[p_part], miss[p_next], miss[p_prev],
                    cnts[p_part], cnts[p_next], cnts[p_prev],
                    X_buf[g, local_cnt]
                )
                Y_buf[g, local_cnt] = np.float32(val_clean)
                local_cnt += 1

            best_idx = 0
            best_sc = -999999
            nxt_p = (p_turn + 1) & 3

            for i in range(cnt):
                nh, nl, nr = apply_move_domino(cur_h, end_l, end_r, m_id[i], m_side[i])
                h0 = nh if p_turn == 0 else hands[0]
                h1 = nh if p_turn == 1 else hands[1]
                h2 = nh if p_turn == 2 else hands[2]
                h3 = nh if p_turn == 3 else hands[3]

                sc = -alpha_beta_2x2(nxt_p, 4, -99999, 99999, h0, h1, h2, h3, nl, nr, miss[0], miss[1], miss[2], miss[3], 0)
                if ply < 4:
                    sc += np.random.randint(-20, 21)
                else:
                    sc += np.random.randint(-5, 6)
                if sc > best_sc:
                    best_sc = sc
                    best_idx = i

            chosen_dom = m_id[best_idx]
            nh, end_l, end_r = apply_move_domino(cur_h, end_l, end_r, chosen_dom, m_side[best_idx])
            hands[p_turn] = nh
            played_mask |= (1 << chosen_dom)

            p_turn = nxt_p

        counts[g] = local_cnt

    total_samples = np.sum(counts)
    X_out = np.empty((total_samples, 87), dtype=np.float32)
    Y_out = np.empty(total_samples, dtype=np.float32)
    pos = 0
    for g in range(batch_games):
        c = counts[g]
        for j in range(c):
            X_out[pos] = X_buf[g, j]
            Y_out[pos] = Y_buf[g, j]
            pos += 1

    return X_out, Y_out

def build_dataset_2x2(total_games=15000, teacher_depth=6):
    print("[1/3] Компиляция Numba JIT (Домино 2x2 PIMC)...")
    t0 = time.time()
    generate_batch_2x2(4, 2, 42)
    print(f"      JIT готов за {time.time() - t0:.2f} сек.")

    print(f"[2/3] Генерация {total_games} партий с PIMC-учителем (глубина = {teacher_depth})...")
    batch_size = 500
    num_batches = math.ceil(total_games / batch_size)
    X_list, Y_list = [], []
    t_start = time.time()

    for b in range(num_batches):
        cur_g = min(batch_size, total_games - b * batch_size)
        xb, yb = generate_batch_2x2(cur_g, teacher_depth, 30000 + b * 1013)
        X_list.append(xb)
        Y_list.append(yb)
        done = min(total_games, (b + 1) * batch_size)
        pct = (done / total_games) * 100.0
        total_pos = sum(len(x) for x in X_list)
        print(f"\r      Прогресс: {pct:6.2f}% ({done}/{total_games} партий | {total_pos} позиций | {time.time() - t_start:.1f}с)", end="", flush=True)

    print()
    X_all = np.vstack(X_list)
    Y_all = np.concatenate(Y_list)
    print(f"      Собрано {len(X_all)} чистых позиций за {time.time() - t_start:.1f} сек.")
    return X_all, Y_all
# ==============================================================================
# ЧАСТЬ 4/4: QUANTIZED NNUE (87 -> 24 -> 1) И НАГЛЯДНАЯ ПРОВЕРКА ОБУЧЕНИЯ
# ==============================================================================

QA = 32.0
QB = 64.0
SCALE = 256.0
EXPORT_BOOST = 128.0

class Domino2x2NNUE(nn.Module):
    def __init__(self, in_features=87, hidden_size=24):
        super().__init__()
        self.fc1 = nn.Linear(in_features, hidden_size)
        self.fc2 = nn.Linear(hidden_size, 1)

        nn.init.normal_(self.fc1.weight, mean=0.0, std=0.06)
        nn.init.constant_(self.fc1.bias, 0.25)
        nn.init.normal_(self.fc2.weight, mean=0.0, std=0.12)
        nn.init.zeros_(self.fc2.bias)

    def forward(self, x):
        w1_q = torch.clamp(torch.round(self.fc1.weight * QA), -127, 127) / QA
        b1_q = torch.clamp(torch.round(self.fc1.bias * QA), -32767, 32767) / QA
        w1 = self.fc1.weight + (w1_q - self.fc1.weight).detach()
        b1 = self.fc1.bias + (b1_q - self.fc1.bias).detach()

        h = torch.nn.functional.linear(x, w1, b1)
        h = torch.clamp(h, 0.0, 127.0 / QA)

        w2_q = torch.clamp(torch.round(self.fc2.weight * QB), -127, 127) / QB
        b2_q = torch.clamp(torch.round(self.fc2.bias * QA * QB), -2147483647, 2147483647) / (QA * QB)
        w2 = self.fc2.weight + (w2_q - self.fc2.weight).detach()
        b2 = self.fc2.bias + (b2_q - self.fc2.bias).detach()

        out = torch.nn.functional.linear(h, w2, b2) * SCALE
        return out.squeeze(-1)

def _eval_pico_2x2(x_vec, w1_int, b1_int, w2_int, b2_int):
    acc = b1_int.copy()
    for feat in range(84):
        if x_vec[feat] > 0.5:
            acc += w1_int[feat]
    for feat in range(84, 87):
        acc += np.round(w1_int[feat] * x_vec[feat]).astype(np.int32)
    act = np.clip(acc, 0, 127)
    return (int(np.dot(act, w2_int)) + b2_int) >> 12

def train_and_export_2x2(X, Y, epochs=40, batch_size=2048, lr=0.008, out_file="domino_2x2_nnue.bas"):
    print(f"[3/3] Обучение Quantized NNUE (87 -> 24 -> 1) на {len(X)} позициях...")
    print(f"      Статистика датасета Y: min={Y.min():.1f}, mean={Y.mean():.1f}, std={Y.std():.1f}, max={Y.max():.1f}")
    device = torch.device("cuda" if torch.cuda.is_available() else "cpu")

    perm = np.random.permutation(len(X))
    X, Y = X[perm], Y[perm]
    split = int(len(X) * 0.9)

    train_loader = DataLoader(TensorDataset(torch.from_numpy(X[:split]), torch.from_numpy(Y[:split])), batch_size=batch_size, shuffle=True)
    val_loader = DataLoader(TensorDataset(torch.from_numpy(X[split:]), torch.from_numpy(Y[split:])), batch_size=batch_size * 2, shuffle=False)

    model = Domino2x2NNUE(87, 24).to(device)
    optimizer = torch.optim.AdamW(model.parameters(), lr=lr, weight_decay=1e-4)
    scheduler = torch.optim.lr_scheduler.OneCycleLR(optimizer, max_lr=lr, epochs=epochs, steps_per_epoch=len(train_loader))
    criterion = nn.SmoothL1Loss(beta=80.0)

    t_start = time.time()
    best_mae = 999999.0
    best_state = None

    for epoch in range(1, epochs + 1):
        model.train()
        train_loss = 0.0
        for bx, by in train_loader:
            bx, by = bx.to(device), by.to(device)
            optimizer.zero_grad()
            loss = criterion(model(bx), by)
            loss.backward()
            optimizer.step()
            scheduler.step()
            train_loss += loss.item() * len(bx)
        train_loss /= split

        model.eval()
        val_mae = 0.0
        with torch.no_grad():
            for bx, by in val_loader:
                bx, by = bx.to(device), by.to(device)
                val_mae += torch.abs(model(bx) - by).sum().item()
        val_mae /= (len(X) - split)

        if val_mae < best_mae:
            best_mae = val_mae
            best_state = {k: v.cpu().clone() for k, v in model.state_dict().items()}

        print(f"\r      Эпоха {epoch:2d}/{epochs} | Loss: {train_loss:6.1f} | Val MAE: {val_mae:5.1f} | {time.time() - t_start:.1f}с", end="", flush=True)

    print(f"\n      Лучшая ошибка на валидации (MAE): {best_mae:.1f}")
    model.load_state_dict(best_state)
    model.cpu().eval()

    w1_int = np.clip(np.round(model.fc1.weight.detach().numpy().T * QA), -127, 127).astype(np.int32)
    b1_int = np.clip(np.round(model.fc1.bias.detach().numpy() * QA), -32767, 32767).astype(np.int32)
    w2_int = np.clip(np.round(model.fc2.weight.detach().numpy().flatten() * QB * SCALE), -32767, 32767).astype(np.int32)
    b2_int = int(np.round(model.fc2.bias.detach().numpy()[0] * QA * QB * SCALE))


    print("\n      === КОНТРОЛЬНЫЙ ТЕСТ ПОНИМАНИЯ ДОМИНО 2x2 (СДВИГ >> 12) ===")
    v = np.zeros(87, dtype=np.float32)
    played_mid = 0x001FFFF

    encode_canonical_87((1 << PAIR_TO_ID[0, 1]), played_mid, 6, 5, 0, (1 << 6), (1 << 5), 2, 4, 4, v)
    s1 = _eval_pico_2x2(v, w1_int, b1_int, w2_int, b2_int)
    print(f"      1. Почти вышел + блок обоих врагов:         {s1:+d}")

    encode_canonical_87((1 << PAIR_TO_ID[0, 1]), played_mid, 6, 5, (1 << 6) | (1 << 5), 0, 0, 2, 4, 4, v)
    s2 = _eval_pico_2x2(v, w1_int, b1_int, w2_int, b2_int)
    print(f"      2. Почти вышел, но запер напарника:         {s2:+d}  (разница: {s1 - s2:+d})")

    encode_canonical_87((1 << ID_66), played_mid, 0, 1, 0, 0, 0, 3, 2, 2, v)
    s3 = _eval_pico_2x2(v, w1_int, b1_int, w2_int, b2_int)
    print(f"      3. Одиночный 6-6 без хода (штраф 50):       {s3:+d}")

    encode_canonical_87((1 << ID_00), played_mid, 5, 6, 0, 0, 0, 3, 2, 2, v)
    s4 = _eval_pico_2x2(v, w1_int, b1_int, w2_int, b2_int)
    print(f"      4. Одиночный 0-0 без хода (штраф 25):       {s4:+d}")

    start_h = (1 << PAIR_TO_ID[0, 2]) | (1 << PAIR_TO_ID[1, 3]) | (1 << PAIR_TO_ID[2, 4]) | (1 << PAIR_TO_ID[3, 5]) | (1 << PAIR_TO_ID[4, 6]) | (1 << PAIR_TO_ID[1, 5]) | (1 << PAIR_TO_ID[0, 3])
    encode_canonical_87(start_h, 0, 1, 1, 0, 0, 0, 7, 7, 7, v)
    s5 = _eval_pico_2x2(v, w1_int, b1_int, w2_int, b2_int)
    print(f"      5. Начало партии (равная средняя рука):     {s5:+d}")

    with open(out_file, "w", encoding="utf-8") as f:
        f.write("DominoNNUEData:\n")
        for feat in range(87):
            f.write("DATA " + ", ".join(str(x) for x in w1_int[feat]) + "\n")
        f.write("DATA " + ", ".join(str(x) for x in b1_int) + "\n")
        f.write("DATA " + ", ".join(str(x) for x in w2_int) + "\n")
        f.write(f"DATA {b2_int}\n")

    print(f"\n      Веса сохранены в '{out_file}' (90 строк DATA, {os.path.getsize(out_file)} байт).")

if __name__ == "__main__":
    X_data, Y_data = build_dataset_2x2(total_games=20000, teacher_depth=6)
    train_and_export_2x2(X_data, Y_data, epochs=40, batch_size=2048, lr=0.008, out_file="domino_2x2_nnue.bas")
