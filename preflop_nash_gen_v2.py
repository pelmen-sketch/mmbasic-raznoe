import time
import numpy as np
from numba import njit, prange

SCALE = 128

# ==============================================================================
# 1. БАЗОВЫЕ КОНСТАНТЫ, LUT СТРИТОВ И 7-КАРТОЧНЫЙ ОЦЕНЩИК (NUMBA)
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

# 169 канонических стартовых рук (индекс 0..168: 0=AA, 1=AKs, ..., 13=AKo, ..., 168=22)
HAND_WEIGHTS_169 = np.zeros(169, dtype=np.float32)
CANONICAL_PAIR_52 = np.zeros((169, 2), dtype=np.int32)
HAND_NAMES_169 = []

RANK_CHARS = "AKQJT98765432"

for _r1 in range(13):
    for _r2 in range(13):
        _idx = _r1 * 13 + _r2
        _c1 = 12 - _r1
        _c2 = 12 - _r2
        if _r1 == _r2:
            HAND_WEIGHTS_169[_idx] = 6.0
            CANONICAL_PAIR_52[_idx, 0] = _c1
            CANONICAL_PAIR_52[_idx, 1] = _c2 + 13
            HAND_NAMES_169.append(f"{RANK_CHARS[_r1]}{RANK_CHARS[_r2]}")
        elif _r1 < _r2:  # suited
            HAND_WEIGHTS_169[_idx] = 4.0
            CANONICAL_PAIR_52[_idx, 0] = _c1
            CANONICAL_PAIR_52[_idx, 1] = _c2
            HAND_NAMES_169.append(f"{RANK_CHARS[_r1]}{RANK_CHARS[_r2]}s")
        else:            # offsuit
            HAND_WEIGHTS_169[_idx] = 12.0
            CANONICAL_PAIR_52[_idx, 0] = _c1
            CANONICAL_PAIR_52[_idx, 1] = _c2 + 13
            HAND_NAMES_169.append(f"{RANK_CHARS[_r2]}{RANK_CHARS[_r1]}o")


@njit(inline='always')
def eval_fast7_numba(c0, c1, b0, b1, b2, b3, b4):
    """Сверхбыстрый 7-карточный оценщик комбинаций (идентичен EvalFast7 в MMBasic)."""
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
# ==============================================================================
# 2. ТОЧНАЯ СИМУЛЯЦИЯ МАТРИЦЫ ЭКВИТИ 169 x 169 (МОНТЕ-КАРЛО С УЧЕТОМ МАСТЕЙ)
# ==============================================================================

@njit(parallel=True)
def build_exact_equity_matrix_169(sims_per_pair=3000):
    """
    Вычисляет реальное префлоп-эквити каждой из 169 рук против каждой из 169 рук
    методом Монте-Карло с учетом пересечения мастей (блокеров).
    """
    eq_mat = np.zeros((169, 169), dtype=np.float32)

    for i in prange(169):
        np.random.seed(42001 + i * 997)
        c1, c2 = CANONICAL_PAIR_52[i, 0], CANONICAL_PAIR_52[i, 1]

        for j in range(169):
            if i == j:
                eq_mat[i, j] = 0.50
                continue
            if j < i:
                continue

            r_op1 = 12 - (j // 13)
            r_op2 = 12 - (j % 13)
            is_pair_op = (j // 13) == (j % 13)
            is_suited_op = (j // 13) < (j % 13)

            # Собираем все валидные конкретные пары карт оппонента (не пересекающиеся с c1, c2)
            op_c1_list = np.empty(16, dtype=np.int32)
            op_c2_list = np.empty(16, dtype=np.int32)
            valid_ops = 0

            for s1 in range(4):
                card_a = s1 * 13 + r_op1
                if card_a == c1 or card_a == c2:
                    continue
                for s2 in range(4):
                    if is_pair_op and s2 <= s1:
                        continue
                    if is_suited_op and s1 != s2:
                        continue
                    if (not is_pair_op) and (not is_suited_op) and s1 == s2:
                        continue
                    card_b = s2 * 13 + r_op2
                    if card_b == c1 or card_b == c2:
                        continue
                    op_c1_list[valid_ops] = card_a
                    op_c2_list[valid_ops] = card_b
                    valid_ops += 1

            wins = 0.0
            for sim in range(sims_per_pair):
                op_idx = sim % valid_ops
                o1 = op_c1_list[op_idx]
                o2 = op_c2_list[op_idx]

                # Генерируем 5 неповторяющихся карт борда
                b = np.empty(5, dtype=np.int32)
                cnt = 0
                while cnt < 5:
                    cand = np.random.randint(0, 52)
                    if cand == c1 or cand == c2 or cand == o1 or cand == o2:
                        continue
                    dup = False
                    for k in range(cnt):
                        if b[k] == cand:
                            dup = True
                            break
                    if not dup:
                        b[cnt] = cand
                        cnt += 1

                sc_i = eval_fast7_numba(c1, c2, b[0], b[1], b[2], b[3], b[4])
                sc_j = eval_fast7_numba(o1, o2, b[0], b[1], b[2], b[3], b[4])
                if sc_i > sc_j:
                    wins += 1.0
                elif sc_i == sc_j:
                    wins += 0.5

            eq_val = wins / float(sims_per_pair)
            eq_mat[i, j] = eq_val
            eq_mat[j, i] = 1.0 - eq_val

    return eq_mat


# ==============================================================================
# 3. РЕШАТЕЛЬ РАВНОВЕСИЯ НЭША (FICTITIOUS PLAY) ДЛЯ СТЕКОВ 1..14 ББ
# ==============================================================================

@njit
def solve_nash_push_fold(eq_mat, max_bb=14, iters=600):
    """
    Вычисляет оптимальные частоты Push (на SB/BTN) и Call (на BB) по равновесию Нэша
    для эффективных стеков от 1 до max_bb больших блайндов.
    """
    push_table = np.zeros((max_bb + 1, 169), dtype=np.float32)
    call_table = np.zeros((max_bb + 1, 169), dtype=np.float32)

    for bb in range(1, max_bb + 1):
        s = float(bb)
        push_freq = np.full(169, 0.5, dtype=np.float32)
        call_freq = np.full(169, 0.3, dtype=np.float32)

        for it in range(iters):
            lr = 1.0 / (1.0 + it * 0.05)

            # 1. Стратегия BB (Call против диапазона Push)
            tot_push_w = 0.0
            for i in range(169):
                tot_push_w += push_freq[i] * HAND_WEIGHTS_169[i]
            tot_push_w = max(1e-4, tot_push_w)

            for j in range(169):
                win_vs_range = 0.0
                for i in range(169):
                    w = push_freq[i] * HAND_WEIGHTS_169[i]
                    if w > 0.0:
                        win_vs_range += w * eq_mat[j, i]
                win_vs_range /= tot_push_w

                # EV_fold(BB) = -1.0 BB; EV_call(BB) = 2*s * win - s
                ev_call = (2.0 * s) * win_vs_range - s
                target_c = 1.0 if ev_call > -1.0 else 0.0
                call_freq[j] = call_freq[j] * (1.0 - lr) + target_c * lr

            # 2. Стратегия SB/BTN (Push против диапазона Call)
            tot_all_w = 1326.0
            tot_call_w = 0.0
            for j in range(169):
                tot_call_w += call_freq[j] * HAND_WEIGHTS_169[j]

            fe = 1.0 - (tot_call_w / tot_all_w)
            tot_call_w_safe = max(1e-4, tot_call_w)

            for i in range(169):
                win_when_called = 0.0
                for j in range(169):
                    w = call_freq[j] * HAND_WEIGHTS_169[j]
                    if w > 0.0:
                        win_when_called += w * eq_mat[i, j]
                win_when_called /= tot_call_w_safe

                # EV_fold(SB) = -0.5 BB; EV_push(SB) = fe * 1.0 + (1 - fe) * (2*s * win - s)
                ev_called = (2.0 * s) * win_when_called - s
                ev_push = fe * 1.0 + (1.0 - fe) * ev_called
                target_p = 1.0 if ev_push > -0.5 else 0.0
                push_freq[i] = push_freq[i] * (1.0 - lr) + target_p * lr

        push_table[bb] = push_freq
        call_table[bb] = call_freq

    return push_table, call_table
# ==============================================================================
# 4. ВЕРИФИКАЦИЯ МАТРИЦЫ ЭКВИТИ И ТАБЛИЦ НЭША (6 ТЕСТОВ)
# ==============================================================================

def verify_preflop_nash(eq_mat, push_tab, call_tab):
    idx_aa = 0                  # AA
    idx_kk = 14                 # KK
    idx_aks = 1                 # AKs
    idx_22 = 168                # 22
    idx_72o = 12 * 13 + 7       # 72o

    # Тест 1: Классический коинфлип AKs vs 22 (~47-48% на 52%)
    eq_aks_22 = eq_mat[idx_aks, idx_22]
    assert 0.44 <= eq_aks_22 <= 0.52, f"ТЕСТ 1: Неверное эквити AKs vs 22 ({eq_aks_22:.3f})"

    # Тест 2: Доминация AA vs KK (~81-83%)
    eq_aa_kk = eq_mat[idx_aa, idx_kk]
    assert 0.79 <= eq_aa_kk <= 0.85, f"ТЕСТ 2: Неверное эквити AA vs KK ({eq_aa_kk:.3f})"

    # Тест 3: AA пушится и коллируется в 100% случаев на любой глубине (1..14 ББ)
    for bb in range(1, 15):
        assert push_tab[bb, idx_aa] > 0.98, f"ТЕСТ 3А: AA не пушится на {bb} ББ"
        assert call_tab[bb, idx_aa] > 0.98, f"ТЕСТ 3Б: AA не коллирует на {bb} ББ"

    # Тест 4: 72o никогда не коллирует олл-ин на 5+ ББ
    assert call_tab[5, idx_72o] < 0.02, f"ТЕСТ 4: 72o коллирует пуш на 5 ББ ({call_tab[5, idx_72o]:.2f})"

    # Тест 5: Монотонность диапазонов (на 3 ББ пушим шире, чем на 12 ББ)
    avg_push_3 = np.sum(push_tab[3] * HAND_WEIGHTS_169) / 1326.0
    avg_push_12 = np.sum(push_tab[12] * HAND_WEIGHTS_169) / 1326.0
    assert avg_push_3 > avg_push_12 + 0.18, f"ТЕСТ 5: Нарушена монотонность пуша ({avg_push_3:.2f} vs {avg_push_12:.2f})"

    # Тест 6: Диапазон колла всегда уже диапазона пуша (на 4 ББ разница минимальна, на 8+ ББ > 12%)
    for bb, min_gap in ((4, 0.01), (8, 0.12), (12, 0.18)):
        p_pct = np.sum(push_tab[bb] * HAND_WEIGHTS_169) / 1326.0
        c_pct = np.sum(call_tab[bb] * HAND_WEIGHTS_169) / 1326.0
        assert p_pct > c_pct + min_gap, f"ТЕСТ 6: На {bb} ББ колл ({c_pct:.2f}) слишком близок/шире пуша ({p_pct:.2f})"

    print("[OK] Все 6 математических тестов матрицы эквити и равновесия Нэша пройдены!")
    for bb in (3, 6, 10, 14):
        p_pct = (np.sum(push_tab[bb] * HAND_WEIGHTS_169) / 1326.0) * 100.0
        c_pct = (np.sum(call_tab[bb] * HAND_WEIGHTS_169) / 1326.0) * 100.0
        print(f"     Стек {bb:2d} ББ -> Push диапазон: {p_pct:5.1f}% рук | Call диапазон: {c_pct:5.1f}% рук")


# ==============================================================================
# 5. ЭКСПОРТ ТАБЛИЦ В ФОРМАТ MMBASIC (PICOMITE 7.0)
# ==============================================================================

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


def export_nash_to_basic(eq_mat, push_tab, call_tab, filename="preflop_nash_tables.bas"):
    """
    Экспортирует в .bas:
    1. PreflopData (13x13 базовых префлоп-рейтингов рук, вычисленных против случайной руки)
    2. NashPushData (14 стеков x 169 рук, квантованные 0..128)
    3. NashCallData (14 стеков x 169 рук, квантованные 0..128)
    """
    rand_eq = np.zeros(169, dtype=np.float32)
    for i in range(169):
        rand_eq[i] = np.sum(eq_mat[i] * HAND_WEIGHTS_169) / 1326.0
    min_e, max_e = float(np.min(rand_eq)), float(np.max(rand_eq))
    pf_table_13x13 = np.round(8.0 + ((rand_eq - min_e) / (max_e - min_e)) * 91.0).astype(np.int32).reshape((13, 13))

    push_int = np.clip(np.round(push_tab[1:15] * SCALE), 0, SCALE).astype(np.int32)
    call_int = np.clip(np.round(call_tab[1:15] * SCALE), 0, SCALE).astype(np.int32)

    with open(filename, "w", encoding="utf-8") as f:
        f.write("' ==========================================================================\n")
        f.write("' EXACT PREFLOP EQUITY & NASH PUSH/FOLD TABLES FOR PICOCALC (MMBASIC)\n")
        f.write("' SCALE = 128 | STACKS: 1..14 BB | HANDS: 169 CANONICAL\n")
        f.write("' ==========================================================================\n\n")

        f.write("PreflopData:\n")
        _write_data_array(f, pf_table_13x13)
        f.write("\n")

        f.write("NashPushData:\n")
        _write_data_array(f, push_int)
        f.write("\n")

        f.write("NashCallData:\n")
        _write_data_array(f, call_int)
        f.write("\n")

    print(f"\n[OK] Файл '{filename}' успешно создан!")
    print(f"     PreflopData: 169 чисел | NashPushData: {push_int.size} чисел | NashCallData: {call_int.size} чисел")


if __name__ == "__main__":
    t0 = time.time()
    print("1. Расчет точной матрицы эквити 169x169 (Numba Monte Carlo)...")
    eq_matrix = build_exact_equity_matrix_169(sims_per_pair=3000)

    print("2. Поиск равновесия Нэша Push/Fold для стеков 1..14 ББ...")
    push_t, call_t = solve_nash_push_fold(eq_matrix, max_bb=14, iters=600)

    print("3. Верификация математической точности...")
    verify_preflop_nash(eq_matrix, push_t, call_t)

    # Сохраняем кэш для мгновенной загрузки в Python-симулятор и тренер Постфлоп-сети
    np.savez("nash_cache.npz", eq_mat=eq_matrix, push_tab=push_t, call_tab=call_t)
    print("[OK] Кэш таблиц сохранен в 'nash_cache.npz'")

    export_nash_to_basic(eq_matrix, push_t, call_t)
    print(f"\nГотово за {time.time() - t0:.2f} сек.")
