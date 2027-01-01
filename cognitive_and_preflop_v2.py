import numpy as np

SCALE = 128

def clamp_int(val, lo, hi):
    return hi if val > hi else (lo if val < lo else int(val))

def floor_div(num, den):
    """Точный аналог FloorDiv из MMBasic (целочисленное деление с округлением вниз)."""
    return num // den

class CognitiveEngine:
    """
    Аналитическая замена 3 рекуррентных сетей (Психолог + Память + Арбитр)
    в целочисленной арифметике фиксированной точки (SCALE = 128) для 100% совпадения с MMBasic.
    """
    def __init__(self):
        self.reset_match()

    def reset_match(self):
        # Счетчики байесовского психолога
        self.vpip_num, self.vpip_den = 1.5, 3.0
        self.pfr_num, self.pfr_den = 0.8, 3.0
        self.fold_num, self.fold_den = 1.5, 3.0
        self.overbet_agg = 0.0
        self.sd_bluff_bonus = 0.0
        self.sd_trap_bonus = 0.0

        # Сглаженные оценки профиля [0..128]: [tight, bluff, fold_p, uncertainty]
        self.opp_state = [64, 45, 58, 122]

        # Память раздачи и межраздаточный имидж [0..128]: [pressure, initiative, story_cred, self_img]
        self.mem_state = [19, 64, 102, 64]

        # Выходы Арбитра [0..128]: [trust_prof, trust_mem, deception, rng_tight, commit, probe_drive]
        self.brain_state = [90, 109, 50, 64, 64, 80]

        # Вспомогательные флаги
        self.style_shock = 0
        self.mem_shock = 0
        self.prev_wet = 15
        self.wet_int = 15
        self.wet_delta = 0
        self.is_new_hand = SCALE

    def on_new_hand(self):
        """Вызывается в начале каждой новой раздачи."""
        self.mem_state[0] = 19   # pressure сбрасывается
        self.mem_state[1] = 64   # initiative нейтральная
        self.mem_state[2] = min(115, self.mem_state[2] + 10)  # story_cred восстанавливается
        # Имидж бота (self_img) плавно остывает к нейтральному 64 (0.50)
        self.mem_state[3] = 64 + ((self.mem_state[3] - 64) * 92) // 100

        self.style_shock = 0
        self.mem_shock = 0
        self.prev_wet = 15
        self.wet_int = 15
        self.wet_delta = 0
        self.is_new_hand = SCALE

    def on_board_wetness(self, new_wet_int):
        """Обновляет мокроту доски и фиксирует шок памяти при резком изменении текстуры."""
        self.wet_int = clamp_int(new_wet_int, 0, SCALE)
        self.wet_delta = clamp_int(self.wet_int - self.prev_wet, 0, 110)
        self.prev_wet = self.wet_int
        if self.wet_delta >= 38:
            self.mem_shock = max(self.mem_shock, min(SCALE, self.wet_delta * 2))

    def update_profiler(self, act_type_int, bet_to_pot_int, street, faced_bet_int, sd_str_int, p_barrels, pf_aggressor):
        """
        Замена Сети №1 (Психолог): байесовское обновление + адаптивный EMA-фильтр.
        act_type_int: 0=Fold, 32=Check, 51=Call, 64=Showdown, 96=Raise, 128=Overbet/All-in
        """
        is_aggr = 1 if act_type_int >= 80 else 0
        bet_norm = (bet_to_pot_int * 2.0) / SCALE

        # Плавное забывание старой статистики
        if self.vpip_den > 12.0:
            self.vpip_num *= 0.875; self.vpip_den *= 0.875
        if self.pfr_den > 12.0:
            self.pfr_num *= 0.875; self.pfr_den *= 0.875
        if self.fold_den > 12.0:
            self.fold_num *= 0.875; self.fold_den *= 0.875

        self.overbet_agg *= 0.88
        self.sd_bluff_bonus *= 0.85
        self.sd_trap_bonus *= 0.85

        surprise = 0.10

        if sd_str_int > 0:
            # Событие шоудауна (вскрытия карт оппонента)
            if p_barrels > 0 or pf_aggressor == 0:
                if sd_str_int < 32:
                    # Поймали на блефе
                    self.pfr_num = min(self.pfr_den, self.pfr_num + 0.65)
                    self.sd_bluff_bonus = min(0.35, self.sd_bluff_bonus + 0.22)
                    surprise = abs(1.0 - (self.pfr_num / self.pfr_den)) * 0.80
                elif sd_str_int > 80:
                    # Показал натс на агрессии
                    self.pfr_num = max(0.1, self.pfr_num - 0.30)
                    self.sd_bluff_bonus = max(0.0, self.sd_bluff_bonus - 0.15)
            else:
                if sd_str_int > 90:
                    # Слоуплей / Траппер: пассивно тащил натс
                    self.vpip_num = max(0.2, self.vpip_num - 0.45)
                    self.sd_trap_bonus = min(0.30, self.sd_trap_bonus + 0.20)
                    surprise = abs(1.0 - (self.vpip_num / self.vpip_den)) * 0.70
                elif sd_str_int < 60:
                    self.vpip_num = min(self.vpip_den, self.vpip_num + 0.30)
        else:
            # Обычное действие в торгах
            if street == 0:
                self.vpip_den += 1.0
                if act_type_int > 12:
                    self.vpip_num += 1.0
                self.pfr_den += 1.0
                if is_aggr:
                    self.pfr_num += 1.0

            if faced_bet_int > 0:
                if act_type_int < 12:
                    w_obs = clamp_int(192 - faced_bet_int, 80, 176) / 128.0
                    self.fold_den += w_obs
                    self.fold_num += w_obs
                else:
                    w_call = clamp_int(64 + faced_bet_int, 80, 176) / 128.0
                    self.fold_den += w_call

            # Плавная реакция на крупные ставки и агрессию на поздних улицах
            if is_aggr:
                size_excess = max(0.0, bet_norm - 0.85)
                street_mult = 1.0 + street * 0.22
                self.overbet_agg = min(0.45, self.overbet_agg + (0.04 + size_excess * 0.16) * street_mult)

            exp_aggr = 0.5 * (self.vpip_num / self.vpip_den) + 0.5 * (self.pfr_num / self.pfr_den)
            if act_type_int < 12:
                surprise = abs(1.0 - (self.fold_num / self.fold_den))
            elif is_aggr:
                surprise = abs(1.0 - exp_aggr) + (0.25 if bet_norm > 1.3 else 0.0)
            else:
                surprise = abs(0.5 - (self.vpip_num / self.vpip_den)) * 0.5

        surprise = min(1.0, surprise)

        vpip_b = self.vpip_num / self.vpip_den
        pfr_b = self.pfr_num / self.pfr_den
        fold_b = self.fold_num / self.fold_den

        total_obs = max(0.0, (self.vpip_den - 3.0) + (self.fold_den - 3.0))
        bayes_unc = 3.0 / (total_obs + 3.0)

        # Сырые мгновенные оценки профиля [0.0 .. 1.0]
        raw_tight = min(0.96, max(0.05, (1.0 - vpip_b) * 0.85 + fold_b * 0.15 + self.sd_trap_bonus))
        aggr_ratio = pfr_b / max(0.20, vpip_b)
        raw_bluff = min(0.96, max(0.05, pfr_b * 0.55 + aggr_ratio * 0.20 + self.overbet_agg + self.sd_bluff_bonus))
        raw_fold = min(0.96, max(0.05, fold_b))

        # Байесовский откат к априорному среднему [0.50, 0.35, 0.45] при высокой неопределенности
        w_obs_t = 1.0 - bayes_unc
        target_tight = raw_tight * w_obs_t + 0.50 * bayes_unc
        target_bluff = raw_bluff * w_obs_t + 0.35 * bayes_unc
        target_fold = raw_fold * w_obs_t + 0.45 * bayes_unc
        target_unc = min(0.95, bayes_unc + max(0.0, surprise - 0.55) * 0.45)

        # Адаптивный шаг EMA (аналог динамической tau в LiquidCfC для распознавания смены стиля)
        alpha_i = clamp_int(int((0.18 + surprise * 0.62) * SCALE), 22, 110)
        inv_alpha_i = SCALE - alpha_i

        self.opp_state[0] = (self.opp_state[0] * inv_alpha_i + int(target_tight * SCALE) * alpha_i) // SCALE
        self.opp_state[1] = (self.opp_state[1] * inv_alpha_i + int(target_bluff * SCALE) * alpha_i) // SCALE
        self.opp_state[2] = (self.opp_state[2] * inv_alpha_i + int(target_fold * SCALE) * alpha_i) // SCALE
        self.opp_state[3] = (self.opp_state[3] * inv_alpha_i + int(target_unc * SCALE) * alpha_i) // SCALE
    def update_memory(self, actor_int, act_type_int, bet_norm_int, street, sd_bluff_int, sd_nuts_int):
        """
        Замена Сети №2 (Гиппокамп): конечный автомат динамики раздачи и имиджа бота.
        actor_int: 0=Оппонент, 128=Бот
        """
        if self.is_new_hand == SCALE:
            self.mem_state[0] = 19
            self.mem_state[1] = 64
            self.is_new_hand = 0

        pressure, initiative, cred, self_img = self.mem_state

        if act_type_int >= 80:
            # Агрессивное действие (ставка / рейз / олл-ин)
            pressure = min(123, pressure + 30 + (bet_norm_int * 19) // SCALE)
            if actor_int > 64:
                # Ставит Бот
                initiative = min(122, initiative + 36)
                self_img = min(123, self_img + 6 + (8 if bet_norm_int > 64 else 0))
                if sd_bluff_int > 64:
                    self_img = min(123, self_img + 48)
                elif sd_nuts_int > 64:
                    self_img = max(10, self_img - 48)
            else:
                # Ставит Оппонент
                if initiative > 83 and street > 0:
                    cred = max(15, cred - 28)
                initiative = max(6, initiative - 38)
                if bet_norm_int > 74 and self.wet_int < 48:
                    cred = max(12, cred - 38)
                if sd_bluff_int > 64:
                    cred = max(10, cred - 54)
                elif sd_nuts_int > 64:
                    cred = min(122, cred + 32)
        else:
            # Пассивное действие (чек / колл / фолд)
            pressure = max(10, (pressure * 72) // 100)
            initiative = 64 + ((initiative - 64) * 85) // 100
            if actor_int > 64:
                self_img = max(15, self_img - 4)

        self.mem_state = [pressure, initiative, cred, self_img]
        self.wet_delta = 0

    def update_brain(self, eff_stack, bb_cur, momentum_f):
        """
        Замена Сети №3 (Арбитр): аналитический расчет доверия и тактических модификаторов.
        """
        f_style = self.style_shock if self.style_shock >= 35 else 0
        f_mem = self.mem_shock if self.mem_shock >= 35 else 0

        tight, bluff, fold_p, unc = self.opp_state
        pressure, initiative, cred, self_img = self.mem_state

        bb_left_i = clamp_int((eff_stack * SCALE) // max(1, bb_cur * 25), 0, SCALE)

        # 1. Доверие к профилю оппонента
        trust_prof = ((SCALE - unc) * (SCALE - (f_style * 75) // 100)) // SCALE
        trust_prof = clamp_int(trust_prof, 15, 122)

        # 2. Доверие к памяти раздачи
        trust_mem = clamp_int(110 - (f_mem * 68) // 100, 15, 122)

        # 3. Склонность к обману / слоуплею
        deception = ((bluff * trust_prof) // SCALE * 65) // 100 + ((SCALE - self_img) * 30) // 100
        deception = clamp_int(deception, 10, 118)

        # 4. Фильтр диапазона оппонента для Монте-Карло (rng_tight)
        rng_tight = ((tight * trust_prof) // SCALE * 75) // 100 + ((SCALE - trust_prof) * 25) // 100
        rng_tight = clamp_int(rng_tight, 15, 118)

        # 5. Привязанность к банку при коротком стеке (commit)
        turbo_push = max(0, ((51 - bb_left_i) * 65) // 100)
        commit = ((SCALE - bb_left_i) * 52) // 100 + (pressure * 32) // 100 + turbo_push
        commit = clamp_int(commit, 19, 122)

        # 6. Эксплойт-драйв (probe_drive)
        safe_gate = bb_left_i if momentum_f > -0.15 else 0
        curiosity = (((unc * 38) // 100) * safe_gate) // SCALE
        exploit = (((fold_p * trust_prof) // SCALE) * 50) // 100 + ((SCALE - initiative) * 25) // 100
        probe_drive = clamp_int(curiosity + exploit, 6, 115)

        self.brain_state = [trust_prof, trust_mem, deception, rng_tight, commit, probe_drive]
        self.style_shock = 0
        self.mem_shock = 0
class PreflopSolver:
    """
    Табличный префлоп-решатель:
    - Стеки 1..14 ББ: точное равновесие Нэша Push/Fold + эксплойт-поправки на психотип.
    - Стеки 15+ ББ: матрица 13x13, шансы банка, 3-бет с блокерами и слоуплей против маньяков.
    """
    def __init__(self, cache_path="nash_cache.npz"):
        data = np.load(cache_path)
        self.eq_mat = data["eq_mat"]
        # Переводим таблицы Нэша в целочисленный формат, идентичный MMBasic
        self.nash_push = np.clip(np.round(data["push_tab"] * SCALE), 0, SCALE).astype(np.int32)
        self.nash_call = np.clip(np.round(data["call_tab"] * SCALE), 0, SCALE).astype(np.int32)

        rand_eq = np.zeros(169, dtype=np.float32)
        weights = np.zeros(169, dtype=np.float32)
        for r1 in range(13):
            for r2 in range(13):
                idx = r1 * 13 + r2
                weights[idx] = 6.0 if r1 == r2 else (4.0 if r1 < r2 else 12.0)
        for i in range(169):
            rand_eq[i] = np.sum(self.eq_mat[i] * weights) / 1326.0
        min_e, max_e = float(np.min(rand_eq)), float(np.max(rand_eq))
        self.pf_table = np.round(8.0 + ((rand_eq - min_e) / (max_e - min_e)) * 91.0).astype(np.int32).reshape((13, 13))

    def get_hand_indices(self, c1, c2):
        """Возвращает (pf_score, canonical_idx_169)."""
        idx1 = 12 - (c1 % 13)
        idx2 = 12 - (c2 % 13)
        if idx1 == idx2:
            h_idx = idx1 * 13 + idx2
            sc = int(self.pf_table[idx1, idx2])
        elif (c1 // 13) == (c2 // 13):
            r_hi, r_lo = min(idx1, idx2), max(idx1, idx2)
            h_idx = r_hi * 13 + r_lo
            sc = int(self.pf_table[r_hi, r_lo])
        else:
            r_hi, r_lo = max(idx1, idx2), min(idx1, idx2)
            h_idx = r_hi * 13 + r_lo
            sc = int(self.pf_table[r_hi, r_lo])
        return sc, h_idx

    def decide_preflop(self, c1, c2, dealer, eff_stack, pot, to_call, street_raises, bb_cur, min_raise_to, ai_bet, p_bet, p_stack, opp_state, mem_state, brain_state):
        """
        Возвращает (act_out, raise_amt):
        act_out: 0=Fold, 1=Check/Call, 2=Raise/All-in
        """
        pf_score, h_idx = self.get_hand_indices(c1, c2)
        tight, bluff, fold_p, _ = opp_state
        _, _, _, self_img = mem_state
        trust_prof, _, deception, _, _, probe_drive = brain_state

        bb_left = eff_stack / max(1.0, float(bb_cur))
        can_raise = (eff_stack > to_call and p_stack > 0)
        pot_odds = to_call / max(1.0, float(pot + to_call))

        r1, s1 = c1 % 13, c1 // 13
        r2, s2 = c2 % 13, c2 // 13
        hi, lo = max(r1, r2), min(r1, r2)
        is_pair = (r1 == r2)
        is_suited = (s1 == s2)
        has_blocker = (hi >= 11)
        is_wheel_ace_s = (hi == 12 and lo <= 3 and is_suited)

        best_act = 1 if to_call == 0 else 0  # 0=Fold, 1=Call, 2=StdRaise, 3=AllIn

        # ----------------------------------------------------------------------
        # РЕЖИМ 1: КОРОТКИЕ СТЕКИ (<= 14 ББ) -> РАВНОВЕСИЕ НЭША PUSH / FOLD
        # ----------------------------------------------------------------------
        if bb_left <= 14.0:
            bb_idx = clamp_int(int(round(bb_left)), 1, 14)
            nash_push_val = int(self.nash_push[bb_idx, h_idx])  # 0..128
            nash_call_val = int(self.nash_call[bb_idx, h_idx])  # 0..128

            # А) Против олл-ина оппонента (или крупного рейза > 65% нашего стека)
            if to_call >= eff_stack * 0.65:
                style_shift = ((bluff - tight) * trust_prof * 60) // (SCALE * SCALE)
                adj_call_score = (nash_call_val * 2 + pf_score) // 3 + style_shift
                best_act = 1 if adj_call_score >= 64 else 0

            # Б) Слово за нами для Open-Push (на SB) или Re-Shove (на BB против рейза/лимпа)
            elif can_raise:
                fe_shift = ((fold_p - 64) * trust_prof * 105) // (SCALE * SCALE)
                adj_push_score = (nash_push_val * 2 + pf_score) // 3 + fe_shift



                if adj_push_score >= 64:
                    best_act = 3
                elif to_call == 0:
                    best_act = 1
                elif pot_odds <= 0.30 and pf_score >= 42 and bb_left >= 9.0:
                    best_act = 1
                else:
                    best_act = 0
            else:
                best_act = 1 if (to_call == 0 or nash_call_val >= 64) else 0

        # ----------------------------------------------------------------------
        # РЕЖИМ 2: ГЛУБОКИЕ И СРЕДНИЕ СТЕКИ (> 14 ББ) -> МАТРИЦА + ПОЗИЦИЯ + ЭКСПЛОЙТ
        # ----------------------------------------------------------------------
        else:
            # Сценарий 1: Мы на Баттоне (SB/BTN), банк не открыт (to_call == 0.5 BB)
            if dealer == 1 and street_raises == 0 and to_call > 0:
                open_thresh = 28 - ((fold_p - 64) * trust_prof * 14) // (SCALE * SCALE)
                open_thresh += max(0, (55 - fold_p) * trust_prof * 10) // (SCALE * SCALE)
                if pf_score >= open_thresh and can_raise:
                    best_act = 2
                elif pf_score >= 20:
                    best_act = 1  # Комплит с коннекторами/мелкими картами в позиции
                else:
                    best_act = 0

            # Сценарий 2: Мы на ББ против лимпа (to_call == 0, street_raises == 0)
            elif dealer == 0 and street_raises == 0 and to_call == 0:
                iso_thresh = 54 - ((fold_p - 64) * trust_prof * 12) // (SCALE * SCALE)
                if pf_score >= iso_thresh and can_raise:
                    best_act = 2
                else:
                    best_act = 1

            # Сценарий 3: Мы против 1 рейза оппонента (street_raises == 1)
            elif street_raises == 1:
                # Ловушка (слоуплей) с AA/KK против гипер-агрессивного маньяка
                if pf_score >= 95 and bluff > 85 and trust_prof > 80:
                    best_act = 1
                # Велью 3-бет с топ-диапазоном
                elif pf_score >= 76 and can_raise:
                    best_act = 3 if (bb_left <= 22.0 and pf_score >= 88) else 2
                # Блеф 3-бет с блокерами против тайтового оппонента, который часто падает на 3-бет
                elif has_blocker and (48 <= pf_score <= 68) and tight > 75 and fold_p > 72 and trust_prof > 80 and can_raise:
                    best_act = 2
                # Полярный 3-бет пуш с одномастным тузом-колесом (A2s-A5s) на 15..20 ББ
                elif is_wheel_ace_s and (15.0 <= bb_left <= 20.0) and fold_p > 74 and trust_prof > 80 and can_raise:
                    best_act = 3
                else:
                    # Защита коллом по шансам банка и позиции
                    call_thresh = 34 + int(pot_odds * 42) + ((tight - 64) * trust_prof * 14) // (SCALE * SCALE)
                    if dealer == 1:
                        call_thresh -= 4
                    if is_pair and bb_left >= 16.0:
                        call_thresh -= 6  # Сет-майнинг
                    best_act = 1 if pf_score >= call_thresh else 0

            # Сценарий 4: Мы против 3-бета или 4-бета (street_raises >= 2)
            else:
                if pf_score >= 88 and can_raise:
                    best_act = 3  # 4-бет / 5-бет пуш с премиумом (QQ+, AKs)
                elif pf_score >= 74 and pot_odds <= 0.34:
                    best_act = 1  # Колл 3-бета в позиции с сильным бродвеем / средними парами
                else:
                    best_act = 0

        # ----------------------------------------------------------------------
        # РАСЧЕТ ТОЧНОГО РАЗМЕРА СТАВКИ (ИДЕНТИЧНО MMBASIC)
        # ----------------------------------------------------------------------
        if best_act == 0:
            return 0, 0
        if best_act == 1:
            return 1, 0

        if best_act == 2:
            target_bet = max(int(bb_cur * 2.5), p_bet + int((pot + to_call) * 0.85))
        else:
            target_bet = ai_bet + int(eff_stack)

        if target_bet < min_raise_to and best_act != 3:
            target_bet = min_raise_to
        target_bet = ((target_bet + 5) // 10) * 10
        if target_bet > ai_bet + eff_stack:
            target_bet = ai_bet + eff_stack

        raise_amt = int(target_bet - ai_bet)
        # Если после рейза остается меньше четверти банка — идем сразу в олл-ин
        if (eff_stack - raise_amt) < (pot + raise_amt) // 4:
            raise_amt = int(eff_stack)

        if raise_amt > to_call:
            return 2, raise_amt
        return 1, 0
# ==============================================================================
# АВТОТЕСТЫ КОГНИТИВНОГО ЯДРА И ТАБЛИЧНОГО ПРЕФЛОПА (14 ТЕСТОВ)
# ==============================================================================

def run_unit_tests():
    print("Запуск 14 автотестов CognitiveEngine и PreflopSolver...")

    # --- ТЕСТЫ 1..6: КОГНИТИВНОЕ ЯДРО ---
    cog_m = CognitiveEngine()
    cog_n = CognitiveEngine()
    cog_s = CognitiveEngine()

    for _ in range(16):
        cog_m.update_profiler(108, 70, 1, 40, 0, 1, 0)  # Маньяк
        cog_n.update_profiler(0, 0, 0, 35, 0, 0, 1)     # Скала
        cog_s.update_profiler(51, 25, 1, 25, 0, 0, 1)   # Автоответчик

    assert cog_m.opp_state[1] > cog_n.opp_state[1] + 35, "ТЕСТ 1: Не отличил Маньяка от Скалы по блефу"
    assert cog_n.opp_state[0] > cog_m.opp_state[0] + 35, "ТЕСТ 2: Не отличил Скалу от Маньяка по тайтовости"
    assert cog_n.opp_state[2] > cog_s.opp_state[2] + 35, "ТЕСТ 3: Не отличил Скалу от Автоответчика по фолдам"

    # Тест 4: Хамелеон (смена стиля)
    cog_c = CognitiveEngine()
    for _ in range(12):
        cog_c.update_profiler(0, 0, 0, 35, 0, 0, 1)
    bluff_mid = cog_c.opp_state[1]
    for _ in range(12):
        cog_c.update_profiler(128, 85, 2, 40, 0, 2, 0)
    assert cog_c.opp_state[1] > bluff_mid + 30, "ТЕСТ 4: Психолог не адаптировался к смене стиля"

    # Тест 5: Имидж бота после вскрытия блефа vs натсов
    cog_img_b = CognitiveEngine()
    cog_img_n = CognitiveEngine()
    cog_img_b.update_memory(128, 96, 64, 3, 128, 0)
    cog_img_n.update_memory(128, 96, 64, 3, 0, 128)
    assert cog_img_b.mem_state[3] > cog_img_n.mem_state[3] + 50, "ТЕСТ 5: Имидж бота не обновился на шоудауне"

    # Тест 6: Сброс давления в новой раздаче
    cog_img_b.on_new_hand()
    assert cog_img_b.mem_state[0] == 19, "ТЕСТ 6: Давление не сбросилось в новой раздаче"

    # --- ТЕСТЫ 7..14: ТАБЛИЧНЫЙ ПРЕФЛОП ---
    solver = PreflopSolver("nash_cache.npz")
    neutral_opp = [64, 45, 58, 25]
    neutral_mem = [19, 64, 102, 64]
    neutral_brn = [100, 109, 50, 64, 64, 64]

    # Карты: 0=2c, 12=Ac, 25=Ad, 11=Kc, 24=Kd, 10=Qc, 5=7c, 13=2d
    # Тест 7: AA (12, 25) против 3-бета на 25 ББ -> All-in (2, eff_stack)
    act, amt = solver.decide_preflop(12, 25, 1, 500, 220, 140, 2, 20, 320, 40, 180, 500, neutral_opp, neutral_mem, neutral_brn)
    assert act == 2 and amt == 500, f"ТЕСТ 7: AA не 4-бет пушит ({act}, {amt})"

    # Тест 8: 72o (5, 13) против 3-бета -> строго Fold (0)
    act, _ = solver.decide_preflop(5, 13, 0, 500, 220, 140, 2, 20, 320, 40, 180, 500, neutral_opp, neutral_mem, neutral_brn)
    assert act == 0, "ТЕСТ 8: 72o не фолдит на 3-бет"

    # Тест 9: Короткий стек 6 ББ (120 при блайндах 10/20) с KQo (11, 23) на SB -> Open Push (2, 120)
    act, amt = solver.decide_preflop(11, 23, 1, 120, 30, 10, 0, 20, 40, 10, 20, 120, neutral_opp, neutral_mem, neutral_brn)
    assert act == 2 and amt == 120, f"ТЕСТ 9: Нет пуша 6 ББ с KQo ({act}, {amt})"

    # Тест 10: Запрет пуша на 45 ББ (900 при 10/20) со слабым тузом A4o (12, 15) -> обычный рейз, но НЕ олл-ин
    act, amt = solver.decide_preflop(12, 15, 1, 900, 30, 10, 0, 20, 40, 10, 20, 900, neutral_opp, neutral_mem, neutral_brn)
    assert act == 2 and amt < 100, f"ТЕСТ 10: Глубокий пуш 45 ББ с A4o ({act}, {amt})"

    # Тест 11: Защита 4 ББ (80 при 10/20) на ББ с A9s (12, 7) против пуша -> Call (1)
    act, _ = solver.decide_preflop(12, 7, 0, 80, 100, 60, 1, 20, 140, 20, 80, 80, neutral_opp, neutral_mem, neutral_brn)
    assert act == 1, "ТЕСТ 11: Не защищает 4 ББ с A9s"

    # Тест 12: Слоуплей AA (12, 25) против Маньяка на 40 ББ -> Call (1) вместо 3-бета
    maniac_opp = [20, 110, 25, 20]
    act, _ = solver.decide_preflop(12, 25, 1, 800, 70, 40, 1, 20, 90, 10, 50, 800, maniac_opp, neutral_mem, neutral_brn)
    assert act == 1, "ТЕСТ 12: Не использует слоуплей с AA против маньяка"

    # Тест 13: Стил с баттона с K7s (11, 5) против фолдящей Скалы -> Open Raise (2)
    nit_opp = [105, 15, 105, 20]
    act, amt = solver.decide_preflop(11, 5, 1, 800, 30, 10, 0, 20, 40, 10, 20, 800, nit_opp, neutral_mem, neutral_brn)
    assert act == 2 and amt < 100, "ТЕСТ 13: Не стилит с баттона против Скалы"

    # Тест 14: Эксплойт-пуш на 10 ББ с пограничной рукой 95s (7, 3) против Скалы vs Автоответчика
    station_opp = [30, 15, 15, 20]
    act_nit, _ = solver.decide_preflop(7, 3, 1, 200, 30, 10, 0, 20, 40, 10, 20, 200, nit_opp, neutral_mem, neutral_brn)
    act_stn, _ = solver.decide_preflop(7, 3, 1, 200, 30, 10, 0, 20, 40, 10, 20, 200, station_opp, neutral_mem, neutral_brn)
    assert act_nit == 2 and act_stn == 0, f"ТЕСТ 14: Нет адаптации пуша 10 ББ ({act_nit} vs {act_stn})"




    print("[OK] Все 14 автотестов CognitiveEngine и PreflopSolver пройдены на 100%!")

if __name__ == "__main__":
    run_unit_tests()