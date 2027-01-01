CLEAR
OPTION EXPLICIT
OPTION DEFAULT INTEGER

CONST ColrBG     = RGB(0, 0, 0)
CONST ColrPanel  = RGB(0, 18, 8)
CONST ColrBright = RGB(40, 255, 110)
CONST ColrMid    = RGB(20, 170, 70)
CONST ColrDim    = RGB(10, 85, 35)
CONST ColrErrFg  = RGB(255, 60, 60)

CONST START_STACK   = 1000
CONST HANDS_PER_LVL = 6
CONST AI_TIME_MS    = 450
CONST NN_SCALE      = 128

DIM oppState(3)
DIM memState(3)
DIM brainState(5)

DIM vpipNum AS FLOAT, vpipDen AS FLOAT
DIM pfrNum AS FLOAT, pfrDen AS FLOAT
DIM foldNum AS FLOAT, foldDen AS FLOAT
DIM overbetAgg AS FLOAT, sdBluffBonus AS FLOAT, sdTrapBonus AS FLOAT
DIM momentum AS FLOAT

DIM styleShock, memShock, aiBarrels, pBarrels, prevWetInt, wetInt, wetDelta, isNewHandFlag
DIM blockerInt

DIM pfScore52(51, 51), pfHandIdx52(51, 51)
DIM nashPush(14, 168), nashCall(14, 168)

DIM kanLut(5, 8), postTactIn(16), postCtxIn(13)
DIM postH1(47), postH2(23), postOut(3)
DIM postWT1(47, 16), postBT1(47)
DIM postWF(47, 13), postBF(47)
DIM postWT2(23, 47), postBT2(23)
DIM postWO(3, 23), postBO(3)

DIM cardRank(51), cardSuit(51), cardBit(51), straightLut(8191)
DIM deck(51), deckTop, remDeck(51), remCnt
DIM validP0(1127), validP1(1127), validPairCnt
DIM pCard(1), aiCard(1), board(4), boardCnt
DIM pStack, aiStack, pBet, aiBet, pot
DIM dealer, street, curTurn, handNum
DIM blindLvl, sbCur, bbCur
DIM raiseStep, minRaiseTo, sndOk
DIM endK$ LENGTH 8, endAsc
DIM pfAggressor, streetRaises
DIM aiActOut, aiRaiseAmt
DIM logLine$(3) LENGTH 40
DIM cachedHand$ LENGTH 20, cachedBoardCnt

DIM evCards(6), rCnt(14), sCnt(3), rSort(6), fMask(14)
DIM mcSeed, bitMask(51)

CLS ColrBG
FRAMEBUFFER CREATE
FRAMEBUFFER WRITE F

InitTables
InitSound
SUB InitTables
  LOCAL ti, tj, tr, tc, wi, wj, msk, hi, idx1, idx2, sc, hIdx
  LOCAL pfTable(12, 12)
  FOR ti = 0 TO 51
    bitMask(ti) = 1 << ti
    cardRank(ti) = (ti MOD 13) + 2
    cardSuit(ti) = ti \ 13
    cardBit(ti) = 1 << (ti MOD 13)
  NEXT ti

  FOR msk = 0 TO 8191
    hi = 0
    IF (msk AND &B1000000001111) = &B1000000001111 THEN hi = 5
    FOR tr = 6 TO 14
      IF ((msk >> (tr - 6)) AND 31) = 31 THEN hi = tr
    NEXT tr
    straightLut(msk) = hi
  NEXT msk

  RESTORE PreflopData
  FOR tr = 0 TO 12
    FOR tc = 0 TO 12
      READ pfTable(tr, tc)
    NEXT tc
  NEXT tr

  FOR ti = 0 TO 51
    FOR tj = 0 TO 51
      idx1 = 14 - cardRank(ti)
      idx2 = 14 - cardRank(tj)
      IF idx1 = idx2 THEN
        hIdx = idx1 * 13 + idx2
        sc = pfTable(idx1, idx2)
      ELSEIF cardSuit(ti) = cardSuit(tj) THEN
        IF idx1 < idx2 THEN
          hIdx = idx1 * 13 + idx2 : sc = pfTable(idx1, idx2)
        ELSE
          hIdx = idx2 * 13 + idx1 : sc = pfTable(idx2, idx1)
        ENDIF
      ELSE
        IF idx1 > idx2 THEN
          hIdx = idx1 * 13 + idx2 : sc = pfTable(idx1, idx2)
        ELSE
          hIdx = idx2 * 13 + idx1 : sc = pfTable(idx2, idx1)
        ENDIF
      ENDIF
      pfScore52(ti, tj) = sc
      pfHandIdx52(ti, tj) = hIdx
    NEXT tj
  NEXT ti
  RESTORE NashPushData
  FOR wi = 1 TO 14
    FOR wj = 0 TO 168
      READ nashPush(wi, wj)
    NEXT wj
  NEXT wi

  RESTORE NashCallData
  FOR wi = 1 TO 14
    FOR wj = 0 TO 168
      READ nashCall(wi, wj)
    NEXT wj
  NEXT wi

  RESTORE PostflopNNData
  FOR wi = 0 TO 5 : FOR wj = 0 TO 8 : READ kanLut(wi, wj) : NEXT wj : NEXT wi
  FOR wi = 0 TO 16 : FOR wj = 0 TO 47 : READ postWT1(wj, wi) : NEXT wj : NEXT wi
  FOR wj = 0 TO 47 : READ postBT1(wj) : NEXT wj
  FOR wi = 0 TO 13 : FOR wj = 0 TO 47 : READ postWF(wj, wi) : NEXT wj : NEXT wi
  FOR wj = 0 TO 47 : READ postBF(wj) : NEXT wj
  FOR wi = 0 TO 47 : FOR wj = 0 TO 23 : READ postWT2(wj, wi) : NEXT wj : NEXT wi
  FOR wj = 0 TO 23 : READ postBT2(wj) : NEXT wj
  FOR wi = 0 TO 23 : FOR wj = 0 TO 3 : READ postWO(wj, wi) : NEXT wj : NEXT wi
  FOR wj = 0 TO 3 : READ postBO(wj) : NEXT wj

  RANDOMIZE TIMER
  mcSeed = (INT(TIMER) AND 2147483647) OR 104729
END SUB

SUB InitSound
  sndOk = 0
  ON ERROR SKIP 1
  PLAY STOP
  ON ERROR SKIP 1
  PLAY BBC ENVELOPE 1, 1, 0,0,0, 0,0,0, 127, -35, 0, -127, 60, 0
  IF MM.ERRNO = 0 THEN
    ON ERROR SKIP 1
    PLAY BBC ENVELOPE 2, 1, 0,0,0, 0,0,0, 127, -15, 0, -127, 40, 0
    ON ERROR SKIP 1
    PLAY BBC ENVELOPE 3, 1, 0,0,0, 0,0,0, 95, -55, -25, -127, 30, 0
    ON ERROR SKIP 1
    PLAY VOLUME 85, 85
    sndOk = 1
  ENDIF
END SUB
FUNCTION ClampInt(v, lo, hi)
  IF v > hi THEN
    ClampInt = hi
  ELSEIF v < lo THEN
    ClampInt = lo
  ELSE
    ClampInt = v
  ENDIF
END FUNCTION

FUNCTION FloorDiv(num, den)
  IF num >= 0 THEN
    FloorDiv = num \ den
  ELSE
    FloorDiv = (num - den + 1) \ den
  ENDIF
END FUNCTION

SUB ExitGame
  PLAY STOP
  FRAMEBUFFER CLOSE
  CLS ColrBG
  PAUSE 150
  RUN "explorer.bas"
END SUB

SUB PlaySfx(sfxId)
  IF sndOk = 0 THEN EXIT SUB
  ON ERROR SKIP 99
  SELECT CASE sfxId
    CASE 0
      PLAY BBC SOUND &H10, 3, 4, 1
    CASE 1
      PLAY BBC SOUND &H11, 1, 180, 2
      PLAY BBC SOUND 2, 1, 220, 2
    CASE 2
      PLAY BBC SOUND &H10, 3, 5, 1
      PLAY BBC SOUND &H11, 2, 140, 1
    CASE 3
      PLAY BBC SOUND &H10, 3, 7, 2
    CASE 4
      PLAY BBC SOUND &H12, 2, 130, 3
      PLAY BBC SOUND 2, 2, 165, 3
      PLAY BBC SOUND 3, 2, 195, 5
    CASE 5
      PLAY BBC SOUND &H12, 2, 95, 4
      PLAY BBC SOUND 2, 2, 75, 6
  END SELECT
  ON ERROR ABORT
END SUB

SUB AddLog(msg$)
  LOCAL li
  FOR li = 0 TO 2
    logLine$(li) = logLine$(li + 1)
  NEXT li
  logLine$(3) = LEFT$(msg$, 36)
END SUB

SUB ShuffleDeck
  LOCAL si, sj, stmp
  FOR si = 0 TO 51 : deck(si) = si : NEXT si
  FOR si = 51 TO 1 STEP -1
    mcSeed = (mcSeed * 1664525 + 1013904223) AND 2147483647
    sj = (mcSeed >> 8) MOD (si + 1)
    stmp = deck(si) : deck(si) = deck(sj) : deck(sj) = stmp
  NEXT si
  deckTop = 0
END SUB

FUNCTION TakeCard()
  TakeCard = deck(deckTop)
  deckTop = deckTop + 1
END FUNCTION
SUB EvalHand(c1, c2, bCnt, scoreOut AS FLOAT, nameOut$)
  LOCAL n, ei, ej, er, es
  LOCAL flushSuit, straightHi, strFlushHi
  LOCAL quadR, tripR1, tripR2, pairR1, pairR2, runLen, etmp
  LOCAL k1, k2, k3, k4, k5, fCnt

  evCards(0) = c1 : evCards(1) = c2
  FOR ei = 0 TO bCnt - 1 : evCards(2 + ei) = board(ei) : NEXT ei
  n = 2 + bCnt

  MATH SET 0, rCnt()
  MATH SET 0, sCnt()

  FOR ei = 0 TO n - 1
    er = cardRank(evCards(ei))
    es = cardSuit(evCards(ei))
    rCnt(er) = rCnt(er) + 1
    sCnt(es) = sCnt(es) + 1
  NEXT ei

  flushSuit = -1
  FOR es = 0 TO 3
    IF sCnt(es) >= 5 THEN flushSuit = es : EXIT FOR
  NEXT es

  strFlushHi = 0
  IF flushSuit >= 0 THEN
    MATH SET 0, fMask()
    FOR ei = 0 TO n - 1
      IF cardSuit(evCards(ei)) = flushSuit THEN
        er = cardRank(evCards(ei))
        fMask(er) = 1
        IF er = 14 THEN fMask(1) = 1
      ENDIF
    NEXT ei
    runLen = 0
    FOR er = 1 TO 14
      IF fMask(er) = 1 THEN
        runLen = runLen + 1
        IF runLen >= 5 THEN strFlushHi = er
      ELSE
        runLen = 0
      ENDIF
    NEXT er
  ENDIF

  IF strFlushHi > 0 THEN
    scoreOut = 8000000.0 + strFlushHi * 1000.0
    IF strFlushHi = 14 THEN nameOut$ = "RL FLUSH" ELSE nameOut$ = "STR FLUSH"
    EXIT SUB
  ENDIF
  quadR = 0 : tripR1 = 0 : tripR2 = 0 : pairR1 = 0 : pairR2 = 0
  FOR er = 14 TO 2 STEP -1
    IF rCnt(er) = 4 THEN
      quadR = er
    ELSEIF rCnt(er) = 3 THEN
      IF tripR1 = 0 THEN
        tripR1 = er
      ELSEIF tripR2 = 0 THEN
        tripR2 = er
      ENDIF
    ELSEIF rCnt(er) = 2 THEN
      IF pairR1 = 0 THEN
        pairR1 = er
      ELSEIF pairR2 = 0 THEN
        pairR2 = er
      ENDIF
    ENDIF
  NEXT er

  IF quadR > 0 THEN
    k1 = 0
    FOR er = 14 TO 2 STEP -1
      IF er <> quadR AND rCnt(er) > 0 THEN k1 = er : EXIT FOR
    NEXT er
    scoreOut = 7000000.0 + quadR * 1000.0 + k1
    nameOut$ = "4 OF A KIND"
    EXIT SUB
  ENDIF

  IF tripR1 > 0 AND (tripR2 > 0 OR pairR1 > 0) THEN
    k1 = MAX(tripR2, pairR1)
    scoreOut = 6000000.0 + tripR1 * 1000.0 + k1
    nameOut$ = "FULL HOUSE"
    EXIT SUB
  ENDIF

  IF flushSuit >= 0 THEN
    fCnt = 0
    FOR ei = 0 TO n - 1
      IF cardSuit(evCards(ei)) = flushSuit THEN
        rSort(fCnt) = cardRank(evCards(ei))
        fCnt = fCnt + 1
      ENDIF
    NEXT ei
    FOR ei = 0 TO fCnt - 2
      FOR ej = ei + 1 TO fCnt - 1
        IF rSort(ej) > rSort(ei) THEN etmp = rSort(ei) : rSort(ei) = rSort(ej) : rSort(ej) = etmp
      NEXT ej
    NEXT ei
    scoreOut = 5000000.0 + rSort(0) * 50000.0 + rSort(1) * 3000.0 + rSort(2) * 200.0 + rSort(3) * 14.0 + rSort(4)
    nameOut$ = "FLUSH"
    EXIT SUB
  ENDIF

  straightHi = 0 : runLen = 0
  FOR er = 1 TO 14
    IF (er = 1 AND rCnt(14) > 0) OR (er >= 2 AND rCnt(er) > 0) THEN
      runLen = runLen + 1
      IF runLen >= 5 THEN straightHi = er
    ELSE
      runLen = 0
    ENDIF
  NEXT er

  IF straightHi > 0 THEN
    scoreOut = 4000000.0 + straightHi * 1000.0
    nameOut$ = "STRAIGHT"
    EXIT SUB
  ENDIF
  IF tripR1 > 0 THEN
    k1 = 0 : k2 = 0
    FOR er = 14 TO 2 STEP -1
      IF er <> tripR1 AND rCnt(er) > 0 THEN
        IF k1 = 0 THEN
          k1 = er
        ELSEIF k2 = 0 THEN
          k2 = er
          EXIT FOR
        ENDIF
      ENDIF
    NEXT er
    scoreOut = 3000000.0 + tripR1 * 1000.0 + k1 * 20.0 + k2
    nameOut$ = "3 OF A KIND"
    EXIT SUB
  ENDIF

  IF pairR1 > 0 AND pairR2 > 0 THEN
    k1 = 0
    FOR er = 14 TO 2 STEP -1
      IF er <> pairR1 AND er <> pairR2 AND rCnt(er) > 0 THEN k1 = er : EXIT FOR
    NEXT er
    scoreOut = 2000000.0 + pairR1 * 2000.0 + pairR2 * 100.0 + k1
    nameOut$ = "TWO PAIR"
    EXIT SUB
  ENDIF

  IF pairR1 > 0 THEN
    k1 = 0 : k2 = 0 : k3 = 0
    FOR er = 14 TO 2 STEP -1
      IF er <> pairR1 AND rCnt(er) > 0 THEN
        IF k1 = 0 THEN
          k1 = er
        ELSEIF k2 = 0 THEN
          k2 = er
        ELSEIF k3 = 0 THEN
          k3 = er
          EXIT FOR
        ENDIF
      ENDIF
    NEXT er
    scoreOut = 1000000.0 + pairR1 * 5000.0 + k1 * 200.0 + k2 * 15.0 + k3
    nameOut$ = "PAIR"
    EXIT SUB
  ENDIF

  k1 = 0 : k2 = 0 : k3 = 0 : k4 = 0 : k5 = 0
  FOR er = 14 TO 2 STEP -1
    IF rCnt(er) > 0 THEN
      IF k1 = 0 THEN
        k1 = er
      ELSEIF k2 = 0 THEN
        k2 = er
      ELSEIF k3 = 0 THEN
        k3 = er
      ELSEIF k4 = 0 THEN
        k4 = er
      ELSEIF k5 = 0 THEN
        k5 = er
        EXIT FOR
      ENDIF
    ENDIF
  NEXT er
  scoreOut = k1 * 50000.0 + k2 * 3000.0 + k3 * 200.0 + k4 * 14.0 + k5
  nameOut$ = "HIGH CARD"
END SUB
FUNCTION EvalFast7(c0, c1, b0, b1, b2, b3, b4)
  LOCAL s0, s1, s2, s3, m0, m1, m2, m3, rMsk, flMsk, stHi
  LOCAL er, es, rb, qR, t1, t2, p1, p2, k1, k2, k3, k4, k5

  s0 = 0 : s1 = 0 : s2 = 0 : s3 = 0
  m0 = 0 : m1 = 0 : m2 = 0 : m3 = 0
  rMsk = 0
  rCnt(2)=0:rCnt(3)=0:rCnt(4)=0:rCnt(5)=0:rCnt(6)=0:rCnt(7)=0:rCnt(8)=0
  rCnt(9)=0:rCnt(10)=0:rCnt(11)=0:rCnt(12)=0:rCnt(13)=0:rCnt(14)=0

  er = cardRank(c0) : es = cardSuit(c0) : rb = cardBit(c0)
  rCnt(er) = rCnt(er) + 1 : rMsk = rMsk OR rb
  SELECT CASE es
    CASE 0 : s0 = s0 + 1 : m0 = m0 OR rb
    CASE 1 : s1 = s1 + 1 : m1 = m1 OR rb
    CASE 2 : s2 = s2 + 1 : m2 = m2 OR rb
    CASE 3 : s3 = s3 + 1 : m3 = m3 OR rb
  END SELECT

  er = cardRank(c1) : es = cardSuit(c1) : rb = cardBit(c1)
  rCnt(er) = rCnt(er) + 1 : rMsk = rMsk OR rb
  SELECT CASE es
    CASE 0 : s0 = s0 + 1 : m0 = m0 OR rb
    CASE 1 : s1 = s1 + 1 : m1 = m1 OR rb
    CASE 2 : s2 = s2 + 1 : m2 = m2 OR rb
    CASE 3 : s3 = s3 + 1 : m3 = m3 OR rb
  END SELECT

  er = cardRank(b0) : es = cardSuit(b0) : rb = cardBit(b0)
  rCnt(er) = rCnt(er) + 1 : rMsk = rMsk OR rb
  SELECT CASE es
    CASE 0 : s0 = s0 + 1 : m0 = m0 OR rb
    CASE 1 : s1 = s1 + 1 : m1 = m1 OR rb
    CASE 2 : s2 = s2 + 1 : m2 = m2 OR rb
    CASE 3 : s3 = s3 + 1 : m3 = m3 OR rb
  END SELECT

  er = cardRank(b1) : es = cardSuit(b1) : rb = cardBit(b1)
  rCnt(er) = rCnt(er) + 1 : rMsk = rMsk OR rb
  SELECT CASE es
    CASE 0 : s0 = s0 + 1 : m0 = m0 OR rb
    CASE 1 : s1 = s1 + 1 : m1 = m1 OR rb
    CASE 2 : s2 = s2 + 1 : m2 = m2 OR rb
    CASE 3 : s3 = s3 + 1 : m3 = m3 OR rb
  END SELECT

  er = cardRank(b2) : es = cardSuit(b2) : rb = cardBit(b2)
  rCnt(er) = rCnt(er) + 1 : rMsk = rMsk OR rb
  SELECT CASE es
    CASE 0 : s0 = s0 + 1 : m0 = m0 OR rb
    CASE 1 : s1 = s1 + 1 : m1 = m1 OR rb
    CASE 2 : s2 = s2 + 1 : m2 = m2 OR rb
    CASE 3 : s3 = s3 + 1 : m3 = m3 OR rb
  END SELECT

  IF b3 >= 0 THEN
    er = cardRank(b3) : es = cardSuit(b3) : rb = cardBit(b3)
    rCnt(er) = rCnt(er) + 1 : rMsk = rMsk OR rb
    SELECT CASE es
      CASE 0 : s0 = s0 + 1 : m0 = m0 OR rb
      CASE 1 : s1 = s1 + 1 : m1 = m1 OR rb
      CASE 2 : s2 = s2 + 1 : m2 = m2 OR rb
      CASE 3 : s3 = s3 + 1 : m3 = m3 OR rb
    END SELECT
  ENDIF

  IF b4 >= 0 THEN
    er = cardRank(b4) : es = cardSuit(b4) : rb = cardBit(b4)
    rCnt(er) = rCnt(er) + 1 : rMsk = rMsk OR rb
    SELECT CASE es
      CASE 0 : s0 = s0 + 1 : m0 = m0 OR rb
      CASE 1 : s1 = s1 + 1 : m1 = m1 OR rb
      CASE 2 : s2 = s2 + 1 : m2 = m2 OR rb
      CASE 3 : s3 = s3 + 1 : m3 = m3 OR rb
    END SELECT
  ENDIF
  flMsk = 0
  IF s0 >= 5 THEN
    flMsk = m0
  ELSEIF s1 >= 5 THEN
    flMsk = m1
  ELSEIF s2 >= 5 THEN
    flMsk = m2
  ELSEIF s3 >= 5 THEN
    flMsk = m3
  ENDIF

  IF flMsk > 0 THEN
    stHi = straightLut(flMsk)
    IF stHi > 0 THEN EvalFast7 = 8000000 + stHi * 1000 : EXIT FUNCTION
    k1 = 0 : k2 = 0 : k3 = 0 : k4 = 0 : k5 = 0
    FOR er = 14 TO 2 STEP -1
      IF (flMsk AND bitMask(er - 2)) <> 0 THEN
        IF k1 = 0 THEN
          k1 = er
        ELSEIF k2 = 0 THEN
          k2 = er
        ELSEIF k3 = 0 THEN
          k3 = er
        ELSEIF k4 = 0 THEN
          k4 = er
        ELSE
          k5 = er : EXIT FOR
        ENDIF
      ENDIF
    NEXT er
    EvalFast7 = 5000000 + k1 * 50000 + k2 * 3000 + k3 * 200 + k4 * 14 + k5 : EXIT FUNCTION
  ENDIF

  qR = 0 : t1 = 0 : t2 = 0 : p1 = 0 : p2 = 0
  FOR er = 14 TO 2 STEP -1
    es = rCnt(er)
    IF es = 4 THEN
      qR = er
    ELSEIF es = 3 THEN
      IF t1 = 0 THEN t1 = er ELSE IF t2 = 0 THEN t2 = er
    ELSEIF es = 2 THEN
      IF p1 = 0 THEN p1 = er ELSE IF p2 = 0 THEN p2 = er
    ENDIF
  NEXT er

  IF qR > 0 THEN
    FOR er = 14 TO 2 STEP -1
      IF er <> qR AND rCnt(er) > 0 THEN EvalFast7 = 7000000 + qR * 1000 + er : EXIT FUNCTION
    NEXT er
  ENDIF

  IF t1 > 0 AND (t2 > 0 OR p1 > 0) THEN
    EvalFast7 = 6000000 + t1 * 1000 + MAX(t2, p1) : EXIT FUNCTION
  ENDIF

  stHi = straightLut(rMsk)
  IF stHi > 0 THEN EvalFast7 = 4000000 + stHi * 1000 : EXIT FUNCTION

  IF t1 > 0 THEN
    k1 = 0 : k2 = 0
    FOR er = 14 TO 2 STEP -1
      IF er <> t1 AND rCnt(er) > 0 THEN
        IF k1 = 0 THEN k1 = er ELSE k2 = er : EXIT FOR
      ENDIF
    NEXT er
    EvalFast7 = 3000000 + t1 * 1000 + k1 * 20 + k2 : EXIT FUNCTION
  ENDIF

  IF p1 > 0 AND p2 > 0 THEN
    FOR er = 14 TO 2 STEP -1
      IF er <> p1 AND er <> p2 AND rCnt(er) > 0 THEN EvalFast7 = 2000000 + p1 * 2000 + p2 * 100 + er : EXIT FUNCTION
    NEXT er
  ENDIF

  IF p1 > 0 THEN
    k1 = 0 : k2 = 0 : k3 = 0
    FOR er = 14 TO 2 STEP -1
      IF er <> p1 AND rCnt(er) > 0 THEN
        IF k1 = 0 THEN k1 = er ELSE IF k2 = 0 THEN k2 = er ELSE k3 = er : EXIT FOR
      ENDIF
    NEXT er
    EvalFast7 = 1000000 + p1 * 5000 + k1 * 200 + k2 * 15 + k3 : EXIT FUNCTION
  ENDIF

  k1 = 0 : k2 = 0 : k3 = 0 : k4 = 0 : k5 = 0
  FOR er = 14 TO 2 STEP -1
    IF rCnt(er) > 0 THEN
      IF k1 = 0 THEN k1 = er ELSE IF k2 = 0 THEN k2 = er ELSE IF k3 = 0 THEN k3 = er ELSE IF k4 = 0 THEN k4 = er ELSE k5 = er : EXIT FOR
    ENDIF
  NEXT er
  EvalFast7 = k1 * 50000 + k2 * 3000 + k3 * 200 + k4 * 14 + k5
END FUNCTION
SUB CalcDualMonteCarloEquity(eqNowInt, eqRivInt)
  LOCAL usedMask, mi, mj, sims, winsNow, tiesNow, winsRiv, tiesRiv
  LOCAL aiNowSc, plNowSc, aiRivSc, plRivSc
  LOCAL b0, b1, b2, b3, b4, curB3, curB4, p0, p1, pIdx, idx3, idx4, deadline
  LOCAL minPfScore, cA, cB, isPairOpp

  usedMask = bitMask(aiCard(0)) OR bitMask(aiCard(1))
  FOR mi = 0 TO boardCnt - 1
    usedMask = usedMask OR bitMask(board(mi))
  NEXT mi

  remCnt = 0
  FOR mi = 0 TO 51
    IF (usedMask AND bitMask(mi)) = 0 THEN
      remDeck(remCnt) = mi
      remCnt = remCnt + 1
    ENDIF
  NEXT mi

  minPfScore = 14 + (brainState(3) * 60) \ NN_SCALE
  IF pfAggressor = 0 THEN minPfScore = minPfScore + 8
  IF streetRaises > 0 THEN minPfScore = minPfScore + streetRaises * 10
  IF minPfScore > 82 THEN minPfScore = 82

  validPairCnt = 0
  FOR mi = 0 TO remCnt - 2
    cA = remDeck(mi)
    FOR mj = mi + 1 TO remCnt - 1
      cB = remDeck(mj)
      mcSeed = (mcSeed * 1664525 + 1013904223) AND 2147483647
      isPairOpp = (cardRank(cA) = cardRank(cB))
      IF pfScore52(cA, cB) >= minPfScore OR (isPairOpp AND ((mcSeed >> 16) AND 1) = 0) OR ((mcSeed >> 16) AND 7) = 0 THEN
        validP0(validPairCnt) = cA
        validP1(validPairCnt) = cB
        validPairCnt = validPairCnt + 1
      ENDIF
    NEXT mj
  NEXT mi

  IF validPairCnt = 0 THEN
    FOR mi = 0 TO remCnt - 2
      FOR mj = mi + 1 TO remCnt - 1
        validP0(validPairCnt) = remDeck(mi)
        validP1(validPairCnt) = remDeck(mj)
        validPairCnt = validPairCnt + 1
      NEXT mj
    NEXT mi
  ENDIF

  b0 = board(0) : b1 = board(1) : b2 = board(2)
  IF boardCnt >= 4 THEN curB3 = board(3) ELSE curB3 = -1
  IF boardCnt >= 5 THEN curB4 = board(4) ELSE curB4 = -1
  aiNowSc = EvalFast7(aiCard(0), aiCard(1), b0, b1, b2, curB3, curB4)

  sims = 0 : winsNow = 0 : tiesNow = 0 : winsRiv = 0 : tiesRiv = 0
  deadline = INT(TIMER) + AI_TIME_MS

  DO
    mcSeed = (mcSeed * 1664525 + 1013904223) AND 2147483647
    pIdx = (mcSeed >> 8) MOD validPairCnt
    p0 = validP0(pIdx) : p1 = validP1(pIdx)

    plNowSc = EvalFast7(p0, p1, b0, b1, b2, curB3, curB4)
    IF aiNowSc > plNowSc THEN
      winsNow = winsNow + 1
    ELSEIF aiNowSc = plNowSc THEN
      tiesNow = tiesNow + 1
    ENDIF

    b3 = curB3 : b4 = curB4
    IF boardCnt = 3 THEN
      mcSeed = (mcSeed * 1664525 + 1013904223) AND 2147483647
      idx3 = (mcSeed >> 8) MOD remCnt
      b3 = remDeck(idx3)
      DO WHILE b3 = p0 OR b3 = p1
        idx3 = idx3 + 1 : IF idx3 >= remCnt THEN idx3 = 0
        b3 = remDeck(idx3)
      LOOP

      mcSeed = (mcSeed * 1664525 + 1013904223) AND 2147483647
      idx4 = (mcSeed >> 8) MOD remCnt
      b4 = remDeck(idx4)
      DO WHILE b4 = p0 OR b4 = p1 OR b4 = b3
        idx4 = idx4 + 1 : IF idx4 >= remCnt THEN idx4 = 0
        b4 = remDeck(idx4)
      LOOP
    ELSEIF boardCnt = 4 THEN
      mcSeed = (mcSeed * 1664525 + 1013904223) AND 2147483647
      idx3 = (mcSeed >> 8) MOD remCnt
      b4 = remDeck(idx3)
      DO WHILE b4 = p0 OR b4 = p1
        idx3 = idx3 + 1 : IF idx3 >= remCnt THEN idx3 = 0
        b4 = remDeck(idx3)
      LOOP
    ENDIF

    aiRivSc = EvalFast7(aiCard(0), aiCard(1), b0, b1, b2, b3, b4)
    plRivSc = EvalFast7(p0, p1, b0, b1, b2, b3, b4)

    IF aiRivSc > plRivSc THEN
      winsRiv = winsRiv + 1
    ELSEIF aiRivSc = plRivSc THEN
      tiesRiv = tiesRiv + 1
    ENDIF

    sims = sims + 1
    IF (sims AND 31) = 0 THEN
      IF TIMER >= deadline THEN EXIT DO
    ENDIF
  LOOP

  IF sims > 0 THEN
    eqNowInt = ((winsNow * 2 + tiesNow) * NN_SCALE) \ (sims * 2)
    eqRivInt = ((winsRiv * 2 + tiesRiv) * NN_SCALE) \ (sims * 2)
  ELSE
    eqNowInt = 64
    eqRivInt = 64
  ENDIF
END SUB
FUNCTION EvalKAN(featIdx, rawVal)
  LOCAL v, idx, rem, y0, y1
  v = ClampInt(rawVal, 0, NN_SCALE)
  IF v >= NN_SCALE THEN
    EvalKAN = kanLut(featIdx, 8)
  ELSE
    idx = v >> 4
    rem = v AND 15
    y0 = kanLut(featIdx, idx)
    y1 = kanLut(featIdx, idx + 1)
    EvalKAN = y0 + ((y1 - y0) * rem) \ 16
  ENDIF
END FUNCTION

SUB UpdateProfiler(actTypeInt, betToPotInt, facedBetInt, sdStrInt)
  LOCAL isAggr, alphaI, invAlphaI
  LOCAL vpipB AS FLOAT, pfrB AS FLOAT, foldB AS FLOAT, totalObs AS FLOAT, bayesUnc AS FLOAT
  LOCAL surprise AS FLOAT, betNorm AS FLOAT, wObsF AS FLOAT, expAggr AS FLOAT
  LOCAL sizeExcess AS FLOAT, streetMult AS FLOAT, aggrRatio AS FLOAT, wObsT AS FLOAT
  LOCAL rawTight AS FLOAT, rawBluff AS FLOAT, rawFold AS FLOAT
  LOCAL tTight AS FLOAT, tBluff AS FLOAT, tFold AS FLOAT, tUnc AS FLOAT

  IF actTypeInt >= 80 THEN isAggr = 1 ELSE isAggr = 0
  betNorm = (betToPotInt * 2.0) / NN_SCALE

  IF vpipDen > 12.0 THEN vpipNum = vpipNum * 0.875 : vpipDen = vpipDen * 0.875
  IF pfrDen > 12.0 THEN pfrNum = pfrNum * 0.875 : pfrDen = pfrDen * 0.875
  IF foldDen > 12.0 THEN foldNum = foldNum * 0.875 : foldDen = foldDen * 0.875

  overbetAgg = overbetAgg * 0.88
  sdBluffBonus = sdBluffBonus * 0.85
  sdTrapBonus = sdTrapBonus * 0.85
  surprise = 0.10

  IF sdStrInt > 0 THEN
    IF pBarrels > 0 OR pfAggressor = 0 THEN
      IF sdStrInt < 32 THEN
        pfrNum = MIN(pfrDen, pfrNum + 0.65)
        sdBluffBonus = MIN(0.35, sdBluffBonus + 0.22)
        surprise = ABS(1.0 - (pfrNum / pfrDen)) * 0.80
      ELSEIF sdStrInt > 80 THEN
        pfrNum = MAX(0.1, pfrNum - 0.30)
        sdBluffBonus = MAX(0.0, sdBluffBonus - 0.15)
      ENDIF
    ELSE
      IF sdStrInt > 90 THEN
        vpipNum = MAX(0.2, vpipNum - 0.45)
        sdTrapBonus = MIN(0.30, sdTrapBonus + 0.20)
        surprise = ABS(1.0 - (vpipNum / vpipDen)) * 0.70
      ELSEIF sdStrInt < 60 THEN
        vpipNum = MIN(vpipDen, vpipNum + 0.30)
      ENDIF
    ENDIF
  ELSE
    IF street = 0 THEN
      vpipDen = vpipDen + 1.0
      IF actTypeInt > 12 THEN vpipNum = vpipNum + 1.0
      pfrDen = pfrDen + 1.0
      IF isAggr = 1 THEN pfrNum = pfrNum + 1.0
    ENDIF

    IF facedBetInt > 0 THEN
      IF actTypeInt < 12 THEN
        wObsF = ClampInt(192 - facedBetInt, 80, 176) / 128.0
        foldDen = foldDen + wObsF
        foldNum = foldNum + wObsF
      ELSE
        wObsF = ClampInt(64 + facedBetInt, 80, 176) / 128.0
        foldDen = foldDen + wObsF
      ENDIF
    ENDIF

    IF isAggr = 1 THEN
      sizeExcess = MAX(0.0, betNorm - 0.85)
      streetMult = 1.0 + street * 0.22
      overbetAgg = MIN(0.45, overbetAgg + (0.04 + sizeExcess * 0.16) * streetMult)
    ENDIF

    expAggr = 0.5 * (vpipNum / vpipDen) + 0.5 * (pfrNum / pfrDen)
    IF actTypeInt < 12 THEN
      surprise = ABS(1.0 - (foldNum / foldDen))
    ELSEIF isAggr = 1 THEN
      surprise = ABS(1.0 - expAggr)
      IF betNorm > 1.3 THEN surprise = surprise + 0.25
    ELSE
      surprise = ABS(0.5 - (vpipNum / vpipDen)) * 0.5
    ENDIF
  ENDIF

  IF surprise > 1.0 THEN surprise = 1.0

  vpipB = vpipNum / vpipDen
  pfrB = pfrNum / pfrDen
  foldB = foldNum / foldDen
  totalObs = MAX(0.0, (vpipDen - 3.0) + (foldDen - 3.0))
  bayesUnc = 3.0 / (totalObs + 3.0)

  rawTight = MIN(0.96, MAX(0.05, (1.0 - vpipB) * 0.85 + foldB * 0.15 + sdTrapBonus))
  aggrRatio = pfrB / MAX(0.20, vpipB)
  rawBluff = MIN(0.96, MAX(0.05, pfrB * 0.55 + aggrRatio * 0.20 + overbetAgg + sdBluffBonus))
  rawFold = MIN(0.96, MAX(0.05, foldB))

  wObsT = 1.0 - bayesUnc
  tTight = rawTight * wObsT + 0.50 * bayesUnc
  tBluff = rawBluff * wObsT + 0.35 * bayesUnc
  tFold = rawFold * wObsT + 0.45 * bayesUnc
  tUnc = MIN(0.95, bayesUnc + MAX(0.0, surprise - 0.55) * 0.45)

  alphaI = ClampInt(INT((0.18 + surprise * 0.62) * NN_SCALE), 22, 110)
  invAlphaI = NN_SCALE - alphaI

  oppState(0) = (oppState(0) * invAlphaI + INT(tTight * NN_SCALE) * alphaI) \ NN_SCALE
  oppState(1) = (oppState(1) * invAlphaI + INT(tBluff * NN_SCALE) * alphaI) \ NN_SCALE
  oppState(2) = (oppState(2) * invAlphaI + INT(tFold * NN_SCALE) * alphaI) \ NN_SCALE
  oppState(3) = (oppState(3) * invAlphaI + INT(tUnc * NN_SCALE) * alphaI) \ NN_SCALE
END SUB
SUB UpdateMemory(actorInt, actTypeInt, betNormInt, sdBluffInt, sdNutsInt)
  LOCAL pressure, initiative, cred, selfImg

  IF isNewHandFlag = NN_SCALE THEN
    memState(0) = 19
    memState(1) = 64
    isNewHandFlag = 0
  ENDIF

  pressure = memState(0)
  initiative = memState(1)
  cred = memState(2)
  selfImg = memState(3)

  IF actTypeInt >= 80 THEN
    pressure = MIN(123, pressure + 30 + (betNormInt * 19) \ NN_SCALE)
    IF actorInt > 64 THEN
      initiative = MIN(122, initiative + 36)
      selfImg = MIN(123, selfImg + 6)
      IF betNormInt > 64 THEN selfImg = MIN(123, selfImg + 8)
      IF sdBluffInt > 64 THEN
        selfImg = MIN(123, selfImg + 48)
      ELSEIF sdNutsInt > 64 THEN
        selfImg = MAX(10, selfImg - 48)
      ENDIF
    ELSE
      IF initiative > 83 AND street > 0 THEN cred = MAX(15, cred - 28)
      initiative = MAX(6, initiative - 38)
      IF betNormInt > 74 AND wetInt < 48 THEN cred = MAX(12, cred - 38)
      IF sdBluffInt > 64 THEN
        cred = MAX(10, cred - 54)
      ELSEIF sdNutsInt > 64 THEN
        cred = MIN(122, cred + 32)
      ENDIF
    ENDIF
  ELSE
    pressure = MAX(10, (pressure * 72) \ 100)
    initiative = 64 + ((initiative - 64) * 85) \ 100
    IF actorInt > 64 THEN selfImg = MAX(15, selfImg - 4)
  ENDIF

  memState(0) = pressure
  memState(1) = initiative
  memState(2) = cred
  memState(3) = selfImg
  wetDelta = 0
END SUB

SUB UpdateBrain
  LOCAL fStyle, fMem, toCall, effStack, bbLeftI, turboPush, safeGate, curiosity, exploit
  LOCAL tight, bluff, foldP, unc, pressure, initiative, selfImg
  LOCAL trustProf, trustMem, deception, rngTight, commitVal, probeDrive

  IF styleShock < 35 THEN fStyle = 0 ELSE fStyle = styleShock
  IF memShock < 35 THEN fMem = 0 ELSE fMem = memShock

  tight = oppState(0) : bluff = oppState(1) : foldP = oppState(2) : unc = oppState(3)
  pressure = memState(0) : initiative = memState(1) : selfImg = memState(3)

  toCall = MAX(0, pBet - aiBet)
  effStack = MIN(aiStack, pStack + toCall)
  bbLeftI = ClampInt((effStack * NN_SCALE) \ MAX(1, bbCur * 25), 0, NN_SCALE)

  trustProf = ((NN_SCALE - unc) * (NN_SCALE - (fStyle * 75) \ 100)) \ NN_SCALE
  trustProf = ClampInt(trustProf, 15, 122)

  trustMem = ClampInt(110 - (fMem * 68) \ 100, 15, 122)

  deception = (((bluff * trustProf) \ NN_SCALE) * 65) \ 100 + ((NN_SCALE - selfImg) * 30) \ 100
  deception = ClampInt(deception, 10, 118)

  rngTight = (((tight * trustProf) \ NN_SCALE) * 75) \ 100 + ((NN_SCALE - trustProf) * 25) \ 100
  rngTight = ClampInt(rngTight, 15, 118)

  turboPush = MAX(0, ((51 - bbLeftI) * 65) \ 100)
  commitVal = ((NN_SCALE - bbLeftI) * 52) \ 100 + (pressure * 32) \ 100 + turboPush
  commitVal = ClampInt(commitVal, 19, 122)

  IF momentum > -0.15 THEN safeGate = bbLeftI ELSE safeGate = 0
  curiosity = (((unc * 38) \ 100) * safeGate) \ NN_SCALE
  exploit = (((foldP * trustProf) \ NN_SCALE) * 50) \ 100 + ((NN_SCALE - initiative) * 25) \ 100
  probeDrive = ClampInt(curiosity + exploit, 6, 115)

  brainState(0) = trustProf
  brainState(1) = trustMem
  brainState(2) = deception
  brainState(3) = rngTight
  brainState(4) = commitVal
  brainState(5) = probeDrive

  styleShock = 0
  memShock = 0
END SUB
SUB CalcBoardWetness
  LOCAL wi, cTmp, rBit, kRun
  LOCAL bSuit(3), bRank(14), brMsk
  MATH SET 0, bSuit()
  MATH SET 0, bRank()
  wetInt = 0
  brMsk = 0
  FOR wi = 0 TO boardCnt - 1
    cTmp = board(wi)
    bSuit(cardSuit(cTmp)) = bSuit(cardSuit(cTmp)) + 1
    bRank(cardRank(cTmp)) = bRank(cardRank(cTmp)) + 1
    brMsk = brMsk OR cardBit(cTmp)
  NEXT wi
  IF bSuit(0) >= 3 OR bSuit(1) >= 3 OR bSuit(2) >= 3 OR bSuit(3) >= 3 THEN
    wetInt = wetInt + 58
  ELSEIF bSuit(0) = 2 OR bSuit(1) = 2 OR bSuit(2) = 2 OR bSuit(3) = 2 THEN
    wetInt = wetInt + 26
  ENDIF
  FOR wi = 2 TO 14
    IF bRank(wi) >= 2 THEN wetInt = wetInt + 32 : EXIT FOR
  NEXT wi
  FOR wi = 0 TO 9
    rBit = (brMsk >> wi) AND 15
    kRun = (rBit AND 1) + ((rBit >> 1) AND 1) + ((rBit >> 2) AND 1) + ((rBit >> 3) AND 1)
    IF kRun >= 3 THEN wetInt = wetInt + 38 : EXIT FOR
  NEXT wi
  IF wetInt > NN_SCALE THEN wetInt = NN_SCALE

  wetDelta = ClampInt(wetInt - prevWetInt, 0, 110)
  prevWetInt = wetInt
  IF wetDelta >= 38 THEN memShock = MAX(memShock, MIN(NN_SCALE, wetDelta * 2))
END SUB

SUB CalcBlockerScore
  LOCAL wi, ws, cTmp, flSuit, topBrdR, brMsk, fullMsk, rBit, kRun
  LOCAL bSuit(3)
  MATH SET 0, bSuit()
  blockerInt = 0
  topBrdR = 0
  brMsk = 0
  FOR wi = 0 TO boardCnt - 1
    cTmp = board(wi)
    bSuit(cardSuit(cTmp)) = bSuit(cardSuit(cTmp)) + 1
    IF cardRank(cTmp) > topBrdR THEN topBrdR = cardRank(cTmp)
    brMsk = brMsk OR cardBit(cTmp)
  NEXT wi

  flSuit = -1
  FOR ws = 0 TO 3
    IF bSuit(ws) >= 3 THEN flSuit = ws : EXIT FOR
  NEXT ws

  IF flSuit >= 0 THEN
    FOR wi = 0 TO 1
      cTmp = aiCard(wi)
      IF cardSuit(cTmp) = flSuit THEN
        IF cardRank(cTmp) = 14 THEN
          blockerInt = blockerInt + 95
        ELSEIF cardRank(cTmp) = 13 THEN
          blockerInt = blockerInt + 70
        ELSEIF cardRank(cTmp) >= 11 THEN
          blockerInt = blockerInt + 42
        ELSE
          blockerInt = blockerInt + 22
        ENDIF
      ENDIF
    NEXT wi
  ENDIF

  fullMsk = brMsk OR cardBit(aiCard(0)) OR cardBit(aiCard(1))
  fullMsk = (fullMsk << 1) OR ((fullMsk >> 12) AND 1)
  FOR wi = 0 TO 9
    rBit = (fullMsk >> wi) AND 31
    kRun = (rBit AND 1) + ((rBit >> 1) AND 1) + ((rBit >> 2) AND 1) + ((rBit >> 3) AND 1) + ((rBit >> 4) AND 1)
    IF kRun = 5 THEN
      IF straightLut(brMsk) = 0 THEN blockerInt = blockerInt + 64
      EXIT FOR
    ENDIF
  NEXT wi

  IF cardRank(aiCard(0)) = topBrdR OR cardRank(aiCard(1)) = topBrdR THEN
    blockerInt = blockerInt + 28
  ENDIF

  IF blockerInt > NN_SCALE THEN blockerInt = NN_SCALE
END SUB
SUB DecidePreflop(toCall, effStack, canRaise)
  LOCAL pfScore, hIdx, tight, bluff, foldP, trustProf
  LOCAL bbLeft AS FLOAT, potOdds AS FLOAT, bbIdx, nashPushV, nashCallV
  LOCAL styleShift, feShift, adjScore, openThresh, isoThresh, callThresh
  LOCAL r1, r2, s1, s2, hi, lo, isPair, isSuited, hasBlocker, isWheelAceS
  LOCAL bestAct, targetBet

  pfScore = pfScore52(aiCard(0), aiCard(1))
  hIdx = pfHandIdx52(aiCard(0), aiCard(1))
  tight = oppState(0) : bluff = oppState(1) : foldP = oppState(2)
  trustProf = brainState(0)

  bbLeft = effStack / MAX(1.0, bbCur * 1.0)
  IF pot + toCall > 0 THEN potOdds = toCall / (pot + toCall) ELSE potOdds = 0.0

  r1 = cardRank(aiCard(0)) : s1 = cardSuit(aiCard(0))
  r2 = cardRank(aiCard(1)) : s2 = cardSuit(aiCard(1))
  hi = MAX(r1, r2) : lo = MIN(r1, r2)
  IF r1 = r2 THEN isPair = 1 ELSE isPair = 0
  IF s1 = s2 THEN isSuited = 1 ELSE isSuited = 0
  IF hi >= 13 THEN hasBlocker = 1 ELSE hasBlocker = 0
  IF hi = 14 AND lo <= 5 AND isSuited = 1 THEN isWheelAceS = 1 ELSE isWheelAceS = 0

  IF toCall = 0 THEN bestAct = 1 ELSE bestAct = 0

  IF bbLeft <= 14.0 THEN
    bbIdx = ClampInt(INT(bbLeft + 0.5), 1, 14)
    nashPushV = nashPush(bbIdx, hIdx)
    nashCallV = nashCall(bbIdx, hIdx)

    IF toCall >= effStack * 0.65 THEN
      styleShift = ((bluff - tight) * trustProf * 60) \ (NN_SCALE * NN_SCALE)
      adjScore = (nashCallV * 2 + pfScore) \ 3 + styleShift
      IF adjScore >= 64 THEN bestAct = 1 ELSE bestAct = 0
    ELSEIF canRaise = 1 THEN
      feShift = ((foldP - 64) * trustProf * 105) \ (NN_SCALE * NN_SCALE)
      adjScore = (nashPushV * 2 + pfScore) \ 3 + feShift
      IF adjScore >= 64 THEN
        bestAct = 3
      ELSEIF toCall = 0 THEN
        bestAct = 1
      ELSEIF potOdds <= 0.30 AND pfScore >= 42 AND bbLeft >= 9.0 THEN
        bestAct = 1
      ELSE
        bestAct = 0
      ENDIF
    ELSE
      IF toCall = 0 OR nashCallV >= 64 THEN bestAct = 1 ELSE bestAct = 0
    ENDIF
  ELSE
    IF dealer = 1 AND streetRaises = 0 AND toCall > 0 THEN
      openThresh = 28 - ((foldP - 64) * trustProf * 14) \ (NN_SCALE * NN_SCALE)
      openThresh = openThresh + (MAX(0, 55 - foldP) * trustProf * 10) \ (NN_SCALE * NN_SCALE)
      IF pfScore >= openThresh AND canRaise = 1 THEN
        bestAct = 2
      ELSEIF pfScore >= 20 THEN
        bestAct = 1
      ELSE
        bestAct = 0
      ENDIF
    ELSEIF dealer = 0 AND streetRaises = 0 AND toCall = 0 THEN
      isoThresh = 54 - ((foldP - 64) * trustProf * 12) \ (NN_SCALE * NN_SCALE)
      IF pfScore >= isoThresh AND canRaise = 1 THEN bestAct = 2 ELSE bestAct = 1
    ELSEIF streetRaises = 1 THEN
      IF pfScore >= 95 AND bluff > 85 AND trustProf > 80 THEN
        bestAct = 1
      ELSEIF pfScore >= 76 AND canRaise = 1 THEN
        IF bbLeft <= 22.0 AND pfScore >= 88 THEN bestAct = 3 ELSE bestAct = 2
      ELSEIF hasBlocker = 1 AND pfScore >= 48 AND pfScore <= 68 AND tight > 75 AND foldP > 72 AND trustProf > 80 AND canRaise = 1 THEN
        bestAct = 2
      ELSEIF isWheelAceS = 1 AND bbLeft >= 15.0 AND bbLeft <= 20.0 AND foldP > 74 AND trustProf > 80 AND canRaise = 1 THEN
        bestAct = 3
      ELSE
        callThresh = 34 + INT(potOdds * 42) + ((tight - 64) * trustProf * 14) \ (NN_SCALE * NN_SCALE)
        IF dealer = 1 THEN callThresh = callThresh - 4
        IF isPair = 1 AND bbLeft >= 16.0 THEN callThresh = callThresh - 6
        IF pfScore >= callThresh THEN bestAct = 1 ELSE bestAct = 0
      ENDIF
    ELSE
      IF pfScore >= 88 AND canRaise = 1 THEN
        bestAct = 3
      ELSEIF pfScore >= 74 AND potOdds <= 0.34 THEN
        bestAct = 1
      ELSE
        bestAct = 0
      ENDIF
    ENDIF
  ENDIF

  IF bestAct = 0 THEN
    aiActOut = 0 : aiRaiseAmt = 0 : EXIT SUB
  ELSEIF bestAct = 1 THEN
    aiActOut = 1 : aiRaiseAmt = 0 : EXIT SUB
  ELSEIF bestAct = 2 THEN
    targetBet = MAX(INT(bbCur * 2.5), pBet + INT((pot + toCall) * 0.85))
  ELSE
    targetBet = aiBet + effStack
  ENDIF

  IF targetBet < minRaiseTo AND bestAct <> 3 THEN targetBet = minRaiseTo
  targetBet = ((targetBet + 5) \ 10) * 10
  IF targetBet > aiBet + effStack THEN targetBet = aiBet + effStack
  aiRaiseAmt = targetBet - aiBet
  IF (effStack - aiRaiseAmt) < (pot + aiRaiseAmt) \ 4 THEN aiRaiseAmt = effStack
  IF aiRaiseAmt > toCall THEN
    aiActOut = 2
  ELSE
    aiActOut = 1 : aiRaiseAmt = 0
  ENDIF
END SUB
SUB DecideAIAction
  LOCAL toCall, effStack, wi, wj, acc, gVal, targetBet, bestAct, canRaise
  LOCAL eqNowInt, eqRivInt, poInt, mdfInt, sprInt, momInt, bestVal, sizeMult AS FLOAT

  toCall = MAX(0, pBet - aiBet)
  effStack = MIN(aiStack, pStack + toCall)
  canRaise = 0
  IF effStack > toCall AND pStack > 0 THEN canRaise = 1

  IF street = 0 THEN
    DecidePreflop toCall, effStack, canRaise
    EXIT SUB
  ENDIF

  IF pot + toCall > 0 THEN poInt = (toCall * NN_SCALE) \ (pot + toCall) ELSE poInt = 0
  mdfInt = NN_SCALE - poInt
  IF pot > 0 THEN
    sprInt = MIN(NN_SCALE, (effStack * NN_SCALE) \ (pot * 10))
  ELSE
    sprInt = NN_SCALE
  ENDIF
  momInt = INT(momentum * NN_SCALE)

  CalcBlockerScore
  CalcDualMonteCarloEquity eqNowInt, eqRivInt

  postTactIn(0) = EvalKAN(0, eqNowInt)
  postTactIn(1) = EvalKAN(1, eqRivInt)
  postTactIn(2) = EvalKAN(2, blockerInt)
  postTactIn(3) = EvalKAN(3, wetInt)
  postTactIn(4) = EvalKAN(4, poInt)
  postTactIn(5) = EvalKAN(5, mdfInt)
  postTactIn(6) = sprInt
  postTactIn(7) = (street * NN_SCALE) \ 3
  IF pfAggressor = 1 THEN postTactIn(8) = NN_SCALE ELSE postTactIn(8) = 0
  postTactIn(9) = (MIN(streetRaises, 3) * NN_SCALE) \ 3
  postTactIn(10) = momInt
  IF dealer = 1 THEN postTactIn(11) = NN_SCALE ELSE postTactIn(11) = 0
  postTactIn(12) = oppState(1)
  postTactIn(13) = oppState(2)
  postTactIn(14) = memState(2)
  postTactIn(15) = brainState(2)
  postTactIn(16) = brainState(5)

  postCtxIn(0) = oppState(0)
  postCtxIn(1) = oppState(1)
  postCtxIn(2) = oppState(2)
  postCtxIn(3) = oppState(3)
  postCtxIn(4) = memState(0)
  postCtxIn(5) = memState(1)
  postCtxIn(6) = memState(2)
  postCtxIn(7) = memState(3)
  postCtxIn(8) = brainState(0)
  postCtxIn(9) = brainState(1)
  postCtxIn(10) = brainState(2)
  postCtxIn(11) = brainState(3)
  postCtxIn(12) = brainState(4)
  postCtxIn(13) = brainState(5)

  FOR wj = 0 TO 47
    acc = postBT1(wj)
    FOR wi = 0 TO 16
      acc = acc + postTactIn(wi) * postWT1(wj, wi)
    NEXT wi
    acc = ClampInt(FloorDiv(acc, NN_SCALE), 0, NN_SCALE)

    gVal = postBF(wj)
    FOR wi = 0 TO 13
      gVal = gVal + postCtxIn(wi) * postWF(wj, wi)
    NEXT wi
    gVal = ClampInt(FloorDiv(gVal, NN_SCALE), 0, NN_SCALE * 2)

    acc = MIN(NN_SCALE, (acc * gVal) \ NN_SCALE)
    postH1(wj) = acc
  NEXT wj

  FOR wj = 0 TO 23
    acc = postBT2(wj)
    FOR wi = 0 TO 47
      acc = acc + postH1(wi) * postWT2(wj, wi)
    NEXT wi
    postH2(wj) = ClampInt(FloorDiv(acc, NN_SCALE), 0, NN_SCALE)
  NEXT wj

  FOR wj = 0 TO 3
    acc = postBO(wj)
    FOR wi = 0 TO 23
      acc = acc + postH2(wi) * postWO(wj, wi)
    NEXT wi
    postOut(wj) = acc
  NEXT wj

  IF toCall = 0 THEN
    bestAct = 1 : bestVal = postOut(1)
  ELSE
    bestAct = 0 : bestVal = postOut(0)
    IF postOut(1) > bestVal THEN bestAct = 1 : bestVal = postOut(1)
  ENDIF

  IF canRaise = 1 THEN
    IF postOut(2) > bestVal THEN bestAct = 2 : bestVal = postOut(2)
    IF postOut(3) > bestVal THEN bestAct = 3 : bestVal = postOut(3)
  ENDIF

  IF bestAct = 0 THEN
    aiActOut = 0 : aiRaiseAmt = 0 : EXIT SUB
  ELSEIF bestAct = 1 THEN
    aiActOut = 1 : aiRaiseAmt = 0 : EXIT SUB
  ELSEIF bestAct = 2 THEN
    IF toCall = 0 THEN
      sizeMult = 0.45 + (wetInt / 128.0) * 0.15
      IF eqNowInt < 82 AND wetInt < 55 THEN
        sizeMult = sizeMult - (brainState(5) / 128.0) * 0.15
      ENDIF
      targetBet = INT(pot * sizeMult)
    ELSE
      targetBet = pBet * 2 + INT((pot + toCall) * 0.25)
    ENDIF
  ELSE
    sizeMult = 1.05
    IF street = 3 AND toCall = 0 AND (eqNowInt > 96 OR blockerInt > 70) THEN sizeMult = 1.30
    targetBet = pBet + INT((pot + toCall) * sizeMult)
  ENDIF

  IF targetBet < minRaiseTo AND bestAct <> 3 THEN targetBet = minRaiseTo
  targetBet = ((targetBet + 5) \ 10) * 10
  IF targetBet > aiBet + effStack THEN targetBet = aiBet + effStack
  aiRaiseAmt = targetBet - aiBet
  IF (effStack - aiRaiseAmt) < (pot + aiRaiseAmt) \ 4 THEN aiRaiseAmt = effStack
  IF aiRaiseAmt > toCall THEN
    aiActOut = 2
  ELSE
    aiActOut = 1 : aiRaiseAmt = 0
  ENDIF
END SUB
SUB DrawCard(cx, cy, cVal, faceUp)
  LOCAL cr, cs, ccol, bgCol, rStr$ LENGTH 4

  RBOX cx, cy, 36, 48, 4, ColrBright, ColrBG

  IF faceUp = 0 THEN
    RBOX cx + 3, cy + 3, 30, 42, 2, ColrDim, ColrPanel
    BOX cx + 6, cy + 6, 24, 36, 1, ColrDim
    LINE cx + 18, cy + 10, cx + 26, cy + 24, 1, ColrMid
    LINE cx + 26, cy + 24, cx + 18, cy + 38, 1, ColrMid
    LINE cx + 18, cy + 38, cx + 10, cy + 24, 1, ColrMid
    LINE cx + 10, cy + 24, cx + 18, cy + 10, 1, ColrMid
    CIRCLE cx + 18, cy + 24, 2, 1, 1, ColrBright, ColrBright
    EXIT SUB
  ENDIF

  RBOX cx + 1, cy + 1, 34, 46, 3, ColrPanel, ColrPanel
  cr = cardRank(cVal)
  cs = cardSuit(cVal)

  SELECT CASE cr
    CASE 10 : rStr$ = "10"
    CASE 11 : rStr$ = "J"
    CASE 12 : rStr$ = "Q"
    CASE 13 : rStr$ = "K"
    CASE 14 : rStr$ = "A"
    CASE ELSE : rStr$ = STR$(cr)
  END SELECT

  IF cs = 0 OR cs = 1 THEN
    ccol = ColrBright
  ELSE
    ccol = ColrErrFg
  ENDIF
  bgCol = ColrPanel

  TEXT cx + 4, cy + 4, rStr$, "LT", 1, 1, ccol, bgCol
  TEXT cx + 32, cy + 44, rStr$, "RB", 1, 1, ccol, bgCol

  DrawSuitIcon cx + 8, cy + 17, cs, ccol, 0
  DrawSuitIcon cx + 18, cy + 25, cs, ccol, 1
END SUB
SUB DrawSuitIcon(sx, sy, sId, scol, isLarge)
  IF isLarge = 0 THEN
    SELECT CASE sId
      CASE 0
        PIXEL sx, sy - 3, scol
        LINE sx - 1, sy - 2, sx + 1, sy - 2, 1, scol
        LINE sx - 2, sy - 1, sx + 2, sy - 1, 1, scol
        LINE sx - 2, sy, sx + 2, sy, 1, scol
        PIXEL sx - 1, sy + 1, scol : PIXEL sx + 1, sy + 1, scol
        LINE sx - 1, sy + 2, sx + 1, sy + 2, 1, scol
      CASE 1
        LINE sx - 1, sy - 3, sx + 1, sy - 3, 1, scol
        PIXEL sx, sy - 2, scol
        LINE sx - 2, sy - 1, sx + 2, sy - 1, 1, scol
        LINE sx - 2, sy, sx + 2, sy, 1, scol
        PIXEL sx, sy + 1, scol
        LINE sx - 1, sy + 2, sx + 1, sy + 2, 1, scol
      CASE 2
        PIXEL sx - 1, sy - 2, scol : PIXEL sx + 1, sy - 2, scol
        LINE sx - 2, sy - 1, sx + 2, sy - 1, 1, scol
        LINE sx - 2, sy, sx + 2, sy, 1, scol
        LINE sx - 1, sy + 1, sx + 1, sy + 1, 1, scol
        PIXEL sx, sy + 2, scol
      CASE 3
        PIXEL sx, sy - 3, scol
        LINE sx - 1, sy - 2, sx + 1, sy - 2, 1, scol
        LINE sx - 2, sy - 1, sx + 2, sy - 1, 1, scol
        LINE sx - 2, sy, sx + 2, sy, 1, scol
        LINE sx - 1, sy + 1, sx + 1, sy + 1, 1, scol
        PIXEL sx, sy + 2, scol
    END SELECT
  ELSE
    SELECT CASE sId
      CASE 0
        PIXEL sx, sy - 6, scol
        LINE sx - 1, sy - 5, sx + 1, sy - 5, 1, scol
        LINE sx - 2, sy - 4, sx + 2, sy - 4, 1, scol
        LINE sx - 3, sy - 3, sx + 3, sy - 3, 1, scol
        LINE sx - 4, sy - 2, sx + 4, sy - 2, 1, scol
        LINE sx - 5, sy - 1, sx + 5, sy - 1, 1, scol
        LINE sx - 5, sy, sx + 5, sy, 1, scol
        LINE sx - 5, sy + 1, sx + 5, sy + 1, 1, scol
        LINE sx - 4, sy + 2, sx - 1, sy + 2, 1, scol : LINE sx + 1, sy + 2, sx + 4, sy + 2, 1, scol
        PIXEL sx, sy + 2, scol
        LINE sx - 3, sy + 3, sx - 2, sy + 3, 1, scol : LINE sx + 2, sy + 3, sx + 3, sy + 3, 1, scol
        PIXEL sx, sy + 3, scol
        LINE sx - 1, sy + 4, sx + 1, sy + 4, 1, scol
        LINE sx - 2, sy + 5, sx + 2, sy + 5, 1, scol
        LINE sx - 3, sy + 6, sx + 3, sy + 6, 1, scol
      CASE 1
        LINE sx - 1, sy - 6, sx + 1, sy - 6, 1, scol
        LINE sx - 2, sy - 5, sx + 2, sy - 5, 1, scol
        LINE sx - 2, sy - 4, sx + 2, sy - 4, 1, scol
        LINE sx - 1, sy - 3, sx + 1, sy - 3, 1, scol
        LINE sx - 4, sy - 2, sx - 2, sy - 2, 1, scol : LINE sx + 2, sy - 2, sx + 4, sy - 2, 1, scol
        PIXEL sx, sy - 2, scol
        LINE sx - 5, sy - 1, sx + 5, sy - 1, 1, scol
        LINE sx - 5, sy, sx + 5, sy, 1, scol
        LINE sx - 5, sy + 1, sx + 5, sy + 1, 1, scol
        LINE sx - 4, sy + 2, sx - 2, sy + 2, 1, scol : LINE sx + 2, sy + 2, sx + 4, sy + 2, 1, scol
        PIXEL sx, sy + 2, scol
        PIXEL sx, sy + 3, scol
        LINE sx - 1, sy + 4, sx + 1, sy + 4, 1, scol
        LINE sx - 2, sy + 5, sx + 2, sy + 5, 1, scol
        LINE sx - 3, sy + 6, sx + 3, sy + 6, 1, scol
      CASE 2
        LINE sx - 3, sy - 5, sx - 2, sy - 5, 1, scol : LINE sx + 2, sy - 5, sx + 3, sy - 5, 1, scol
        LINE sx - 4, sy - 4, sx - 1, sy - 4, 1, scol : LINE sx + 1, sy - 4, sx + 4, sy - 4, 1, scol
        LINE sx - 5, sy - 3, sx + 5, sy - 3, 1, scol
        LINE sx - 5, sy - 2, sx + 5, sy - 2, 1, scol
        LINE sx - 5, sy - 1, sx + 5, sy - 1, 1, scol
        LINE sx - 4, sy, sx + 4, sy, 1, scol
        LINE sx - 3, sy + 1, sx + 3, sy + 1, 1, scol
        LINE sx - 2, sy + 2, sx + 2, sy + 2, 1, scol
        LINE sx - 1, sy + 3, sx + 1, sy + 3, 1, scol
        PIXEL sx, sy + 4, scol
      CASE 3
        PIXEL sx, sy - 6, scol
        LINE sx - 1, sy - 5, sx + 1, sy - 5, 1, scol
        LINE sx - 2, sy - 4, sx + 2, sy - 4, 1, scol
        LINE sx - 3, sy - 3, sx + 3, sy - 3, 1, scol
        LINE sx - 4, sy - 2, sx + 4, sy - 2, 1, scol
        LINE sx - 5, sy - 1, sx + 5, sy - 1, 1, scol
        LINE sx - 5, sy, sx + 5, sy, 1, scol
        LINE sx - 4, sy + 1, sx + 4, sy + 1, 1, scol
        LINE sx - 3, sy + 2, sx + 3, sy + 2, 1, scol
        LINE sx - 2, sy + 3, sx + 2, sy + 3, 1, scol
        LINE sx - 1, sy + 4, sx + 1, sy + 4, 1, scol
        PIXEL sx, sy + 5, scol
    END SELECT
  ENDIF
END SUB
SUB DrawStatusBar(statusMsg$)
  RBOX 6, 282, 308, 32, 5, ColrBright, ColrPanel
  TEXT 160, 298, statusMsg$, "CM", 1, 1, ColrBright, ColrPanel
END SUB

SUB DrawTable(showAI, statusMsg$, pVis, aiVis)
  LOCAL ti, tsc AS FLOAT
  CLS ColrBG
  BOX 0, 0, 320, 320, 1, ColrDim, ColrBG
  BOX 0, 0, 320, 18, 0, ColrMid, ColrMid
  TEXT 8, 9, "> PICOCALC_PKR // GAME.SYS", "LM", 1, 1, ColrBG, ColrMid
  TEXT 312, 9, "[ESC] EXIT", "RM", 1, 1, ColrBG, ColrMid

  RBOX 6, 22, 308, 56, 5, ColrDim, ColrPanel
  TEXT 14, 32, "AI_BOT", "LM", 1, 1, ColrErrFg, ColrPanel
  IF dealer = 1 THEN
    CIRCLE 72, 32, 8, 1, 1, ColrBright, ColrBG
    CIRCLE 72, 32, 6, 1, 1, ColrMid
    TEXT 72, 32, "D", "CM", 1, 1, ColrBright, ColrBG
  ENDIF
  TEXT 14, 48, "STK: $" + STR$(aiStack), "LM", 1, 1, ColrBright, ColrPanel
  IF aiBet > 0 THEN TEXT 14, 64, "BET: $" + STR$(aiBet), "LM", 1, 1, ColrMid, ColrPanel

  IF aiVis >= 1 THEN DrawCard 228, 26, aiCard(0), showAI ELSE RBOX 228, 26, 36, 48, 4, ColrDim, ColrBG
  IF aiVis >= 2 THEN DrawCard 270, 26, aiCard(1), showAI ELSE RBOX 270, 26, 36, 48, 4, ColrDim, ColrBG

  RBOX 6, 82, 308, 76, 14, ColrMid, ColrPanel
  RBOX 10, 85, 300, 70, 11, ColrDim, ColrBG
  TEXT 160, 93, "POT:$" + STR$(pot) + " [L" + STR$(blindLvl) + " " + STR$(sbCur) + "/" + STR$(bbCur) + " #" + STR$(handNum) + "]", "CM", 1, 1, ColrBright, ColrBG

  RBOX 16, 103, 36, 48, 4, ColrMid, ColrPanel
  RBOX 19, 106, 30, 42, 2, ColrDim, ColrBG
  LINE 27, 112, 41, 142, 1, ColrDim
  LINE 41, 112, 27, 142, 1, ColrDim

  FOR ti = 0 TO 4
    IF ti < boardCnt THEN
      DrawCard 64 + ti * 41, 103, board(ti), 1
    ELSE
      RBOX 64 + ti * 41, 103, 36, 48, 4, ColrDim, ColrBG
    ENDIF
  NEXT ti

  RBOX 6, 162, 308, 56, 5, ColrDim, ColrPanel
  TEXT 14, 172, "PLAYER", "LM", 1, 1, ColrBright, ColrPanel
  IF dealer = 0 THEN
    CIRCLE 72, 172, 8, 1, 1, ColrBright, ColrBG
    CIRCLE 72, 172, 6, 1, 1, ColrMid
    TEXT 72, 172, "D", "CM", 1, 1, ColrBright, ColrBG
  ENDIF
  TEXT 14, 188, "STK: $" + STR$(pStack), "LM", 1, 1, ColrBright, ColrPanel
  IF pBet > 0 THEN TEXT 14, 204, "BET: $" + STR$(pBet), "LM", 1, 1, ColrMid, ColrPanel

  IF pVis >= 1 THEN DrawCard 228, 166, pCard(0), 1 ELSE RBOX 228, 166, 36, 48, 4, ColrDim, ColrBG
  IF pVis >= 2 THEN DrawCard 270, 166, pCard(1), 1 ELSE RBOX 270, 166, 36, 48, 4, ColrDim, ColrBG

  RBOX 118, 166, 102, 28, 3, ColrDim, ColrBG
  TEXT 169, 173, "HAND", "CM", 1, 1, ColrMid, ColrBG
  IF pVis >= 2 THEN
    IF cachedBoardCnt <> boardCnt THEN
      EvalHand pCard(0), pCard(1), boardCnt, tsc, cachedHand$
      cachedBoardCnt = boardCnt
    ENDIF
    TEXT 169, 185, cachedHand$, "CM", 1, 1, ColrBright, ColrBG
  ELSE
    TEXT 169, 185, "...", "CM", 1, 1, ColrDim, ColrBG
  ENDIF

  RBOX 6, 222, 308, 56, 4, ColrDim, ColrBG
  FOR ti = 0 TO 3
    TEXT 12, 229 + ti * 12, logLine$(ti), "LT", 1, 1, ColrMid, ColrBG
  NEXT ti

  DrawStatusBar statusMsg$
END SUB

SUB DealAnim(targetX, targetY, statusMsg$, pVis, aiVis)
  LOCAL animI, cx, cy
  PlaySfx 0
  FOR animI = 1 TO 3
    cx = 16 + ((targetX - 16) * animI) \ 3
    cy = 103 + ((targetY - 103) * animI) \ 3
    DrawTable 0, statusMsg$, pVis, aiVis
    DrawCard cx, cy, 0, 0
    FRAMEBUFFER COPY F, N
    PAUSE 6
  NEXT animI
END SUB

SUB FlipCardAnim(tx, ty, cVal, statusMsg$)
  LOCAL wStep, wCur, xCur
  PlaySfx 0
  FOR wStep = 2 TO 1 STEP -1
    wCur = wStep * 12
    xCur = tx + (36 - wCur) \ 2
    DrawTable 0, statusMsg$, 2, 2
    RBOX xCur, ty, wCur, 48, 3, ColrBright, ColrPanel
    FRAMEBUFFER COPY F, N
    PAUSE 5
  NEXT wStep
  FOR wStep = 1 TO 3
    wCur = wStep * 12
    xCur = tx + (36 - wCur) \ 2
    DrawTable 0, statusMsg$, 2, 2
    IF wStep < 3 THEN
      RBOX xCur, ty, wCur, 48, 3, ColrBright, ColrPanel
    ELSE
      DrawCard tx, ty, cVal, 1
    ENDIF
    FRAMEBUFFER COPY F, N
    PAUSE 5
  NEXT wStep
END SUB
SUB PlayerTurn(finFlag)
  LOCAL callVal, canBet, keyCh$ LENGTH 8, keyCode, betVal, addVal, betMode, maxBetTo
  LOCAL facedInt, btpInt, betNormInt, actCodeInt
  IF pStack = 0 THEN EXIT SUB
  callVal = aiBet - pBet
  IF callVal < 0 THEN callVal = 0
  IF callVal > pStack THEN callVal = pStack

  IF callVal > 0 THEN
    facedInt = MIN(NN_SCALE, (callVal * NN_SCALE) \ MAX(1, pot + callVal))
  ELSE
    facedInt = 0
  ENDIF

  canBet = 0
  IF pStack > callVal AND aiStack > 0 THEN canBet = 1

  maxBetTo = MIN(pBet + pStack, aiBet + aiStack)
  betVal = minRaiseTo
  IF betVal > maxBetTo THEN betVal = maxBetTo
  betMode = 0

  IF callVal = 0 THEN
    IF canBet = 1 THEN DrawTable 0, "[C] CHECK   [R] BET", 2, 2 ELSE DrawTable 0, "[C] CHECK", 2, 2
  ELSE
    IF canBet = 1 THEN
      DrawTable 0, "[F] FOLD  [C] CALL $" + STR$(callVal) + "  [R] RAISE", 2, 2
    ELSE
      DrawTable 0, "[F] FOLD  [C] CALL $" + STR$(callVal), 2, 2
    ENDIF
  ENDIF
  FRAMEBUFFER COPY F, N

  DO
    DO : keyCh$ = INKEY$ : PAUSE 15 : LOOP WHILE keyCh$ = ""
    keyCode = ASC(keyCh$)

    IF betMode = 0 THEN
      IF keyCode = 27 THEN
        ExitGame
      ELSEIF (keyCh$ = "f" OR keyCh$ = "F") AND callVal > 0 THEN
        PlaySfx 3
        AddLog "PLAYER folds."
        styleShock = (oppState(1) * 3) \ 10
        UpdateProfiler 0, 0, facedInt, 0
        UpdateMemory 0, 0, 0, 0, 0
        UpdateBrain
        aiStack = aiStack + pot
        pot = 0
        finFlag = 2
        EXIT SUB
      ELSEIF keyCh$ = "c" OR keyCh$ = "C" OR keyCh$ = " " OR keyCode = 13 THEN
        IF callVal = 0 THEN
          PlaySfx 2
          AddLog "PLAYER checks."
          styleShock = MAX(0, oppState(1) - 83)
          UpdateProfiler 32, 0, 0, 0
          UpdateMemory 0, 42, 0, 0, 0
          UpdateBrain
        ELSE
          btpInt = MIN(NN_SCALE, (callVal * NN_SCALE) \ MAX(1, pot + callVal))
          betNormInt = MIN(NN_SCALE, (callVal * NN_SCALE) \ MAX(1, pot * 2))
          styleShock = MAX(0, oppState(1) - 83)
          UpdateProfiler 51, btpInt, facedInt, 0
          UpdateMemory 0, 42, betNormInt, 0, 0
          UpdateBrain
          PlaySfx 1
          pStack = pStack - callVal
          pBet = pBet + callVal
          pot = pot + callVal
          AddLog "PLAYER calls $" + STR$(callVal) + "."
        ENDIF
        EXIT SUB
      ELSEIF (keyCh$ = "r" OR keyCh$ = "R") AND canBet = 1 THEN
        PlaySfx 2
        betMode = 1
        DrawStatusBar "TO $" + STR$(betVal) + " [W/S]+- [ENTER] [ESC]"
        FRAMEBUFFER COPY F, N
      ENDIF
    ELSE
      IF keyCode = 27 OR keyCh$ = "f" OR keyCh$ = "F" THEN
        PlaySfx 2
        betMode = 0
        IF callVal = 0 THEN
          DrawStatusBar "[C] CHECK   [R] BET"
        ELSE
          DrawStatusBar "[F] FOLD  [C] CALL $" + STR$(callVal) + "  [R] RAISE"
        ENDIF
        FRAMEBUFFER COPY F, N
      ELSEIF keyCh$ = "s" OR keyCh$ = "S" OR keyCode = 129 THEN
        betVal = betVal - raiseStep
        IF betVal < MIN(minRaiseTo, maxBetTo) THEN betVal = MIN(minRaiseTo, maxBetTo)
        PlaySfx 2
        DrawStatusBar "TO $" + STR$(betVal) + " [W/S]+- [ENTER] [ESC]"
        FRAMEBUFFER COPY F, N
      ELSEIF keyCh$ = "w" OR keyCh$ = "W" OR keyCode = 128 THEN
        betVal = betVal + raiseStep
        IF betVal > maxBetTo THEN betVal = maxBetTo
        PlaySfx 2
        DrawStatusBar "TO $" + STR$(betVal) + " [W/S]+- [ENTER] [ESC]"
        FRAMEBUFFER COPY F, N
      ELSEIF keyCode = 13 OR keyCh$ = " " THEN
        addVal = betVal - pBet
        IF addVal > pStack THEN addVal = pStack
        btpInt = MIN(NN_SCALE, (addVal * NN_SCALE) \ MAX(1, pot + addVal))
        betNormInt = MIN(NN_SCALE, (addVal * NN_SCALE) \ MAX(1, pot * 2))
        IF betNormInt >= 74 THEN actCodeInt = NN_SCALE ELSE actCodeInt = 96

        styleShock = ClampInt(((oppState(0) - 58) * 14) \ 10 + ((64 - oppState(1)) * 6) \ 10, 0, NN_SCALE)
        IF memState(1) > 80 OR memState(2) < 60 OR betNormInt > 74 THEN
          memShock = MAX(memShock, MIN(NN_SCALE, 70 + (betNormInt \ 2)))
        ENDIF
        UpdateProfiler actCodeInt, btpInt, facedInt, 0
        UpdateMemory 0, actCodeInt, betNormInt, 0, 0
        UpdateBrain
        pStack = pStack - addVal
        pBet = pBet + addVal
        pot = pot + addVal
        raiseStep = MAX(raiseStep, pBet - aiBet)
        minRaiseTo = pBet + raiseStep
        streetRaises = streetRaises + 1
        pBarrels = pBarrels + 1
        IF street = 0 THEN pfAggressor = 0
        PlaySfx 1
        AddLog "PLAYER raises to $" + STR$(pBet) + "."
        EXIT SUB
      ENDIF
    ENDIF
  LOOP
END SUB

SUB AITurn(finFlag)
  LOCAL callVal, maxAiAdd, betNormInt, actCodeInt
  IF aiStack = 0 THEN EXIT SUB
  DrawStatusBar "AI_BOT THINKING..."
  FRAMEBUFFER COPY F, N

  callVal = pBet - aiBet
  IF callVal < 0 THEN callVal = 0
  IF callVal > aiStack THEN callVal = aiStack

  UpdateBrain

  aiActOut = 0 : aiRaiseAmt = 0
  DecideAIAction

  IF street = 0 THEN PAUSE 160

  maxAiAdd = MIN(aiStack, (pBet + pStack) - aiBet)

  IF aiActOut = 0 AND callVal > 0 THEN
    UpdateMemory NN_SCALE, 0, 0, 0, 0
    PlaySfx 3
    AddLog "AI_BOT folds."
    pStack = pStack + pot
    pot = 0
    finFlag = 2
  ELSEIF aiActOut = 2 AND aiRaiseAmt > callVal AND maxAiAdd > callVal THEN
    IF aiRaiseAmt > maxAiAdd THEN aiRaiseAmt = maxAiAdd
    betNormInt = MIN(NN_SCALE, (aiRaiseAmt * NN_SCALE) \ MAX(1, pot * 2))
    IF betNormInt >= 74 THEN actCodeInt = NN_SCALE ELSE actCodeInt = 96
    aiStack = aiStack - aiRaiseAmt
    aiBet = aiBet + aiRaiseAmt
    pot = pot + aiRaiseAmt
    raiseStep = MAX(raiseStep, aiBet - pBet)
    minRaiseTo = aiBet + raiseStep
    streetRaises = streetRaises + 1
    aiBarrels = aiBarrels + 1
    UpdateMemory NN_SCALE, actCodeInt, betNormInt, 0, 0
    IF street = 0 THEN pfAggressor = 1
    PlaySfx 1
    AddLog "AI_BOT raises to $" + STR$(aiBet) + "."
  ELSE
    betNormInt = MIN(NN_SCALE, (callVal * NN_SCALE) \ MAX(1, pot * 2))
    UpdateMemory NN_SCALE, 42, betNormInt, 0, 0
    IF callVal = 0 THEN
      PlaySfx 2
      AddLog "AI_BOT checks."
    ELSE
      PlaySfx 1
      aiStack = aiStack - callVal
      aiBet = aiBet + callVal
      pot = pot + callVal
      AddLog "AI_BOT calls $" + STR$(callVal) + "."
    ENDIF
  ENDIF
END SUB
SUB RunBettingRound(stFlag)
  LOCAL movesCnt, diffBet
  IF pStack = 0 AND aiStack = 0 THEN EXIT SUB
  IF pStack = 0 AND aiBet >= pBet THEN EXIT SUB
  IF aiStack = 0 AND pBet >= aiBet THEN EXIT SUB

  movesCnt = 0

  DO
    IF curTurn = 0 THEN
      PlayerTurn stFlag
      IF stFlag = 2 THEN EXIT SUB
      curTurn = 1
    ELSE
      AITurn stFlag
      IF stFlag = 2 THEN EXIT SUB
      curTurn = 0
    ENDIF

    movesCnt = movesCnt + 1

    IF pBet = aiBet AND movesCnt >= 2 THEN EXIT DO
    IF pStack = 0 AND aiBet >= pBet THEN EXIT DO
    IF aiStack = 0 AND pBet >= aiBet THEN EXIT DO
  LOOP

  IF pBet > aiBet THEN
    diffBet = pBet - aiBet
    pStack = pStack + diffBet
    pot = pot - diffBet
    pBet = aiBet
  ELSEIF aiBet > pBet THEN
    diffBet = aiBet - pBet
    aiStack = aiStack + diffBet
    pot = pot - diffBet
    aiBet = pBet
  ENDIF
END SUB

SUB WaitHandEnd
  LOCAL codeKey, keyPress$ LENGTH 8
  DO
    keyPress$ = INKEY$
    IF keyPress$ <> "" THEN
      codeKey = ASC(keyPress$)
      IF codeKey = 27 THEN ExitGame
      IF keyPress$ = " " OR codeKey = 13 THEN EXIT DO
    ENDIF
    PAUSE 15
  LOOP
  dealer = 1 - dealer
END SUB

SUB UpdateBlindLevel
  LOCAL newLvl
  newLvl = ((handNum - 1) \ HANDS_PER_LVL) + 1
  IF newLvl > 7 THEN newLvl = 7
  IF newLvl <> blindLvl THEN
    blindLvl = newLvl
    SELECT CASE blindLvl
      CASE 1 : sbCur = 10  : bbCur = 20
      CASE 2 : sbCur = 15  : bbCur = 30
      CASE 3 : sbCur = 25  : bbCur = 50
      CASE 4 : sbCur = 40  : bbCur = 80
      CASE 5 : sbCur = 60  : bbCur = 120
      CASE 6 : sbCur = 100 : bbCur = 200
      CASE 7 : sbCur = 150 : bbCur = 300
    END SELECT
    IF handNum > 1 THEN
      PlaySfx 1
      AddLog "*** BLINDS UP: $" + STR$(sbCur) + "/$" + STR$(bbCur) + " (LVL " + STR$(blindLvl) + ") ***"
    ENDIF
  ENDIF
END SUB

SUB PlayHand
  LOCAL stFlag, bi, newC, startAiStack, sdStrInt, aiStrInt, sdBluffInt, sdNutsInt
  LOCAL nameP$ LENGTH 20, nameAi$ LENGTH 20, scoreP AS FLOAT, scoreAi AS FLOAT
  LOCAL handDelta AS FLOAT

  startAiStack = aiStack
  handNum = handNum + 1
  UpdateBlindLevel
  ShuffleDeck
  boardCnt = 0
  cachedBoardCnt = -1
  pBet = 0 : aiBet = 0 : pot = 0
  street = 0
  raiseStep = bbCur
  minRaiseTo = bbCur * 2
  pfAggressor = -1
  streetRaises = 0
  styleShock = 0
  memShock = 0
  aiBarrels = 0
  pBarrels = 0
  prevWetInt = 15
  wetInt = 15
  wetDelta = 0
  isNewHandFlag = NN_SCALE
  memState(0) = 19
  memState(1) = 64
  memState(2) = MIN(115, memState(2) + 10)
  memState(3) = 64 + ((memState(3) - 64) * 92) \ 100

  IF dealer = 0 THEN
    pBet = MIN(sbCur, pStack) : pStack = pStack - pBet
    aiBet = MIN(bbCur, aiStack) : aiStack = aiStack - aiBet
    AddLog "Hand #" + STR$(handNum) + ": PLAYER SB $" + STR$(pBet) + ", AI BB $" + STR$(aiBet)
    curTurn = 0
  ELSE
    aiBet = MIN(sbCur, aiStack) : aiStack = aiStack - aiBet
    pBet = MIN(bbCur, pStack)   : pStack = pStack - pBet
    AddLog "Hand #" + STR$(handNum) + ": AI SB $" + STR$(aiBet) + ", PLAYER BB $" + STR$(pBet)
    curTurn = 1
  ENDIF
  pot = pBet + aiBet
  PlaySfx 1

  DrawTable 0, "DEALING CARDS...", 0, 0
  FRAMEBUFFER COPY F, N

  pCard(0) = TakeCard()
  DealAnim 228, 166, "DEALING CARDS...", 0, 0
  aiCard(0) = TakeCard()
  DealAnim 228, 26, "DEALING CARDS...", 1, 0
  pCard(1) = TakeCard()
  DealAnim 270, 166, "DEALING CARDS...", 1, 1
  aiCard(1) = TakeCard()
  DealAnim 270, 26, "DEALING CARDS...", 2, 1

  DrawTable 0, "PREFLOP", 2, 2
  FRAMEBUFFER COPY F, N

  stFlag = 0
  RunBettingRound stFlag

  IF stFlag <> 2 THEN
    street = 1
    pBet = 0 : aiBet = 0 : raiseStep = bbCur : minRaiseTo = bbCur : streetRaises = 0
    curTurn = 1 - dealer
    AddLog "--- FLOP ---"
    FOR bi = 0 TO 2
      DealAnim 64 + bi * 41, 103, "DEALING FLOP...", 2, 2
      newC = TakeCard()
      FlipCardAnim 64 + bi * 41, 103, newC, "DEALING FLOP..."
      board(bi) = newC
      boardCnt = bi + 1
    NEXT bi
    CalcBoardWetness
    RunBettingRound stFlag
  ENDIF

  IF stFlag <> 2 THEN
    street = 2
    pBet = 0 : aiBet = 0 : raiseStep = bbCur : minRaiseTo = bbCur : streetRaises = 0
    curTurn = 1 - dealer
    AddLog "--- TURN ---"
    DealAnim 64 + 3 * 41, 103, "DEALING TURN...", 2, 2
    newC = TakeCard()
    FlipCardAnim 64 + 3 * 41, 103, newC, "DEALING TURN..."
    board(3) = newC
    boardCnt = 4
    CalcBoardWetness
    RunBettingRound stFlag
  ENDIF

  IF stFlag <> 2 THEN
    street = 3
    pBet = 0 : aiBet = 0 : raiseStep = bbCur : minRaiseTo = bbCur : streetRaises = 0
    curTurn = 1 - dealer
    AddLog "--- RIVER ---"
    DealAnim 64 + 4 * 41, 103, "DEALING RIVER...", 2, 2
    newC = TakeCard()
    FlipCardAnim 64 + 4 * 41, 103, newC, "DEALING RIVER..."
    board(4) = newC
    boardCnt = 5
    CalcBoardWetness
    RunBettingRound stFlag
  ENDIF

  IF stFlag = 2 THEN
    DrawTable 0, "HAND COMPLETE. [SPACE] FOR NEXT", 2, 2
    FRAMEBUFFER COPY F, N
    handDelta = (aiStack - startAiStack) / (bbCur * 10.0)
    momentum = MIN(1.0, MAX(-1.0, momentum * 0.65 + handDelta * 0.35))
    WaitHandEnd
    EXIT SUB
  ENDIF

  EvalHand pCard(0), pCard(1), 5, scoreP, nameP$
  EvalHand aiCard(0), aiCard(1), 5, scoreAi, nameAi$

  sdStrInt = ClampInt(INT(scoreP / 55000.0), 1, NN_SCALE)
  aiStrInt = ClampInt(INT(scoreAi / 55000.0), 0, NN_SCALE)
  UpdateProfiler 64, 0, 0, sdStrInt

  IF pBarrels >= 2 THEN
    sdBluffInt = 0 : sdNutsInt = 0
    IF sdStrInt < 35 THEN sdBluffInt = NN_SCALE
    IF sdStrInt > 65 THEN sdNutsInt = NN_SCALE
    UpdateMemory 0, 96, 64, sdBluffInt, sdNutsInt
  ENDIF

  sdBluffInt = 0 : sdNutsInt = 0
  IF aiBarrels >= 2 AND aiStrInt < 35 AND scoreP > scoreAi THEN
    sdBluffInt = NN_SCALE
  ELSEIF aiBarrels >= 2 AND aiStrInt > 65 THEN
    sdNutsInt = NN_SCALE
  ENDIF
  UpdateMemory NN_SCALE, 96, 64, sdBluffInt, sdNutsInt
  UpdateBrain

  IF scoreP > scoreAi THEN
    pStack = pStack + pot
    PlaySfx 4
    AddLog "SHOWDOWN: PLAYER wins $" + STR$(pot) + " (" + nameP$ + ")"
    DrawTable 1, "WIN $" + STR$(pot) + " (" + nameP$ + ") [SPACE]", 2, 2
  ELSEIF scoreAi > scoreP THEN
    aiStack = aiStack + pot
    PlaySfx 5
    AddLog "SHOWDOWN: AI wins $" + STR$(pot) + " (" + nameAi$ + ")"
    DrawTable 1, "AI WINS $" + STR$(pot) + " (" + nameAi$ + ") [SPACE]", 2, 2
  ELSE
    pStack = pStack + pot \ 2
    aiStack = aiStack + (pot - pot \ 2)
    PlaySfx 2
    AddLog "SHOWDOWN: SPLIT POT (" + nameP$ + ")"
    DrawTable 1, "SPLIT (" + nameP$ + ") [SPACE]", 2, 2
  ENDIF
  FRAMEBUFFER COPY F, N
  pot = 0
  handDelta = (aiStack - startAiStack) / (bbCur * 10.0)
  momentum = MIN(1.0, MAX(-1.0, momentum * 0.65 + handDelta * 0.35))
  WaitHandEnd
END SUB

DO
  pStack = START_STACK
  aiStack = START_STACK
  dealer = 0
  handNum = 0
  blindLvl = 0
  sbCur = 10
  bbCur = 20

  vpipNum = 1.5 : vpipDen = 3.0
  pfrNum = 0.8  : pfrDen = 3.0
  foldNum = 1.5 : foldDen = 3.0
  overbetAgg = 0.0 : sdBluffBonus = 0.0 : sdTrapBonus = 0.0

  oppState(0) = 64
  oppState(1) = 45
  oppState(2) = 58
  oppState(3) = 122
  memState(0) = 19
  memState(1) = 64
  memState(2) = 102
  memState(3) = 64
  brainState(0) = 90
  brainState(1) = 109
  brainState(2) = 50
  brainState(3) = 64
  brainState(4) = 64
  brainState(5) = 80
  momentum = 0.0
  logLine$(0) = "WELCOME TO PICOCALC HOLD'EM"
  logLine$(1) = "TOURNAMENT MODE (LVL UP: " + STR$(HANDS_PER_LVL) + " HANDS)"
  logLine$(2) = "START BLINDS: $" + STR$(sbCur) + "/$" + STR$(bbCur)
  logLine$(3) = ""

  DO WHILE pStack > 0 AND aiStack > 0
    PlayHand
  LOOP

  CLS ColrBG
  RBOX 24, 96, 272, 110, 6, ColrBright, ColrPanel
  IF pStack > 0 THEN
    PlaySfx 4
    TEXT 160, 125, ":: MATCH VICTORY ::", "CM", 1, 1, ColrBright, ColrPanel
    TEXT 160, 150, "AI_BOT BUSTED!", "CM", 1, 1, ColrMid, ColrPanel
  ELSE
    PlaySfx 5
    TEXT 160, 125, ":: BANKRUPT ::", "CM", 1, 1, ColrErrFg, ColrPanel
    TEXT 160, 150, "AI_BOT TOOK ALL CHIPS", "CM", 1, 1, ColrMid, ColrPanel
  ENDIF
  TEXT 160, 180, "[SPACE] NEW MATCH   [ESC] EXIT", "CM", 1, 1, ColrBright, ColrPanel
  FRAMEBUFFER COPY F, N

  DO
    endK$ = INKEY$
    IF endK$ <> "" THEN
      endAsc = ASC(endK$)
      IF endAsc = 27 THEN ExitGame
      IF endK$ = " " OR endAsc = 13 THEN EXIT DO
    ENDIF
    PAUSE 15
  LOOP
LOOP

PreflopData:
DATA 99, 68, 66, 64, 63, 60, 58, 56, 55, 54, 53, 52, 50, 65, 94, 61, 60, 58, 55, 52, 51, 49, 48, 46, 45, 43, 63, 58, 90, 56, 55, 51, 48, 45, 44, 43, 41, 40, 38, 61, 56, 52, 86, 51, 48, 45
DATA 42, 39, 38, 36, 35, 34, 60, 55, 51, 48, 82, 45, 42, 40, 36, 33, 32, 31, 29, 56, 52, 48, 44, 41, 77, 40, 37, 34, 31, 28, 27, 25, 55, 48, 44, 41, 38, 35, 72, 34, 32, 29, 26, 23, 22, 53
DATA 47, 41, 38, 35, 32, 30, 67, 30, 27, 24, 21, 18, 51, 45, 40, 34, 31, 29, 26, 25, 62, 26, 23, 20, 17, 51, 43, 38, 33, 28, 26, 23, 22, 21, 57, 23, 20, 17, 49, 42, 36, 31, 27, 22, 20, 18
DATA 18, 18, 52, 18, 15, 48, 40, 35, 30, 25, 21, 17, 15, 14, 14, 12, 46, 14, 46, 39, 34, 29, 24, 20, 16, 12, 11, 11, 9, 8, 41

NashPushData:
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 0, 128, 128, 128, 128, 128, 128, 0, 0, 0, 0, 0, 128, 0, 128, 128, 128, 128, 128, 128, 0, 0, 0, 0, 0, 0, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 0, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 0, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 0, 0, 128, 128, 128, 128, 128, 128, 128, 0, 0, 128, 128, 0, 0, 128, 128, 128, 128, 128, 0, 0, 0, 0, 0, 128, 0, 0, 128, 128, 128, 128, 128, 0, 0, 0, 0, 0, 0, 128, 0, 128, 128
DATA 128, 128, 128, 0, 0, 0, 0, 0, 0, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 0, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 0, 0, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 0, 0, 128, 128, 128, 128, 128, 0, 0, 0, 0, 128, 128, 128, 0, 128, 128, 128, 128, 0, 0, 0, 0, 0, 0, 128, 101, 0, 128, 128, 128, 128, 0
DATA 0, 0, 0, 0, 0, 0, 128, 0, 128, 128, 128, 128, 0, 0, 0, 0, 0, 0, 0, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 0, 0, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 0, 0, 128, 128, 128, 128, 128, 0, 128, 128, 128, 128, 128, 128, 0, 128, 128, 128, 128, 0, 0, 0, 0, 45, 128, 128, 128, 0, 128, 128, 128, 128, 0, 0, 0, 0, 0, 0
DATA 128, 128, 0, 128, 128, 128, 0, 0, 0, 0, 0, 0, 0, 0, 128, 0, 128, 128, 128, 0, 0, 0, 0, 0, 0, 0, 0, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 0, 0
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 0, 0, 128, 128, 128, 128, 0, 0, 0, 128, 128, 128, 128, 128, 0, 128, 128, 128, 0, 0, 0, 0, 0, 128, 128, 128, 128, 128, 128, 128
DATA 128, 0, 0, 0, 0, 0, 0, 0, 128, 128, 0, 128, 128, 128, 0, 0, 0, 0, 0, 0, 0, 0, 128, 0, 128, 128, 128, 0, 0, 0, 0, 0, 0, 0, 0, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 0, 0, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 0, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 0, 0, 128, 128, 128, 0, 0, 0, 0, 128, 128, 128, 128, 128, 0, 128, 128, 128, 0, 0, 0, 0, 0, 128, 128, 128
DATA 128, 128, 128, 128, 128, 0, 0, 0, 0, 0, 0, 0, 128, 128, 0, 128, 128, 128, 0, 0, 0, 0, 0, 0, 0, 0, 128, 0, 128, 128, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 0, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 0, 0, 0, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 0, 0, 128, 128, 128, 70, 28, 128, 128, 128, 128, 128, 128, 0, 0, 128, 128, 128, 0, 0, 0, 0, 128, 128, 128, 128, 128, 0, 128, 128, 128, 0, 0, 0, 0, 0, 128
DATA 128, 128, 128, 128, 128, 128, 0, 0, 0, 0, 0, 0, 0, 0, 128, 128, 0, 128, 128, 0, 0, 0, 0, 0, 0, 0, 0, 0, 128, 0, 128, 128, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 78, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 126, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 0, 0, 0, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 0, 0, 128, 128, 128, 0, 128, 128, 128, 128, 128, 128, 128, 0, 0, 128, 128, 128, 0, 0, 0, 0, 128, 128, 128, 128, 128, 0, 128, 128, 0, 0, 0, 0, 0, 0, 0
DATA 128, 128, 128, 0, 128, 128, 0, 0, 0, 0, 0, 0, 0, 0, 128, 128, 0, 128, 128, 0, 0, 0, 0, 0, 0, 0, 0, 0, 128, 0, 128, 128, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 0, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 0, 0, 0, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 0, 0, 128, 128, 0, 0, 0, 127, 128, 128, 128, 128, 128, 0, 0, 128, 128, 0, 0, 0, 0, 0, 128, 128, 128, 128, 128, 0, 128, 128, 0, 0, 0, 0, 0, 0, 0, 128
DATA 128, 128, 0, 128, 128, 0, 0, 0, 0, 0, 0, 0, 0, 128, 128, 0, 128, 128, 0, 0, 0, 0, 0, 0, 0, 0, 0, 128, 0, 128, 128, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 0, 0, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 0, 0, 0, 128, 128, 128, 95, 128, 128
DATA 128, 128, 128, 128, 128, 0, 0, 128, 128, 0, 0, 0, 0, 128, 128, 128, 128, 128, 0, 0, 128, 128, 0, 0, 0, 0, 0, 128, 128, 128, 128, 126, 0, 128, 128, 0, 0, 0, 0, 0, 0, 0, 128, 128, 128, 0
DATA 128, 128, 0, 0, 0, 0, 0, 0, 0, 0, 128, 128, 0, 128, 58, 0, 0, 0, 0, 0, 0, 0, 0, 0, 128, 0, 128, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 0, 0, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128, 0, 0, 0, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 0, 0, 0, 128, 128, 128, 0, 0, 128, 128, 128, 128, 128, 128
DATA 0, 0, 128, 128, 0, 0, 0, 0, 128, 128, 128, 128, 128, 0, 0, 128, 128, 0, 0, 0, 0, 0, 128, 128, 128, 128, 128, 0, 128, 128, 0, 0, 0, 0, 0, 0, 0, 128, 128, 128, 0, 128, 0, 0, 0, 0, 0, 0, 0
DATA 0, 0, 128, 128, 0, 128, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 128, 0, 128, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 0, 0, 0, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 0, 0, 0, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 0, 0, 0, 128, 128, 0, 0, 37, 128, 128, 128, 128, 128, 0, 0, 0, 128, 128, 0, 0, 0, 101, 128
DATA 128, 128, 128, 128, 0, 0, 128, 128, 0, 0, 0, 0, 0, 128, 128, 128, 128, 0, 0, 128, 0, 0, 0, 0, 0, 0, 0, 0, 128, 128, 128, 0, 128, 0, 0, 0, 0, 0, 0, 0, 0, 0, 128, 128, 0, 128, 0, 0, 0, 0
DATA 0, 0, 0, 0, 0, 0, 128, 0, 128, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 0, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 0, 0, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128, 0, 0
DATA 0, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 0, 0, 0, 128, 128, 0, 0, 128, 128, 128, 128, 128, 128, 0, 0, 0, 128, 128, 0, 0, 0, 0, 128, 128, 128, 128, 128, 0, 0, 128, 128, 0
DATA 0, 0, 0, 0, 128, 128, 128, 128, 0, 0, 128, 0, 0, 0, 0, 0, 0, 0, 0, 128, 128, 128, 0, 128, 0, 0, 0, 0, 0, 0, 0, 0, 0, 128, 0, 0, 128, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 128, 0, 128, 0, 0, 0
DATA 0, 0, 0, 0, 0, 0, 0, 0, 128

NashCallData:
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 0, 0, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 0, 0, 0, 0, 0, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 0
DATA 0, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 0, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 0, 0, 128, 128, 128, 128, 0, 0, 0, 0, 0, 128, 128, 40, 0, 128, 128
DATA 128, 128, 0, 0, 0, 0, 0, 0, 128, 0, 0, 128, 128, 128, 128, 0, 0, 0, 0, 0, 0, 0, 128, 0, 128, 128, 128, 128, 0, 0, 0, 0, 0, 0, 0, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 0, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128, 1, 0, 0, 0, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 0, 0, 0, 0, 128, 128, 128, 128, 128, 128, 0, 128, 128, 0, 0, 0, 0, 128, 128, 128, 128, 0, 0, 0, 0, 128, 0, 0, 0, 0, 128, 128, 128, 57, 0, 0, 0, 0, 0, 128, 0, 0, 0, 128, 128, 128, 0
DATA 0, 0, 0, 0, 0, 0, 128, 0, 0, 128, 128, 128, 0, 0, 0, 0, 0, 0, 0, 0, 128, 0, 128, 128, 128, 0, 0, 0, 0, 0, 0, 0, 0, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 0, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128, 0, 0, 0, 0, 128, 128, 128, 128, 128, 128, 128, 128, 0, 0, 0, 0, 0, 128, 128, 128, 128, 128, 128, 128, 128, 0, 0, 0, 0, 0, 128
DATA 128, 128, 128, 0, 0, 0, 128, 0, 0, 0, 0, 0, 128, 128, 128, 0, 0, 0, 0, 0, 128, 0, 0, 0, 0, 128, 128, 128, 0, 0, 0, 0, 0, 0, 128, 0, 0, 0, 128, 128, 128, 0, 0, 0, 0, 0, 0, 0, 128, 0, 0
DATA 128, 128, 0, 0, 0, 0, 0, 0, 0, 0, 0, 128, 0, 128, 128, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 0, 0, 0, 0, 128, 128, 128, 128, 128, 128
DATA 128, 128, 0, 0, 0, 0, 0, 128, 128, 128, 128, 128, 128, 128, 128, 0, 0, 0, 0, 0, 128, 128, 128, 128, 0, 0, 128, 0, 0, 0, 0, 0, 0, 128, 128, 128, 0, 0, 0, 0, 128, 0, 0, 0, 0, 0, 128, 128
DATA 128, 0, 0, 0, 0, 0, 128, 0, 0, 0, 0, 128, 128, 0, 0, 0, 0, 0, 0, 0, 128, 0, 0, 0, 128, 128, 0, 0, 0, 0, 0, 0, 0, 0, 128, 0, 0, 128, 128, 0, 0, 0, 0, 0, 0, 0, 0, 0, 128, 0, 128, 128, 0
DATA 0, 0, 0, 0, 0, 0, 0, 0, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 0, 0, 128, 128, 128, 128, 128, 128, 128, 128, 0, 0, 0, 0, 0, 128, 128, 128, 128, 128, 128, 128, 5, 0, 0, 0, 0, 0, 128, 128, 128, 128, 128, 128, 128, 0, 0
DATA 0, 0, 0, 0, 128, 128, 128, 0, 0, 0, 128, 0, 0, 0, 0, 0, 0, 128, 128, 99, 0, 0, 0, 0, 128, 0, 0, 0, 0, 0, 128, 128, 0, 0, 0, 0, 0, 0, 128, 0, 0, 0, 0, 128, 128, 0, 0, 0, 0, 0, 0, 0, 128
DATA 0, 0, 0, 128, 128, 0, 0, 0, 0, 0, 0, 0, 0, 128, 0, 0, 128, 128, 0, 0, 0, 0, 0, 0, 0, 0, 0, 128, 0, 128, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 0, 0, 0, 128, 128, 128, 128, 128, 128, 128, 0, 0
DATA 0, 0, 0, 0, 128, 128, 128, 128, 128, 128, 128, 0, 0, 0, 0, 0, 0, 128, 128, 128, 128, 0, 128, 0, 0, 0, 0, 0, 0, 0, 128, 128, 128, 0, 0, 0, 128, 0, 0, 0, 0, 0, 0, 128, 128, 0, 0, 0, 0, 0
DATA 128, 0, 0, 0, 0, 0, 128, 128, 0, 0, 0, 0, 0, 0, 128, 0, 0, 0, 0, 128, 128, 0, 0, 0, 0, 0, 0, 0, 128, 0, 0, 0, 128, 38, 0, 0, 0, 0, 0, 0, 0, 0, 128, 0, 0, 128, 0, 0, 0, 0, 0, 0, 0, 0, 0
DATA 0, 128, 0, 128, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 0, 0, 0, 0, 0, 128, 128, 128, 128, 128, 128, 128, 0, 0, 0, 0, 0, 0, 128, 128, 128, 128, 128, 128, 0, 0, 0, 0, 0, 0, 0, 128, 128, 128, 126, 0, 128
DATA 0, 0, 0, 0, 0, 0, 0, 128, 128, 0, 0, 0, 0, 128, 0, 0, 0, 0, 0, 0, 128, 128, 0, 0, 0, 0, 0, 128, 0, 0, 0, 0, 0, 128, 128, 0, 0, 0, 0, 0, 0, 128, 0, 0, 0, 0, 128, 0, 0, 0, 0, 0, 0, 0, 0
DATA 128, 0, 0, 0, 128, 0, 0, 0, 0, 0, 0, 0, 0, 0, 128, 0, 0, 128, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 128, 0, 128, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 91, 0, 128, 128, 128, 128, 128, 128, 128, 0, 0, 0, 0, 0, 0, 128, 128, 128, 128, 128, 128, 0, 0, 0, 0, 0
DATA 0, 0, 128, 128, 128, 128, 128, 128, 0, 0, 0, 0, 0, 0, 0, 128, 128, 128, 0, 0, 128, 0, 0, 0, 0, 0, 0, 0, 128, 128, 0, 0, 0, 0, 128, 0, 0, 0, 0, 0, 0, 128, 128, 0, 0, 0, 0, 0, 128, 0, 0
DATA 0, 0, 0, 128, 84, 0, 0, 0, 0, 0, 0, 128, 0, 0, 0, 0, 128, 0, 0, 0, 0, 0, 0, 0, 0, 128, 0, 0, 0, 128, 0, 0, 0, 0, 0, 0, 0, 0, 0, 128, 0, 0, 128, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 128, 0, 128
DATA 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 0, 0, 0, 128, 128, 128, 128, 128
DATA 128, 128, 0, 0, 0, 0, 0, 0, 128, 128, 128, 128, 128, 128, 0, 0, 0, 0, 0, 0, 0, 128, 128, 128, 128, 128, 0, 0, 0, 0, 0, 0, 0, 0, 128, 128, 0, 0, 0, 128, 0, 0, 0, 0, 0, 0, 0, 128, 128, 0
DATA 0, 0, 0, 128, 0, 0, 0, 0, 0, 0, 128, 128, 0, 0, 0, 0, 0, 128, 0, 0, 0, 0, 0, 128, 0, 0, 0, 0, 0, 0, 0, 128, 0, 0, 0, 0, 128, 0, 0, 0, 0, 0, 0, 0, 0, 128, 0, 0, 0, 128, 0, 0, 0, 0, 0, 0
DATA 0, 0, 0, 128, 0, 0, 128, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 128, 0, 128, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 0, 0, 0, 0, 128, 128, 128, 128, 128, 128, 0, 0, 0, 0, 0, 0, 0, 128, 128, 128, 128, 128, 128, 0, 0, 0, 0, 0, 0, 0, 128, 128, 128, 47, 128, 0, 0, 0, 0, 0, 0
DATA 0, 0, 128, 128, 0, 0, 0, 128, 0, 0, 0, 0, 0, 0, 0, 128, 128, 0, 0, 0, 0, 128, 0, 0, 0, 0, 0, 0, 128, 0, 0, 0, 0, 0, 0, 128, 0, 0, 0, 0, 0, 128, 0, 0, 0, 0, 0, 0, 0, 128, 0, 0, 0, 0, 128
DATA 0, 0, 0, 0, 0, 0, 0, 0, 128, 0, 0, 0, 128, 0, 0, 0, 0, 0, 0, 0, 0, 0, 128, 0, 0, 128, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 128, 0, 128, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 128, 128, 128, 128, 128
DATA 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 128, 0, 0, 0, 0, 128, 128, 128, 128, 128, 128, 0, 0, 0, 0, 0, 0, 0, 128, 128, 128, 128, 128, 0, 0, 0
DATA 0, 0, 0, 0, 0, 128, 128, 128, 0, 128, 0, 0, 0, 0, 0, 0, 0, 0, 128, 128, 0, 0, 0, 128, 0, 0, 0, 0, 0, 0, 0, 128, 0, 0, 0, 0, 0, 128, 0, 0, 0, 0, 0, 0, 128, 0, 0, 0, 0, 0, 0, 128, 0, 0, 0
DATA 0, 0, 128, 0, 0, 0, 0, 0, 0, 0, 128, 0, 0, 0, 0, 128, 0, 0, 0, 0, 0, 0, 0, 0, 128, 0, 0, 0, 128, 0, 0, 0, 0, 0, 0, 0, 0, 0, 128, 0, 0, 128, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 128, 0, 128, 0
DATA 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 128

PostflopNNData:
DATA 0, 0, 33, 85, 89, 84, 100, 128, 128, 0, 0, 13, 68, 81, 97, 128, 128, 128, 18, 21, 25, 28, 32, 35, 37, 40, 44, 3, 6, 11, 19, 29, 37, 43, 49, 55, 0, 13, 46, 81, 105, 128, 128, 128, 128
DATA 82, 83, 85, 87, 90, 92, 99, 104, 108
DATA 19, -1, -30, -24, -22, 25, -16, 9, 38, 3, -3, -18, 132, -6, 21, -53, 33, 30, -21, -81, 11, 1, -150, 21, -8, -18, -11, 2, 14, 6, -28, 81, -32, -11, 24, 16, 17, -40, 29, -59, 85, 17, -50
DATA 6, 42, 28, -55, 38, -14, -26, 4, -16, 52, -31, -6, -44, -22, -3, 5, -6, 156, -55, -20, 10, -149, 185, -42, 46, -77, 10, 30, 77, 10, -28, 56, -19, -20, 24, 12, 36, -9, 13, 69, -23, -115
DATA -15, 3, -70, 53, 33, -62, 29, -78, 23, 31, 112, 3, -2, -11, 5, 51, 3, 5, 0, -8, 17, 14, 25, 20, -26, 3, 22, -12, 55, -14, 4, -48, -22, 61, -6, -12, 5, 26, -69, -23, 7, -9, 9, 10, 26, -5
DATA 30, -37, 35, -1, 14, 10, 45, 61, -14, -28, 51, -16, 22, -6, 11, 4, 25, -54, -2, -30, 4, 11, -6, -78, -22, -2, -2, -19, -19, 9, -3, -5, 31, 0, -12, 3, 4, 0, 12, 10, 16, -18, 4, -16, 19
DATA -16, -13, -7, 6, 2, 7, 12, -18, -18, -14, -42, 4, -28, 25, -1, -29, 17, 54, 3, -8, -92, 60, 7, 5, 8, -12, -73, -4, -8, 37, -2, -14, -16, 157, -31, 11, 5, 14, -10, 8, 12, 32, -69, -1
DATA -10, -5, -56, 20, -23, 22, -19, -13, 79, -35, 38, 2, -17, 5, 13, -33, 103, -67, 28, -10, -27, 9, 30, 12, 6, -38, 38, 31, -33, -20, -8, -39, -2, 47, -15, 14, 7, -42, -15, 33, 26, -4, -14
DATA -32, -25, 47, 40, -23, -7, -41, 61, -26, 50, -20, -12, -36, -33, -31, -17, 53, -34, 39, -51, 31, -37, 66, -5, -7, 25, -330, 302, 617, 14, -684, 3, -99, -45, 376, -4, 38, 20, -28, 48
DATA -418, 45, -17, 4, -44, 20, -141, 4, 23, -636, -103, -12, 363, -11, -555, 150, 30, 686, 394, -22, 412, 39, -24, -43, 2, -31, -22, 12, 87, 8, -10, -46, -16, -62, -18, -20, -9, -86, -7
DATA -130, -19, 76, -14, -45, 8, -26, -36, 25, 7, 52, 58, 43, -19, 15, 19, -25, -23, 0, 35, -7, 15, 14, -3, -2, -37, 26, -12, 34, 31, -6, -28, 11, 12, -28, -95, -13, -45, 6, 9, -23, 59, 0
DATA -2, -2, 0, 1, -1, -7, 1, 4, 1, 0, 8, -3, 9, 32, 1, -3, 8, -2, 1, 1, 0, 2, -2, 0, 0, 0, 1, 13, 0, 0, 5, 0, 0, 3, 2, -1, -54, 4, 0, -5, -1, 3, -1, -2, 10, 2, -6, 22, 23, 25, -14, -71, -15
DATA -10, 4, -23, -15, -64, 27, -31, 0, -20, -5, -8, 167, -8, 13, 5, 24, 1, -10, 1, -16, -8, 9, -35, 5, -1, 25, -5, -13, 15, 10, 0, -51, -13, -2, 13, 7, -68, -5, 9, -51, -23, 8, -12, -1, -1
DATA 0, 0, 2, -1, -1, -1, 0, 2, -2, 5, -8, 57, 1, -4, 3, 4, -3, 0, -3, 2, 1, 0, 0, -6, -2, 11, 1, 2, 3, 1, 0, 1, -1, 0, 42, -14, 0, -5, -2, 2, 2, 9, 15, 5, 4, 37, 0, -1, -1, 0, -4, -3, 5, 1
DATA 5, 3, 14, -7, -2, 1, 1, 4, 19, 3, 4, -5, 13, 2, -6, 0, -4, 4, 4, 41, -1, -1, -7, -3, -3, 13, 2, -6, 44, -26, 2, 10, 3, 15, -1, -29, 5, -1, -11, 25, -4, -1, -1, 5, -5, 2, 4, -2, 5, 0, 25
DATA -2, 34, -3, 1, 12, 4, -24, -1, 0, 21, 3, -8, 0, -3, 0, 6, 13, 1, -6, -13, -2, -6, -11, 9, -4, -5, -21, 5, 11, 3, 1, -7, -32, -12, -1, -13, -26, -12, -9, 3, -2, 3, -4, 2, -3, 1, 4, -7, 1
DATA 24, -16, 8, -5, 4, -4, 3, -9, -4, -3, -25, 0, -12, -6, -5, -23, -2, -12, -26, 10, 19, 0, -6, 1, 30, -1, 5, 6, 1, 104, -17, -5, -10, -7, 6, -17, -4, -4, 10, -2, 1, 1, -2, 5, 7, -4, 11, 6
DATA -14, -11, -4, -10, 1, 33, 7, -4, 4, -4, -3, 0, -10, -16, 20, 10, 4, -19, -12, -8, -7, -8, -5, -1, 4, -2, 0, 8, 3, 0, 18, 4, 13, 7, 9, 36, -9, -10, -1, 0, 0, 2, 1, -5, 12, -1, -8, 1, -11
DATA -1, -1, -1, -1, 9, 0, -2, 9, -3, -5, 0, 3, -7, 10, -3, 3, 0, -5, -3, -10, -1, 10, -1, 13, -21, 2, 6, 1, 0, -1, -5, 18, 13, -4, 17, 0, -4, 4, 17, 0, -1, 9, 19, 5, 54, 30, 9, 18, 7, 4, -5
DATA 33, 5, -12, -2, -13, -7, -7, 0, -9, -2, 10, -37, 0, -14, -5, -4, 8, 5, -4, -1, -16, -28, 11, 16, 0, 10, 1, 0, 5, 15, 2
DATA 3588, 5153, 3566, 5955, 5930, 4450, 6799, 7375, 3724, 4396, 3285, 3573, 6861, 4508, 3109, 7432, 3563, 2855, 3719, 7096, 4323, 3081, 4285, 2041, 2937, 5108, 7163, 2977, 3337, 5047, 5516
DATA 2044, 2632, 3199, 1306, 3246, 2730, 2804, 3709, 9934, 4179, 8935, 4070, 3537, 3260, 5011, 6575, 2680
DATA 18, 76, 83, 217, 18, 172, 141, 13, 10, 149, 44, -25, 43, -17, -19, 18, 118, -9, 0, -8, -13, 17, 5, -7, 450, -2, -8, 111, -13, 255, 23, -3, 47, 103, -4, 113, 39, -18, -7, 94, -12, 80, 23
DATA 3, 34, -13, 9, 16, -27, 108, 59, 192, 64, 183, 68, 6, 13, 94, 107, 18, 18, -4, 9, 65, 30, 10, 16, 33, 27, -10, 86, 23, 420, 31, 51, 66, -26, 281, 1, 17, 49, 69, 28, 84, 72, -22, 16, 50
DATA 21, 61, -12, 15, 33, 5, 20, -18, -5, 120, 48, 180, 85, 190, 86, 20, 51, 114, 121, -19, 58, -19, -62, 6, 110, -5, 0, 25, 3, 13, 77, 26, 451, 29, 8, 48, 5, 297, 33, 32, 15, 61, -9, 111
DATA 82, -7, 11, 62, 32, 10, 51, 5, 27, 11, 22, 9, -8, 85, 74, 205, 15, 181, 95, 13, 1, 144, 48, 7, 30, -26, -2, 13, 107, 1, 7, 3, 2, 16, 27, 0, 411, 2, -3, 104, -24, 284, 17, 5, 42, 95, 3
DATA 115, 64, -45, -6, 86, 0, 87, 0, 5, 63, -8, -7, 9, -42, 59, 47, 191, -79, 180, 181, 9, -8, 100, -20, -14, 46, -45, -2, 13, 177, -6, -1, -9, -4, -5, -40, 8, 456, 17, -4, 103, 22, 279, 0
DATA -2, 46, 71, -5, 96, 83, -26, -6, 67, 4, 42, -18, 1, 47, -11, 4, 8, -29, 100, 91, 189, 33, 194, 116, 8, 6, 137, 75, 18, 26, -19, -44, 14, 82, 5, 1, 3, 10, 7, 69, 4, 449, 8, -6, 116, -16
DATA 309, 10, 7, 47, 102, 0, 102, 53, -16, -23, 94, 17, 49, 19, 8, 87, 1, 24, 6, 20, 102, 79, 143, -9, 190, 85, 30, 6, 97, 47, -19, 39, 20, -27, 27, 166, 16, 18, 10, 22, 4, 36, 12, 447, 48
DATA 38, 45, -7, 281, 29, 22, 28, 113, 16, 131, 120, -24, -12, 58, -16, 13, -1, -16, 61, 13, 34, -14, -74, 102, 53, 130, -115, 235, 229, 23, -28, 94, -110, 22, 51, -52, -31, -15, 169, 7, 25
DATA -11, 48, -18, 13, 41, 436, 33, 20, 89, -31, 315, -23, 12, 35, 41, 7, 83, 108, -31, 4, -32, 17, 93, -174, 26, 50, -31, 15, -1, -43, 77, 89, 216, -3, 197, 154, 2, 1, 102, 59, 14, 25, -22
DATA 18, 36, 120, 1, 26, -2, 12, 18, -5, 8, 420, 13, 10, 89, -11, 287, 16, 2, 63, 94, -6, 103, 9, 3, -9, 116, 6, 98, 107, -4, 39, -11, -12, 9, -54, 77, 86, 169, 48, 159, 109, 13, -2, 140
DATA 101, 7, 15, -32, -56, 24, 74, -6, -10, -3, 11, 18, 76, -4, 459, 10, 7, 83, -22, 294, 13, 1, 46, 76, 0, 126, 2, -33, -17, 76, 10, 106, 7, 5, -29, -10, 2, 9, -30, 125, 77, 160, 42, 204
DATA 63, 11, 26, 68, 46, -6, 19, 17, -26, 45, 116, 6, 14, 24, 25, 23, 64, 19, 443, -2, 27, 43, -24, 308, 1, 13, 11, 109, 11, 75, 93, -16, 12, 53, -5, 28, -8, 13, 45, 19, 20, -10, -31, 76, 78
DATA 210, -34, 197, 129, 27, 1, 135, 42, 2, 73, -19, -28, 28, 125, 4, -10, -16, 4, -11, 22, 5, 466, 1, 27, 111, -29, 322, 17, 2, 52, 75, 1, 121, 42, -4, -6, 71, -5, 60, -21, 7, 97, -10, 25
DATA 5, -3, 72, 101, 201, 25, 172, 98, 10, 11, 116, 56, -14, 34, -27, -38, 26, 80, -4, -1, -8, 8, -10, 59, 7, 458, 9, 7, 112, -9, 298, 16, 9, 55, 86, -2, 94, 64, -25, 11, 90, 4, 68, 0, 6, 43
DATA -5, 33, 15, 2, 97, 73, 173, 221, 213, 77, 9, 0, 112, 200, -4, 37, 21, -25, 31, 61, 9, 24, 30, 10, 13, 39, 19, 482, 34, 1, 65, -31, 285, 20, 8, 45, 44, 26, 154, 115, -12, -17, 33, -2, 65
DATA -18, 9, 46, -10, 12, 11
DATA 8212, 23782, 18601, 34641, 17549, 38186, 22304, 15688, 12889, 24968, 17795, 10072, 16700, 12523, 6620, 18839, 22332, 12753, 11481, 15206, 13124, 12602, 17511, 14821, 68932, 14605, 15376
DATA 19706, 8915, 49075, 15258, 12978, 15577, 21090, 11380, 21726, 21851, 7649, 10815, 22199, 9925, 18873, 11212, 11789, 18579, 11490, 14111, 10556
DATA -4, -25, -7, 39, 0, 3, -8, 42, -24, 15, -23, -41, -22, -32, 12, -29, -26, 29, 22, -18, 26, -9, 13, -38, -10, 182, 1, -50, 8, 4, 0, -44, -34, 25, 5, -29, 3, -1, -37, -19, -45, -15, 97
DATA -32, -70, 168, 2, -66, 31, -105, -9, 25, -35, 4, -6, 14, 11, -7, 14, 36, -20, 4, 39, 9, -23, -17, -103, 27, -51, -101, -10, 17, 38, -196, -23, 97, -29, -29, -30, 4, 102, -11, 20, 6, 11
DATA 47, 5, 36, 98, -12, -215, 12, -21, -203, -13, 0, 38, 0, -33, 70, -48, 39, 23, 170, 0, -26, 26, -43, -3, 111, 34, 14, 47, 38, -57, -7, -42, -62, 8, -32, 64, 268, -20, -29, -35, 49, -7
DATA -114, -55, 12, 74, -172, -29, -54, -23, -193, -138, 28, 246, -19, -110, 278, -55, -66, -12, -4, 45, 29, 3, -44, -39, -159, 6, 41, -7, -11, 22, -139, -75, 6, 28, -33, -8, 0, -62, -26, -7
DATA 63, 2, 61, 33, 22, -34, 51, -4, -13, 6, 53, 13, -1, -45, 29, -66, 13, 28, -2, 61, 30, -16, 65, -32, -20, -4, 36, 18, 3, 25, -36, -25, -46, 20, -13, -1, 8, 84, -15, 18, 17, -25, -4, 13
DATA -29, -28, 13, 5, 3, -44, -116, 10, 53, 22, 8, -1, 18, 19, -7, 21, 61, 26, 20, -9, 50, -18, 33, -187, -17, -49, -184, 32, 15, -39, -23, -21, 65, -45, -18, 59, 126, 44, 10, 30, -6, 10, 47
DATA 36, 30, 16, 56, -49, -1, -186, 22, 17, -4, -7, -18, -13, 12, 8, -24, -8, -3, -19, 34, -34, -4, 11, -25, 35, 19, -40, -7, 20, 4, 17, -35, 2, -17, -6, -2, 18, 13, -8, 37, 101, 1, 21, -30
DATA -42, 9, -3, -33, 25, -10, -13, 18, 13, 17, 25, -19, 27, 4, -5, -1, 29, 15, -13, -23, -11, 42, 14, 31, -10, 19, -18, 17, -25, -21, -32, 11, 58, -34, -1, 24, 1, -18, 26, 7, -8, 5, 7, -10
DATA 27, -28, 33, -2, -22, -23, -51, -4, 9, -11, 33, 15, 33, 0, 63, -4, -1, -9, 14, 131, -24, -27, -57, -41, -1, 63, -23, -24, -8, -48, 9, 55, 19, -3, -24, 10, 72, -6, 24, 131, 17, 14, 51
DATA -22, 71, 25, 9, 47, -56, -208, -30, 97, -12, -27, 57, -124, -55, -34, 58, 39, 33, 6, -85, 15, -13, -16, 5, -4, -33, -26, 13, 1, -23, 43, -28, -7, 61, 18, -41, -13, -24, -11, 19, -43
DATA -10, -33, -4, 33, 9, -34, 0, -1, 12, 19, -19, -33, -27, -38, -18, 44, -2, -2, 21, -14, 4, 23, -33, 8, 18, 10, -1, 4, -8, 19, -7, 71, -30, 32, -19, 44, -3, 36, -23, -1, 38, 0, -118, 66
DATA 32, -29, -27, -37, 78, 51, -61, 37, 12, 7, 40, -2, 34, 35, 6, -38, -47, -57, 0, 61, 53, 53, 6, 41, -57, 30, -88, 7, -24, -10, -40, -11, -22, -4, -2, 44, -14, -7, 1, -1, -6, -12, 24, -10
DATA -26, -4, 4, -18, 23, 21, 10, 1, 21, -31, -6, 42, -22, -7, 8, -1, -73, -23, -24, 32, 20, 137, -14, -15, 14, 50, -84, -82, 30, 10, -42, -12, 17, 3, 21, 16, 18, -58, -47, 12, 12, -100, 40
DATA 17, 25, 64, 17, -78, 5, -38, 57, 25, 71, 12, 100, 4, -2, -17, 138, -30, 6, -30, 198, 317, 275, 2, -23, 12, -116, -345, -248, 211, 2, 44, -279, 36, 36, 10, -414, -22, 354, -17, -28, 443
DATA -43, -27, -3, 70, -2, 27, -12, -3, -37, -32, -43, 30, -8, 28, -38, -27, -36, 22, -57, -7, 50, -19, -15, 83, -15, 3, -2, 18, -9, -44, -32, 37, 158, 8, 13, 29, -51, -29, -16, 15, 55, 11
DATA 4, 25, 0, 30, 16, 33, 29, 5, -6, -85, 6, 11, 8, -3, -1, -14, 3, 3, -15, -16, -16, 22, -22, -20, 40, 19, -91, 14, -25, -132, -29, 0, 30, 13, 39, -21, 11, 15, -9, -4, 36, 18, 10, 34, 10
DATA 31, -60, -36, 20, -17, -5, 19, 4, -10, -3, 13, 45, 248, 39, -185, -73, 3, 0, -43, -232, 72, -33, -132, -40, -56, 11, -120, -323, 17, 204, -34, 116, 232, 46, -20, 58, -78, -7, 52, -95
DATA -2, 67, -6, -6, 25, -7, -15, -24, 61, 7, 0, -50, -49, -50, 17, -41, -80, 67, -15, -16, 5, 38, -66, 30, 45, -28, 42, 45, 19, -19, 23, 44, -30, -16, 15, 32, -26, -12, -24, 92, -24, -17
DATA 24, -63, -48, 7, -21, 14, -30, 7, -17, 72, 4, 14, 6, -49, 20, -65, -3, 92, -2, -34, -4, -5, -93, 24, 34, -14, -140, -11, 26, 53, 4, -37, 3, -27, 21, -29, 48, 25, 10, 26, -6, -7, -33
DATA -144, -9, -38, -152, -11, -32, -49, -8, -22, -66, 59, -30, 136, -11, -16, -4, -26, -44, 52, -16, 26, -3, -12, 36, 5, 16, 76, 24, 34, 30, 14, -144, 14, 37, 42, -28, -3, -10, 47, -5, -7
DATA 26, 47, -33, -4, -46, 23, -9, -125, -5, -11, -122, 7, 7, 88, 4, 55, 43, -31, -18, -95, -93, -117, 58, 34, -3, -67, 18, -10, 44, -41, -79, -27, -46, -55, -22, -40, -97, 0, -12, 9, -30
DATA -10, -12, 27, 28, -7, 35, -8, 36, -1, -21, 34, -22, -13, 10, -16, 27, -30, 18, -6, 15, 16, -13, 2, -24, 3, -25, -59, 23, 4, 6, -9, -6, -12, -24, 20, 5, 6, 37, 17, 8, 16, 38, -63, -4, 72
DATA 7, 29, 115, -149, -27, -17, -43, 46, 41, 24, -34, -126, 1, -38, -10, -19, 1, -11, -11, -103, 2, -11, 4, 11, -1, 24, -96, 4, -6, 84, -2, 19, -9, -26, -9, 18, -42, 0, 3, -12, -12, -27, 16
DATA 92, -5, -24, -6, -6, -39, -6, -27, -6, 66, 31, 48, 26, -58, 13, -4, 52, 35, 22, 0, 110, 26, 17, 9, 25, -2, -15, -4, 18, 6, -37, -186, -15, 14, 27, 244, 13, 44, 8, 9, 57, 68, 53, -66, 38
DATA -4, 17, 37, 24, 9, -2, -5, 28, -75, -35, -32, -21, 40, 33, 16, 12, -20, -10, 36, 0, 33, -18, -23, -5, -3, -54, -5, 53, -55, 35, 53, 3, -2, 0, -11, 18, 31, -215, 23, -4, 56, 43, 1, 15
DATA 19, 51, 17, 50, -19, -15, -16, 30, 0, -7, -33, 64, 12, -41, -2, 20, 0, 30, 30, -24, 43, 3, -2, 1, -8, -1, 17, -9, -1, -1, 10, 9, 22, 2, -20, -21, 26, -27, -56, -23, 40, -22, 51, -11, 0
DATA 6, -15, -47, 52, 80, -6, 24, -18, 55, 25, 19, 58, -22, -20, 17, -38, -45, 17, 1, 24, 16, 16, -5, -4, 44, -11, -47, -23, 10, 5, -4, 6, 5, 22, 25, -25, -4, -23
DATA 6141, 5388, 4921, 4022, 3464, 4765, 5220, 3828, 3185, 6697, 3476, 3701, 1844, 4920, 1539, 4696, 1901, 3714, 5436, 3299, 4158, 4066, 4425, 4551
DATA -4, -16, -54, -73, 3, -25, -354, -536, 16, -1, -84, -50, -8, 7, 21, -55, -1, 20, 55, 36, -17, -18, 55, 54, -79, 54, 8, -6, 7, -71, 82, 4, 24, 12, 51, 94, -1, 26, -51, -66, 5, -78, 21, 1
DATA 1, -9, 2, -77, 3, -7, 14, 240, 3, -39, -44, 4, -4, 49, 14, 26, 1, 22, -24, -103, 41, 56, 11, 109, 0, 12, 42, -6, 27, 64, -489, -385, 2, 33, 2, 18, -9, -1, -49, 39, 19, 59, -513, -862
DATA 10, 27, 49, 17, -3, 27, -33, 6
DATA 985, -2531, -1309, -3164
