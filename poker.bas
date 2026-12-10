CLEAR
OPTION EXPLICIT
OPTION DEFAULT INTEGER

CONST ColrBG     = RGB(0, 0, 0)
CONST ColrPanel  = RGB(0, 18, 8)
CONST ColrBright = RGB(40, 255, 110)
CONST ColrMid    = RGB(20, 170, 70)
CONST ColrDim    = RGB(10, 85, 35)
CONST ColrErrFg  = RGB(255, 60, 60)
CONST ColrErrBg  = RGB(45, 0, 0)

CONST START_STACK = 1000
CONST HANDS_PER_LVL = 6
CONST AI_TIME_MS  = 900

DIM nnIn(9) AS FLOAT, nnH1(11) AS FLOAT, nnH2(5) AS FLOAT, nnOut(2) AS FLOAT
DIM nnW1(9, 11) AS FLOAT, nnB1(11) AS FLOAT
DIM nnW2(11, 5) AS FLOAT, nnB2(5) AS FLOAT
DIM nnW3(5, 2) AS FLOAT, nnB3(2) AS FLOAT
DIM emaAgg AS FLOAT, emaFold AS FLOAT, momentum AS FLOAT

DIM pfTable(12, 12)
DIM deck(51), deckTop, remDeck(51), remCnt
DIM pCard(1), aiCard(1), board(4), boardCnt
DIM pStack, aiStack, pBet, aiBet, pot
DIM dealer, street, curTurn, handNum
DIM blindLvl, sbCur, bbCur
DIM raiseStep, minRaiseTo, sndOk
DIM endK$ LENGTH 8, endAsc
DIM pfAggressor, streetRaises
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
  LOCAL ti, tr, tc, wi, wj
  FOR ti = 0 TO 51
    bitMask(ti) = 1 << ti
  NEXT ti
  RESTORE PreflopData
  FOR tr = 0 TO 12
    FOR tc = 0 TO 12
      READ pfTable(tr, tc)
    NEXT tc
  NEXT tr
  RESTORE HybridNNData
  FOR wi = 0 TO 9
    FOR wj = 0 TO 11
      READ nnW1(wi, wj)
    NEXT wj
  NEXT wi
  FOR wj = 0 TO 11
    READ nnB1(wj)
  NEXT wj
  FOR wi = 0 TO 11
    FOR wj = 0 TO 5
      READ nnW2(wi, wj)
    NEXT wj
  NEXT wi
  FOR wj = 0 TO 5
    READ nnB2(wj)
  NEXT wj
  FOR wi = 0 TO 5
    FOR wj = 0 TO 2
      READ nnW3(wi, wj)
    NEXT wj
  NEXT wi
  FOR wj = 0 TO 2
    READ nnB3(wj)
  NEXT wj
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
    PLAY VOLUME 85, 85
    sndOk = 1
  ENDIF
END SUB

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
      PLAY BBC SOUND &H10, (-4), 6, 1
    CASE 1
      PLAY BBC SOUND &H11, 1, 180, 2
      PLAY BBC SOUND 2, 1, 220, 2
    CASE 2
      PLAY BBC SOUND &H11, 2, 110, 1
    CASE 3
      PLAY BBC SOUND &H11, 2, 65, 3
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
    sj = mcSeed MOD (si + 1)
    stmp = deck(si) : deck(si) = deck(sj) : deck(sj) = stmp
  NEXT si
  deckTop = 0
END SUB

FUNCTION TakeCard()
  TakeCard = deck(deckTop)
  deckTop = deckTop + 1
END FUNCTION

FUNCTION GetPreflopScore(c1, c2)
  LOCAL r1, r2, s1, s2, idx1, idx2
  r1 = c1 MOD 13 : s1 = c1 \ 13
  r2 = c2 MOD 13 : s2 = c2 \ 13
  idx1 = 12 - r1
  idx2 = 12 - r2
  IF idx1 = idx2 THEN
    GetPreflopScore = pfTable(idx1, idx2)
  ELSEIF s1 = s2 THEN
    IF idx1 < idx2 THEN
      GetPreflopScore = pfTable(idx1, idx2)
    ELSE
      GetPreflopScore = pfTable(idx2, idx1)
    ENDIF
  ELSE
    IF idx1 > idx2 THEN
      GetPreflopScore = pfTable(idx1, idx2)
    ELSE
      GetPreflopScore = pfTable(idx2, idx1)
    ENDIF
  ENDIF
END FUNCTION
SUB EvalHand(c1, c2, bCnt, rankOut, scoreOut AS FLOAT, nameOut$)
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
    er = (evCards(ei) MOD 13) + 2
    es = evCards(ei) \ 13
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
      IF (evCards(ei) \ 13) = flushSuit THEN
        er = (evCards(ei) MOD 13) + 2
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
    rankOut = 8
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
    rankOut = 7
    scoreOut = 7000000.0 + quadR * 1000.0 + k1
    nameOut$ = "4 OF A KIND"
    EXIT SUB
  ENDIF

  IF tripR1 > 0 AND (tripR2 > 0 OR pairR1 > 0) THEN
    k1 = MAX(tripR2, pairR1)
    rankOut = 6
    scoreOut = 6000000.0 + tripR1 * 1000.0 + k1
    nameOut$ = "FULL HOUSE"
    EXIT SUB
  ENDIF

  IF flushSuit >= 0 THEN
    fCnt = 0
    FOR ei = 0 TO n - 1
      IF (evCards(ei) \ 13) = flushSuit THEN
        rSort(fCnt) = (evCards(ei) MOD 13) + 2
        fCnt = fCnt + 1
      ENDIF
    NEXT ei
    FOR ei = 0 TO fCnt - 2
      FOR ej = ei + 1 TO fCnt - 1
        IF rSort(ej) > rSort(ei) THEN etmp = rSort(ei) : rSort(ei) = rSort(ej) : rSort(ej) = etmp
      NEXT ej
    NEXT ei
    rankOut = 5
    scoreOut = 5000000.0 + rSort(0) * 50000.0 + rSort(1) * 3000.0 + rSort(2) * 200.0 + rSort(3) * 14.0 + rSort(4)
    nameOut$ = "FLUSH"
    EXIT SUB
  ENDIF

  straightHi = 0
  runLen = 0
  FOR er = 1 TO 14
    IF (er = 1 AND rCnt(14) > 0) OR (er >= 2 AND rCnt(er) > 0) THEN
      runLen = runLen + 1
      IF runLen >= 5 THEN straightHi = er
    ELSE
      runLen = 0
    ENDIF
  NEXT er

  IF straightHi > 0 THEN
    rankOut = 4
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
    rankOut = 3
    scoreOut = 3000000.0 + tripR1 * 1000.0 + k1 * 20.0 + k2
    nameOut$ = "3 OF A KIND"
    EXIT SUB
  ENDIF

  IF pairR1 > 0 AND pairR2 > 0 THEN
    k1 = 0
    FOR er = 14 TO 2 STEP -1
      IF er <> pairR1 AND er <> pairR2 AND rCnt(er) > 0 THEN k1 = er : EXIT FOR
    NEXT er
    rankOut = 2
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
    rankOut = 1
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
  rankOut = 0
  scoreOut = k1 * 50000.0 + k2 * 3000.0 + k3 * 200.0 + k4 * 14.0 + k5
  nameOut$ = "HIGH CARD"
END SUB
FUNCTION EvalFast7(c0, c1, b0, b1, b2, b3, b4)
  LOCAL ei, er, es, flushSuit, runLen, strHi, sfHi
  LOCAL quadR, trip1, trip2, pair1, pair2, k1, k2, k3, k4, k5, fBits
  MATH SET 0, rCnt()
  MATH SET 0, sCnt()

  evCards(0)=c0:evCards(1)=c1:evCards(2)=b0:evCards(3)=b1:evCards(4)=b2:evCards(5)=b3:evCards(6)=b4
  FOR ei = 0 TO 6
    er = (evCards(ei) MOD 13) + 2
    es = evCards(ei) \ 13
    rCnt(er) = rCnt(er) + 1
    sCnt(es) = sCnt(es) + 1
  NEXT ei

  flushSuit = -1
  IF sCnt(0) >= 5 THEN flushSuit = 0
  IF sCnt(1) >= 5 THEN flushSuit = 1
  IF sCnt(2) >= 5 THEN flushSuit = 2
  IF sCnt(3) >= 5 THEN flushSuit = 3

  IF flushSuit >= 0 THEN
    fBits = 0
    FOR ei = 0 TO 6
      IF (evCards(ei) \ 13) = flushSuit THEN
        er = (evCards(ei) MOD 13) + 2
        fBits = fBits OR bitMask(er)
        IF er = 14 THEN fBits = fBits OR 2
      ENDIF
    NEXT ei
    sfHi = 0 : runLen = 0
    FOR er = 1 TO 14
      IF (fBits AND bitMask(er)) <> 0 THEN
        runLen = runLen + 1
        IF runLen >= 5 THEN sfHi = er
      ELSE
        runLen = 0
      ENDIF
    NEXT er
    IF sfHi > 0 THEN EvalFast7 = 8000000 + sfHi * 1000 : EXIT FUNCTION
  ENDIF

  quadR = 0 : trip1 = 0 : trip2 = 0 : pair1 = 0 : pair2 = 0
  FOR er = 14 TO 2 STEP -1
    IF rCnt(er) = 4 THEN
      quadR = er
    ELSEIF rCnt(er) = 3 THEN
      IF trip1 = 0 THEN trip1 = er ELSE IF trip2 = 0 THEN trip2 = er
    ELSEIF rCnt(er) = 2 THEN
      IF pair1 = 0 THEN pair1 = er ELSE IF pair2 = 0 THEN pair2 = er
    ENDIF
  NEXT er

  IF quadR > 0 THEN
    k1 = 0
    FOR er = 14 TO 2 STEP -1
      IF er <> quadR AND rCnt(er) > 0 THEN k1 = er : EXIT FOR
    NEXT er
    EvalFast7 = 7000000 + quadR * 1000 + k1 : EXIT FUNCTION
  ENDIF

  IF trip1 > 0 AND (trip2 > 0 OR pair1 > 0) THEN
    EvalFast7 = 6000000 + trip1 * 1000 + MAX(trip2, pair1) : EXIT FUNCTION
  ENDIF

  IF flushSuit >= 0 THEN
    k1 = 0 : k2 = 0 : k3 = 0 : k4 = 0 : k5 = 0
    FOR er = 14 TO 2 STEP -1
      IF (fBits AND bitMask(er)) <> 0 THEN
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

  strHi = 0 : runLen = 0
  FOR er = 1 TO 14
    IF (er = 1 AND rCnt(14) > 0) OR (er >= 2 AND rCnt(er) > 0) THEN
      runLen = runLen + 1
      IF runLen >= 5 THEN strHi = er
    ELSE
      runLen = 0
    ENDIF
  NEXT er
  IF strHi > 0 THEN EvalFast7 = 4000000 + strHi * 1000 : EXIT FUNCTION

  IF trip1 > 0 THEN
    k1 = 0 : k2 = 0
    FOR er = 14 TO 2 STEP -1
      IF er <> trip1 AND rCnt(er) > 0 THEN
        IF k1 = 0 THEN k1 = er ELSE k2 = er : EXIT FOR
      ENDIF
    NEXT er
    EvalFast7 = 3000000 + trip1 * 1000 + k1 * 20 + k2 : EXIT FUNCTION
  ENDIF

  IF pair1 > 0 AND pair2 > 0 THEN
    k1 = 0
    FOR er = 14 TO 2 STEP -1
      IF er <> pair1 AND er <> pair2 AND rCnt(er) > 0 THEN k1 = er : EXIT FOR
    NEXT er
    EvalFast7 = 2000000 + pair1 * 2000 + pair2 * 100 + k1 : EXIT FUNCTION
  ENDIF

  IF pair1 > 0 THEN
    k1 = 0 : k2 = 0 : k3 = 0
    FOR er = 14 TO 2 STEP -1
      IF er <> pair1 AND rCnt(er) > 0 THEN
        IF k1 = 0 THEN
          k1 = er
        ELSEIF k2 = 0 THEN
          k2 = er
        ELSE
          k3 = er : EXIT FOR
        ENDIF
      ENDIF
    NEXT er
    EvalFast7 = 1000000 + pair1 * 5000 + k1 * 200 + k2 * 15 + k3 : EXIT FUNCTION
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
      ELSE
        k5 = er : EXIT FOR
      ENDIF
    ENDIF
  NEXT er
  EvalFast7 = k1 * 50000 + k2 * 3000 + k3 * 200 + k4 * 14 + k5
END FUNCTION

FUNCTION CalcMonteCarloEquity() AS FLOAT
  LOCAL usedMask, mi, sims, wins, ties, aiSc, plSc
  LOCAL b0, b1, b2, b3, b4, p0, p1, idx1, idx2, idx3, idx4, deadline
  LOCAL minPfScore, tries, pfSc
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

  minPfScore = 24
  IF pfAggressor = 0 THEN minPfScore = 46
  IF pBet > aiBet THEN minPfScore = minPfScore + 10

  b0 = board(0) : b1 = board(1) : b2 = board(2)
  IF boardCnt >= 4 THEN b3 = board(3)
  IF boardCnt >= 5 THEN b4 = board(4)

  sims = 0 : wins = 0 : ties = 0
  deadline = INT(TIMER) + AI_TIME_MS

  DO
    tries = 0
    DO
      mcSeed = (mcSeed * 1664525 + 1013904223) AND 2147483647
      idx1 = mcSeed MOD remCnt
      DO
        mcSeed = (mcSeed * 1664525 + 1013904223) AND 2147483647
        idx2 = mcSeed MOD remCnt
      LOOP WHILE idx2 = idx1
      p0 = remDeck(idx1) : p1 = remDeck(idx2)
      pfSc = GetPreflopScore(p0, p1)
      tries = tries + 1
    LOOP WHILE pfSc < minPfScore AND tries < 12

    IF boardCnt = 3 THEN
      DO
        mcSeed = (mcSeed * 1664525 + 1013904223) AND 2147483647
        idx3 = mcSeed MOD remCnt
      LOOP WHILE idx3 = idx1 OR idx3 = idx2
      DO
        mcSeed = (mcSeed * 1664525 + 1013904223) AND 2147483647
        idx4 = mcSeed MOD remCnt
      LOOP WHILE idx4 = idx1 OR idx4 = idx2 OR idx4 = idx3
      b3 = remDeck(idx3) : b4 = remDeck(idx4)
    ELSEIF boardCnt = 4 THEN
      DO
        mcSeed = (mcSeed * 1664525 + 1013904223) AND 2147483647
        idx3 = mcSeed MOD remCnt
      LOOP WHILE idx3 = idx1 OR idx3 = idx2
      b4 = remDeck(idx3)
    ENDIF

    aiSc = EvalFast7(aiCard(0), aiCard(1), b0, b1, b2, b3, b4)
    plSc = EvalFast7(p0, p1, b0, b1, b2, b3, b4)

    IF aiSc > plSc THEN
      wins = wins + 1
    ELSEIF aiSc = plSc THEN
      ties = ties + 1
    ENDIF

    sims = sims + 1
    IF (sims AND 31) = 0 THEN
      IF TIMER >= deadline THEN EXIT DO
    ENDIF
  LOOP

  IF sims > 0 THEN
    CalcMonteCarloEquity = (wins + ties * 0.5) / sims
  ELSE
    CalcMonteCarloEquity = 0.5
  ENDIF
END FUNCTION

SUB DecideAIAction(actOut, raiseAmt)
  LOCAL toCall, effStack, nj, targetBet, wantBet
  LOCAL eq AS FLOAT, potOdds AS FLOAT, spr AS FLOAT, bbLeft AS FLOAT
  LOCAL drawPot AS FLOAT, wetness AS FLOAT, effEq AS FLOAT
  LOCAL aggroMod AS FLOAT, bluffDrive AS FLOAT, sizingMod AS FLOAT
  LOCAL thresh AS FLOAT, valueThresh AS FLOAT, bluffChance AS FLOAT
  LOCAL betMult AS FLOAT, callMargin AS FLOAT, roll AS FLOAT
  LOCAL dSuit(3), bSuit(3), bRank(14), rMsk, brMsk, cTmp, rBit, kRun

  toCall = pBet - aiBet
  IF toCall < 0 THEN toCall = 0
  effStack = MIN(aiStack, pStack + toCall)
  IF pot + toCall > 0 THEN potOdds = toCall / (pot + toCall) ELSE potOdds = 0.0
  IF pot > 0 THEN spr = MIN(effStack / pot, 10.0) / 10.0 ELSE spr = 1.0
  bbLeft = effStack / bbCur

  IF street = 0 THEN
    eq = GetPreflopScore(aiCard(0), aiCard(1)) / 100.0
    IF dealer = 1 THEN eq = eq + 0.05
    IF eq > 0.95 THEN eq = 0.95
  ELSE
    eq = CalcMonteCarloEquity()
  ENDIF

  drawPot = 0.0 : wetness = 0.0
  IF street = 1 OR street = 2 THEN
    rMsk = 0
    FOR nj = 0 TO 1
      cTmp = aiCard(nj)
      dSuit(cTmp \ 13) = dSuit(cTmp \ 13) + 1
      rMsk = rMsk OR (1 << (cTmp MOD 13))
    NEXT nj
    FOR nj = 0 TO boardCnt - 1
      cTmp = board(nj)
      dSuit(cTmp \ 13) = dSuit(cTmp \ 13) + 1
      rMsk = rMsk OR (1 << (cTmp MOD 13))
    NEXT nj
    IF dSuit(0) = 4 OR dSuit(1) = 4 OR dSuit(2) = 4 OR dSuit(3) = 4 THEN drawPot = 0.16
    rMsk = (rMsk << 1) OR ((rMsk >> 12) AND 1)
    FOR nj = 0 TO 9
      rBit = (rMsk >> nj) AND 31
      kRun = (rBit AND 1) + ((rBit >> 1) AND 1) + ((rBit >> 2) AND 1) + ((rBit >> 3) AND 1) + ((rBit >> 4) AND 1)
      IF kRun = 4 THEN
        IF ((rBit AND 15) = 15) OR (((rBit >> 1) AND 15) = 15) THEN
          drawPot = drawPot + 0.12
        ELSE
          drawPot = drawPot + 0.06
        ENDIF
        EXIT FOR
      ENDIF
    NEXT nj
  ENDIF

  IF street >= 1 THEN
    brMsk = 0
    FOR nj = 0 TO boardCnt - 1
      cTmp = board(nj)
      bSuit(cTmp \ 13) = bSuit(cTmp \ 13) + 1
      bRank((cTmp MOD 13) + 2) = bRank((cTmp MOD 13) + 2) + 1
      brMsk = brMsk OR (1 << (cTmp MOD 13))
    NEXT nj
    IF bSuit(0) >= 3 OR bSuit(1) >= 3 OR bSuit(2) >= 3 OR bSuit(3) >= 3 THEN
      wetness = wetness + 0.45
    ELSEIF bSuit(0) = 2 OR bSuit(1) = 2 OR bSuit(2) = 2 OR bSuit(3) = 2 THEN
      wetness = wetness + 0.20
    ENDIF
    FOR nj = 2 TO 14
      IF bRank(nj) >= 2 THEN wetness = wetness + 0.25 : EXIT FOR
    NEXT nj
    FOR nj = 0 TO 9
      rBit = (brMsk >> nj) AND 15
      kRun = (rBit AND 1) + ((rBit >> 1) AND 1) + ((rBit >> 2) AND 1) + ((rBit >> 3) AND 1)
      IF kRun >= 3 THEN wetness = wetness + 0.30 : EXIT FOR
    NEXT nj
    IF wetness > 1.0 THEN wetness = 1.0
  ENDIF

  MATH SET 0, nnIn()
  nnIn(0) = eq
  nnIn(1) = potOdds
  nnIn(2) = spr
  nnIn(3) = emaAgg
  nnIn(4) = emaFold
  IF dealer = 1 THEN nnIn(5) = 1.0
  IF pfAggressor = 1 THEN nnIn(6) = 1.0
  nnIn(7) = street / 3.0
  nnIn(8) = wetness
  nnIn(9) = momentum

  MATH V_MULT nnW1(), nnIn(), nnH1()
  MATH C_ADD nnH1(), nnB1(), nnH1()
  FOR nj = 0 TO 11
    nnH1(nj) = 2.0 / (1.0 + EXP(-2.0 * MIN(MAX(nnH1(nj), -15.0), 15.0))) - 1.0
  NEXT nj

  MATH V_MULT nnW2(), nnH1(), nnH2()
  MATH C_ADD nnH2(), nnB2(), nnH2()
  FOR nj = 0 TO 5
    nnH2(nj) = 2.0 / (1.0 + EXP(-2.0 * MIN(MAX(nnH2(nj), -15.0), 15.0))) - 1.0
  NEXT nj

  MATH V_MULT nnW3(), nnH2(), nnOut()
  MATH C_ADD nnOut(), nnB3(), nnOut()
  FOR nj = 0 TO 2
    nnOut(nj) = 2.0 / (1.0 + EXP(-2.0 * MIN(MAX(nnOut(nj), -15.0), 15.0))) - 1.0
  NEXT nj

  aggroMod   = nnOut(0)
  bluffDrive = nnOut(1)
  sizingMod  = nnOut(2)

  
  IF street = 0 AND bbLeft <= 10.0 AND aiStack > toCall AND pStack > 0 THEN
    IF toCall <= bbCur THEN
      thresh = 0.48 - (10.0 - bbLeft) * 0.015 - aggroMod * 0.05
      IF eq >= thresh THEN
        actOut = 2 : raiseAmt = effStack : EXIT SUB
      ELSEIF toCall = 0 THEN
        actOut = 1 : raiseAmt = 0 : EXIT SUB
      ELSE
        actOut = 0 : raiseAmt = 0 : EXIT SUB
      ENDIF
    ELSE
      IF eq >= (0.58 - (10.0 - bbLeft) * 0.015) THEN
        actOut = 1 : raiseAmt = 0 : EXIT SUB
      ELSE
        actOut = 0 : raiseAmt = 0 : EXIT SUB
      ENDIF
    ENDIF
  ENDIF

  effEq = MIN(0.98, eq + drawPot)

  
  IF streetRaises >= 1 THEN
    IF effEq >= 0.80 AND effStack > toCall THEN
      targetBet = pBet + INT((pot + toCall) * 0.75)
      IF targetBet < minRaiseTo THEN targetBet = minRaiseTo
      targetBet = (targetBet \ 10) * 10
      IF targetBet < minRaiseTo THEN targetBet = minRaiseTo
      IF targetBet > aiBet + effStack THEN targetBet = aiBet + effStack
      raiseAmt = targetBet - aiBet
      IF raiseAmt > toCall THEN actOut = 2 : EXIT SUB
    ENDIF
    IF effEq >= potOdds + 0.03 THEN
      actOut = 1 : raiseAmt = 0
    ELSE
      actOut = 0 : raiseAmt = 0
    ENDIF
    EXIT SUB
  ENDIF

  
  valueThresh = 0.64 - aggroMod * 0.12
  bluffChance = MAX(0.0, (bluffDrive + 0.35) * 0.35)

  betMult = 0.65 + sizingMod * 0.32
  IF betMult < 0.35 THEN betMult = 0.35
  IF betMult > 1.00 THEN betMult = 1.00

  mcSeed = (mcSeed * 1664525 + 1013904223) AND 2147483647
  roll = (mcSeed MOD 1000) / 1000.0

  ' Свободный ход (toCall = 0)
  IF toCall = 0 THEN
    IF effStack <= 0 OR pStack = 0 THEN actOut = 1 : raiseAmt = 0 : EXIT SUB
    wantBet = 0
    IF effEq >= valueThresh THEN
      wantBet = 1
    ELSEIF street <= 2 AND roll < bluffChance THEN
      wantBet = 1
    ENDIF

    IF wantBet = 1 THEN
      IF street = 0 THEN
        targetBet = INT(bbCur * (2.2 + MAX(0.0, sizingMod) * 0.6))
      ELSE
        targetBet = aiBet + INT(pot * betMult)
      ENDIF
      IF targetBet < minRaiseTo THEN targetBet = minRaiseTo
      targetBet = (targetBet \ 10) * 10
      IF targetBet < minRaiseTo THEN targetBet = minRaiseTo
      IF targetBet > aiBet + effStack THEN targetBet = aiBet + effStack
      raiseAmt = targetBet - aiBet
      IF raiseAmt > 0 THEN actOut = 2 : EXIT SUB
    ENDIF
    actOut = 1 : raiseAmt = 0 : EXIT SUB
  ENDIF

  
  IF effEq < potOdds - 0.04 THEN
    IF street <= 2 AND drawPot >= 0.12 AND bluffDrive > 0.55 AND effStack > toCall * 2.5 THEN
      mcSeed = (mcSeed * 1664525 + 1013904223) AND 2147483647
      roll = (mcSeed MOD 1000) / 1000.0
      IF roll < 0.25 THEN
        targetBet = pBet + INT((pot + toCall) * 0.65)
        IF targetBet < minRaiseTo THEN targetBet = minRaiseTo
        targetBet = (targetBet \ 10) * 10
        IF targetBet < minRaiseTo THEN targetBet = minRaiseTo
        IF targetBet > aiBet + effStack THEN targetBet = aiBet + effStack
        raiseAmt = targetBet - aiBet
        IF raiseAmt > toCall THEN actOut = 2 : EXIT SUB
      ENDIF
    ENDIF
    actOut = 0 : raiseAmt = 0 : EXIT SUB
  ENDIF

  
  IF effEq >= valueThresh + 0.06 AND effStack > toCall AND pStack > 0 THEN
    IF street = 0 THEN
      targetBet = INT(pBet * 2.4)
    ELSE
      targetBet = pBet + INT((pot + toCall) * betMult)
    ENDIF
    IF targetBet < minRaiseTo THEN targetBet = minRaiseTo
    targetBet = (targetBet \ 10) * 10
    IF targetBet < minRaiseTo THEN targetBet = minRaiseTo
    IF targetBet > aiBet + effStack THEN targetBet = aiBet + effStack
    raiseAmt = targetBet - aiBet
    IF raiseAmt > toCall THEN actOut = 2 : EXIT SUB
  ENDIF

  
  callMargin = -aggroMod * 0.03
  IF effEq >= potOdds + callMargin THEN
    actOut = 1 : raiseAmt = 0
  ELSE
    actOut = 0 : raiseAmt = 0
  ENDIF
END SUB

HybridNNData:
DATA   0.08,  -0.03,   0.23,   0.03,  -0.70,  -0.42,  -0.04,  -0.07,   0.01,  -0.53,   0.40,   0.21
DATA   0.08,   0.38,   0.23,  -0.51,   0.09,  -0.30,   0.26,  -0.15,  -0.12,  -0.37,   0.46,   0.06
DATA  -0.21,  -0.10,  -0.05,  -0.11,   0.23,  -0.04,   0.65,  -0.32,  -0.39,  -0.27,   0.29,   0.27
DATA  -0.00,  -0.18,  -0.29,  -0.05,   0.28,   0.19,  -0.12,  -0.13,  -0.08,  -0.15,   0.35,   0.16
DATA   0.29,   0.09,   0.09,   0.09,  -0.68,  -0.26,  -0.06,  -0.42,  -0.18,   0.42,  -0.19,   0.35
DATA  -0.41,   0.08,  -0.17,  -0.07,   0.24,  -0.01,  -0.25,  -0.35,   0.20,  -0.28,  -0.38,  -0.15
DATA  -0.34,   0.24,  -0.01,   0.03,   0.06,   0.36,   0.16,   0.01,   0.05,  -0.27,   0.01,   0.00
DATA  -0.40,   0.32,  -0.20,  -0.34,   0.24,   0.12,   0.25,  -0.19,  -0.16,  -0.11,  -0.71,  -0.59
DATA  -0.52,  -0.16,   0.14,  -0.44,  -0.22,   0.44,   0.01,   0.18,  -0.41,  -0.07,  -0.44,  -0.32
DATA   0.33,  -0.41,   0.02,  -0.03,  -0.21,  -0.43,   0.04,  -0.43,   0.06,   0.11,   0.40,  -0.28
DATA  -0.10,   0.29,  -0.24,  -0.31,   0.10,  -0.10,  -0.02,  -0.03,  -0.07,  -0.24,   0.05,  -0.04
DATA  -0.08,   0.26,  -0.07,   0.41,   0.30,  -0.06
DATA   0.35,  -0.47,  -0.30,  -0.12,   0.05,  -0.23
DATA   0.27,   0.13,  -0.20,  -0.06,  -0.18,   0.14
DATA   0.22,   0.37,   0.13,   0.22,  -0.46,   0.48
DATA  -0.30,   0.19,  -0.12,  -0.13,   0.31,   0.13
DATA   0.15,   0.09,  -0.37,  -0.27,  -0.06,   0.29
DATA  -0.24,   0.20,  -0.08,  -0.47,  -0.34,   0.16
DATA   0.60,   0.12,   0.27,   0.05,   0.21,   0.11
DATA  -0.07,   0.17,   0.02,   0.33,   0.10,  -0.23
DATA  -0.04,   0.53,   0.44,   0.19,   0.01,  -0.31
DATA   0.31,  -0.07,  -0.15,  -0.01,   0.19,   0.58
DATA   0.10,  -0.28,  -0.08,   0.28,   0.59,   0.02
DATA  -0.23,  -0.40,   0.16,  -0.13,  -0.09,   0.16
DATA  -0.07,   0.71,  -0.76
DATA  -0.13,   0.41,   0.15
DATA   0.17,  -0.08,   0.41
DATA   0.20,   0.02,   0.57
DATA   0.23,  -0.05,   0.05
DATA   0.32,  -0.21,   0.30
DATA   0.21,   0.21,  -0.38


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
  cr = (cVal MOD 13) + 2
  cs = cVal \ 13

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
  LOCAL ti, trk, tsc AS FLOAT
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
      EvalHand pCard(0), pCard(1), boardCnt, trk, tsc, cachedHand$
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
  PlaySfx 2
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
  IF pStack = 0 THEN EXIT SUB
  callVal = aiBet - pBet
  IF callVal < 0 THEN callVal = 0
  IF callVal > pStack THEN callVal = pStack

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
        emaFold = emaFold * 0.85 + 0.15
        aiStack = aiStack + pot
        pot = 0
        finFlag = 2
        EXIT SUB
      ELSEIF keyCh$ = "c" OR keyCh$ = "C" OR keyCh$ = " " OR keyCode = 13 THEN
        IF callVal = 0 THEN
          emaAgg = emaAgg * 0.95
          PlaySfx 2
          AddLog "PLAYER checks."
        ELSE
          emaAgg = emaAgg * 0.85
          emaFold = emaFold * 0.85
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
        IF callVal > 0 THEN
          emaFold = emaFold * 0.85
        ENDIF
        emaAgg = emaAgg * 0.85 + 0.15
        addVal = betVal - pBet
        IF addVal > pStack THEN addVal = pStack
        pStack = pStack - addVal
        pBet = pBet + addVal
        pot = pot + addVal
        raiseStep = MAX(raiseStep, pBet - aiBet)
        minRaiseTo = pBet + raiseStep
        streetRaises = streetRaises + 1
        IF street = 0 THEN pfAggressor = 0
        PlaySfx 1
        AddLog "PLAYER raises to $" + STR$(pBet) + "."
        EXIT SUB
      ENDIF
    ENDIF
  LOOP
END SUB

SUB AITurn(finFlag)
  LOCAL botAct, botRaise, callVal, maxAiAdd
  IF aiStack = 0 THEN EXIT SUB
  DrawStatusBar "AI_BOT THINKING..."
  FRAMEBUFFER COPY F, N

  callVal = pBet - aiBet
  IF callVal < 0 THEN callVal = 0
  IF callVal > aiStack THEN callVal = aiStack

  DecideAIAction botAct, botRaise

  IF street = 0 THEN PAUSE 220

  maxAiAdd = MIN(aiStack, (pBet + pStack) - aiBet)

  IF botAct = 0 AND callVal > 0 THEN
    PlaySfx 3
    AddLog "AI_BOT folds."
    pStack = pStack + pot
    pot = 0
    finFlag = 2
  ELSEIF botAct = 2 AND botRaise > callVal AND maxAiAdd > callVal THEN
    IF botRaise > maxAiAdd THEN botRaise = maxAiAdd
    aiStack = aiStack - botRaise
    aiBet = aiBet + botRaise
    pot = pot + botRaise
    raiseStep = MAX(raiseStep, aiBet - pBet)
    minRaiseTo = aiBet + raiseStep
    streetRaises = streetRaises + 1
    IF street = 0 THEN pfAggressor = 1
    PlaySfx 1
    AddLog "AI_BOT raises to $" + STR$(aiBet) + "."
  ELSE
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
  LOCAL stFlag, rankP, rankAi, bi, newC, startAiStack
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

  EvalHand pCard(0), pCard(1), 5, rankP, scoreP, nameP$
  EvalHand aiCard(0), aiCard(1), 5, rankAi, scoreAi, nameAi$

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
  emaAgg = 0.35
  emaFold = 0.40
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
DATA 99, 92, 86, 80, 76, 66, 62, 58, 56, 52, 48, 45, 42
DATA 88, 96, 82, 75, 70, 60, 54, 50, 46, 42, 38, 35, 32
DATA 80, 76, 92, 72, 68, 58, 50, 44, 40, 36, 32, 29, 26
DATA 74, 68, 65, 88, 66, 58, 50, 42, 36, 32, 28, 25, 22
DATA 68, 62, 58, 56, 84, 58, 52, 45, 38, 30, 26, 23, 20
DATA 58, 50, 46, 46, 48, 78, 50, 44, 38, 30, 24, 20, 17
DATA 52, 42, 38, 36, 40, 38, 72, 46, 40, 34, 26, 20, 16
DATA 48, 38, 32, 30, 32, 32, 34, 66, 42, 36, 28, 22, 16
DATA 44, 34, 28, 24, 26, 24, 28, 30, 60, 38, 32, 24, 18
DATA 40, 30, 24, 20, 18, 18, 22, 24, 26, 55, 34, 26, 20
DATA 36, 26, 20, 16, 14, 12, 14, 16, 20, 22, 50, 28, 22
DATA 32, 22, 16, 14, 12, 10, 10, 12, 14, 16, 18, 46, 24
DATA 28, 18, 14, 12, 10,  8,  8,  8, 10, 12, 14, 16, 42