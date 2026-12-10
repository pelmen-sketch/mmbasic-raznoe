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

CONST AI_TIME_MS = 1100
CONST MAX_STK    = 14
CONST MAX_MOV    = 16

DIM domA(27), domB(27), domPips(27), domDbl(27), bitM(27), suitMask(6), pairId(6, 6)
DIM nnW1(86, 23), nnB1(23), nnW2(23), nnB2
DIM nnAcc(23)

DIM hand(3), handCnt(3), missMask(3)
DIM playedMask, endL, endR, passCnt, curTurn, leadTurn
DIM scoreA, scoreB, eggPts, roundNum, matchOver, matchWinner

DIM chId(27), chA(27), chB(27), chDbl(27), chCnt, rootIdx
DIM pHandArr(6), pHandCnt, selCardIdx, selEndMode
DIM mId(MAX_MOV), mSide(MAX_MOV), mCnt

DIM sHand(MAX_STK * 4 + 3), sCnt(MAX_STK * 4 + 3), sMiss(MAX_STK * 4 + 3)
DIM sPlayed(MAX_STK), sEndL(MAX_STK), sEndR(MAX_STK), sPass(MAX_STK), sTurn(MAX_STK)
DIM sMId(MAX_STK * MAX_MOV + MAX_MOV), sMSide(MAX_STK * MAX_MOV + MAX_MOV), sMCnt(MAX_STK)
DIM sIdx(MAX_STK), sAlpha(MAX_STK), sBeta(MAX_STK), sBest(MAX_STK), sDepth(MAX_STK), sVal(MAX_STK)

DIM unkArr(20), unkCnt, rootScore(MAX_MOV), rootSims(MAX_MOV)
DIM tmpId(3), tmpCnt(3), tmpMiss(3), tmpRest(3), dealCand(20)
DIM mcSeed, sndOk, needRedraw
DIM k$ LENGTH 8, kAsc, mvI, chosenSide

SUB InitTables
  LOCAL i, a, b, idx, j
  FOR i = 0 TO 27
    bitM(i) = 1 << i
  NEXT i
  FOR a = 0 TO 6
    suitMask(a) = 0
  NEXT a
  idx = 0
  FOR a = 0 TO 6
    FOR b = a TO 6
      domA(idx) = a
      domB(idx) = b
      domPips(idx) = a + b
      IF a = b THEN domDbl(idx) = 1 ELSE domDbl(idx) = 0
      suitMask(a) = suitMask(a) OR bitM(idx)
      suitMask(b) = suitMask(b) OR bitM(idx)
      pairId(a, b) = idx
      pairId(b, a) = idx
      idx = idx + 1
    NEXT b
  NEXT a

  RESTORE DominoNNUEData
  FOR i = 0 TO 86
    FOR j = 0 TO 23
      READ nnW1(i, j)
    NEXT j
  NEXT i
  FOR j = 0 TO 23
    READ nnB1(j)
  NEXT j
  FOR j = 0 TO 23
    READ nnW2(j)
  NEXT j
  READ nnB2

  RANDOMIZE TIMER
  mcSeed = (INT(TIMER) AND 2147483647) OR 104729
END SUB

InitTables
InitSound
CLS ColrBG
FRAMEBUFFER CREATE
FRAMEBUFFER WRITE F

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
      PLAY BBC SOUND &H11, 2, 110, 1
    CASE 1
      PLAY BBC SOUND &H11, 1, 180, 2
    CASE 2
      PLAY BBC SOUND &H10, (-4), 2, 1
      PLAY BBC SOUND &H11, 1, 210, 1
      PLAY BBC SOUND 2, 1, 52, 2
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
FUNCTION PopCnt28(m)
  LOCAL c, v
  c = 0
  v = m AND &H0FFFFFFF
  DO WHILE v <> 0
    v = v AND (v - 1)
    c = c + 1
  LOOP
  PopCnt28 = c
END FUNCTION

FUNCTION CalcHandScore(m)
  LOCAL i, tot
  IF m = 0 THEN CalcHandScore = 0 : EXIT FUNCTION
  IF m = bitM(0) THEN CalcHandScore = 25 : EXIT FUNCTION
  IF m = bitM(27) THEN CalcHandScore = 50 : EXIT FUNCTION
  tot = 0
  FOR i = 0 TO 27
    IF (m AND bitM(i)) <> 0 THEN tot = tot + domPips(i)
  NEXT i
  CalcHandScore = tot
END FUNCTION

SUB GenMovesFlat(hMask, eL, eR, stkBase)
  LOCAL i, a, b, playable, canL, canR, cnt
  cnt = 0
  IF eL = -1 THEN
    FOR i = 0 TO 27
      IF (hMask AND bitM(i)) <> 0 THEN
        sMId(stkBase + cnt) = i
        sMSide(stkBase + cnt) = 2
        cnt = cnt + 1
      ENDIF
    NEXT i
    mCnt = cnt
    EXIT SUB
  ENDIF

  playable = hMask AND (suitMask(eL) OR suitMask(eR))
  IF playable = 0 THEN
    mCnt = 0
    EXIT SUB
  ENDIF

  FOR i = 0 TO 27
    IF (playable AND bitM(i)) <> 0 THEN
      a = domA(i)
      b = domB(i)
      canL = 0
      IF a = eL THEN canL = 1
      IF b = eL THEN canL = 1
      canR = 0
      IF a = eR THEN canR = 1
      IF b = eR THEN canR = 1
      IF canL = 1 THEN
        sMId(stkBase + cnt) = i
        sMSide(stkBase + cnt) = 0
        cnt = cnt + 1
      ENDIF
      IF canR = 1 THEN
        IF eL <> eR THEN
        sMId(stkBase + cnt) = i
        sMSide(stkBase + cnt) = 1
        cnt = cnt + 1
       ENDIF
      ENDIF
    ENDIF
  NEXT i
  mCnt = cnt
END SUB

SUB AutoSelectEnd
  LOCAL did, a, b, canL, canR
  IF pHandCnt = 0 OR selCardIdx >= pHandCnt OR endL = -1 THEN EXIT SUB
  did = pHandArr(selCardIdx)
  a = domA(did)
  b = domB(did)
  canL = 0 : canR = 0
  IF a = endL OR b = endL THEN canL = 1
  IF a = endR OR b = endR THEN canR = 1
  IF canL = 1 AND canR = 0 THEN
    selEndMode = 0
  ELSEIF canR = 1 AND canL = 0 THEN
    selEndMode = 1
  ENDIF
END SUB

SUB SyncPlayerState
  LOCAL i
  pHandCnt = 0
  FOR i = 0 TO 27
    IF (hand(0) AND bitM(i)) <> 0 THEN
      pHandArr(pHandCnt) = i
      pHandCnt = pHandCnt + 1
    ENDIF
  NEXT i
  IF selCardIdx >= pHandCnt THEN selCardIdx = MAX(0, pHandCnt - 1)
  GenMovesFlat(hand(0), endL, endR, 0)
  FOR i = 0 TO mCnt - 1
    mId(i) = sMId(i)
    mSide(i) = sMSide(i)
  NEXT i
  AutoSelectEnd
END SUB

SUB AddTileToChain(did, side)
  LOCAL i, a, b, tmp
  a = domA(did)
  b = domB(did)
  IF side = 2 THEN
    chId(0) = did
    chA(0) = a
    chB(0) = b
    chDbl(0) = domDbl(did)
    chCnt = 1
    rootIdx = 0
    endL = a
    endR = b
  ELSEIF side = 0 THEN
    FOR i = chCnt TO 1 STEP -1
      chId(i) = chId(i - 1)
      chA(i) = chA(i - 1)
      chB(i) = chB(i - 1)
      chDbl(i) = chDbl(i - 1)
    NEXT i
    IF a = endL THEN
      tmp = a : a = b : b = tmp
    ENDIF
    chId(0) = did
    chA(0) = a
    chB(0) = b
    chDbl(0) = domDbl(did)
    chCnt = chCnt + 1
    rootIdx = rootIdx + 1
    endL = a
  ELSE
    IF b = endR THEN
      tmp = a : a = b : b = tmp
    ENDIF
    chId(chCnt) = did
    chA(chCnt) = a
    chB(chCnt) = b
    chDbl(chCnt) = domDbl(did)
    chCnt = chCnt + 1
    endR = b
  ENDIF
END SUB
SUB DrawPips(cx, cy, val, stepPx, col)
  IF val = 0 THEN EXIT SUB
  IF (val AND 1) = 1 THEN
    BOX cx - 1, cy - 1, 2, 2, 0, col, col
  ENDIF
  IF val >= 2 THEN
    BOX cx - stepPx - 1, cy - stepPx - 1, 2, 2, 0, col, col
    BOX cx + stepPx - 1, cy + stepPx - 1, 2, 2, 0, col, col
  ENDIF
  IF val >= 4 THEN
    BOX cx + stepPx - 1, cy - stepPx - 1, 2, 2, 0, col, col
    BOX cx - stepPx - 1, cy + stepPx - 1, 2, 2, 0, col, col
  ENDIF
  IF val = 6 THEN
    BOX cx - stepPx - 1, cy - 1, 2, 2, 0, col, col
    BOX cx + stepPx - 1, cy - 1, 2, 2, 0, col, col
  ENDIF
END SUB

SUB DrawTileH(x, y, a, b, fgCol, bgCol)
  BOX x, y, 26, 13, 1, fgCol, bgCol
  LINE x + 13, y + 1, x + 13, y + 11, 1, fgCol
  DrawPips(x + 6, y + 6, a, 3, fgCol)
  DrawPips(x + 19, y + 6, b, 3, fgCol)
END SUB

SUB DrawTileV(x, y, a, b, fgCol, bgCol)
  BOX x, y, 13, 26, 1, fgCol, bgCol
  LINE x + 1, y + 13, x + 11, y + 13, 1, fgCol
  DrawPips(x + 6, y + 6, a, 3, fgCol)
  DrawPips(x + 6, y + 19, b, 3, fgCol)
END SUB

SUB DrawPlayerTile(x, y, a, b, isSel, canPlay)
  LOCAL fgCol, bgCol
  IF isSel = 1 THEN
    bgCol = ColrMid
    fgCol = ColrBG
  ELSEIF canPlay = 1 THEN
    bgCol = ColrPanel
    fgCol = ColrBright
  ELSE
    bgCol = ColrBG
    fgCol = ColrDim
  ENDIF
  BOX x, y, 22, 42, 1, fgCol, bgCol
  IF isSel = 1 THEN
    BOX x - 1, y - 1, 24, 44, 1, ColrBright
  ENDIF
  LINE x + 2, y + 21, x + 19, y + 21, 1, fgCol
  DrawPips(x + 11, y + 10, a, 5, fgCol)
  DrawPips(x + 11, y + 31, b, 5, fgCol)
END SUB
SUB DrawHeader
  BOX 0, 0, 320, 320, 1, ColrDim, ColrBG
  BOX 0, 0, 320, 18, 0, ColrMid, ColrMid
  TEXT 8, 9, "> PICOCALC_DOM // GAME.SYS", "LM", 1, 1, ColrBG, ColrMid
  TEXT 312, 9, "[ESC] EXIT", "RM", 1, 1, ColrBG, ColrMid
END SUB

SUB UpdateStatusBar(msg$, col)
  BOX 4, 302, 312, 15, 1, ColrDim, ColrPanel
  TEXT 10, 309, "SYS> " + msg$, "LM", 1, 1, col, ColrPanel
END SUB

SUB DrawBotCard(pIdx, bx, bw, title$, isPartner)
  LOCAL borderC, textC, mStr$, s
  IF curTurn = pIdx THEN
    borderC = ColrBright
  ELSEIF isPartner = 1 THEN
    borderC = ColrMid
  ELSE
    borderC = ColrErrFg
  ENDIF
  IF isPartner = 1 THEN textC = ColrBright ELSE textC = ColrErrFg

  BOX bx, 21, bw, 36, 1, borderC, ColrPanel
  IF curTurn = pIdx THEN BOX bx + 1, 22, bw - 2, 34, 1, borderC

  TEXT bx + 5, 29, title$, "LM", 1, 1, textC, ColrPanel
  TEXT bx + bw - 5, 29, STR$(handCnt(pIdx)) + "T", "RM", 1, 1, ColrBright, ColrPanel

  mStr$ = "NO:"
  FOR s = 0 TO 6
    IF (missMask(pIdx) AND (1 << s)) <> 0 THEN mStr$ = mStr$ + STR$(s)
  NEXT s
  IF mStr$ = "NO:" THEN mStr$ = "NO:-"
  TEXT bx + 5, 45, mStr$, "LM", 1, 1, ColrMid, ColrPanel
END SUB

SUB DrawTopHUD
  DrawBotCard(3, 4, 100, "MR_LEFT", 0)
  DrawBotCard(2, 108, 104, "PARTNER", 1)
  DrawBotCard(1, 216, 100, "MR_RIGHT", 0)
END SUB

SUB DrawSnakeBoard
  LOCAL i, dir, nextDir, cx, cy, w, h, fgC, bgC, isEnd, selDid, isVert, justTurned
  LOCAL tX(27), tY(27), tW(27), tH(27), tA(27), tB(27), tVert(27)
  LOCAL minX, maxX, minY, maxY, offX, offY, px, py, pw, ph

  BOX 4, 60, 312, 174, 1, ColrMid, ColrBG
  TEXT 10, 68, "USR+PRT:" + STR$(scoreA), "LM", 1, 1, ColrBright, ColrBG
  TEXT 160, 68, "R#" + STR$(roundNum) + " EGG:" + STR$(eggPts), "CM", 1, 1, ColrMid, ColrBG
  TEXT 310, 68, "AI_TEAM:" + STR$(scoreB), "RM", 1, 1, ColrErrFg, ColrBG
  LINE 8, 76, 312, 76, 1, ColrDim

  IF chCnt = 0 THEN
    TEXT 160, 148, ":: EMPTY_GRID ::", "CM", 1, 1, ColrDim, ColrBG
    EXIT SUB
  ENDIF

  TEXT 10, 225, "L:[" + STR$(endL) + "]", "LM", 1, 1, ColrBright, ColrBG
  TEXT 310, 225, "R:[" + STR$(endR) + "]", "RM", 1, 1, ColrBright, ColrBG

  isVert = chDbl(rootIdx)
  IF isVert = 1 THEN
    w = 13 : h = 26
  ELSE
    w = 26 : h = 13
  ENDIF
  tX(rootIdx) = 160 - w \ 2
  tY(rootIdx) = 100 - h \ 2
  tW(rootIdx) = w
  tH(rootIdx) = h
  tVert(rootIdx) = isVert
  tA(rootIdx) = chA(rootIdx)
  tB(rootIdx) = chB(rootIdx)

  dir = 0
  justTurned = 0
  FOR i = rootIdx + 1 TO chCnt - 1
    px = tX(i - 1) : py = tY(i - 1) : pw = tW(i - 1) : ph = tH(i - 1)
    nextDir = dir

    IF chDbl(i) = 1 THEN
      isVert = 1 : w = 13 : h = 26
    ELSE
      isVert = 0 : w = 26 : h = 13
    ENDIF

    IF dir = 0 THEN
      IF px + pw + 1 + w > 294 THEN
        dir = 1
        nextDir = 2
      ENDIF
    ELSEIF dir = 2 THEN
      IF px - 1 - w < 26 THEN
        dir = 1
        nextDir = 0
      ENDIF
    ENDIF

    IF dir = 1 THEN
      IF chDbl(i) = 1 OR tVert(i - 1) = 1 THEN
        IF nextDir = 2 THEN
          cx = px + pw - w
          tA(i) = chB(i)
          tB(i) = chA(i)
        ELSE
          cx = px
          tA(i) = chA(i)
          tB(i) = chB(i)
        ENDIF
        cy = py + (ph - 13) \ 2 + 27 + (13 - h) \ 2
        justTurned = 0
      ELSE
        isVert = 1 : w = 13 : h = 26
        IF nextDir = 2 THEN
          cx = px + pw - w
        ELSE
          cx = px
        ENDIF
        cy = py + ph + 1
        tA(i) = chA(i)
        tB(i) = chB(i)
        justTurned = 1
      ENDIF
    ELSEIF justTurned = 1 AND chDbl(i) = 1 THEN
      IF dir = 0 THEN
        cx = px
      ELSE
        cx = px + pw - w
      ENDIF
      cy = py + ph + 2
      tA(i) = chA(i)
      tB(i) = chB(i)
      justTurned = 0
    ELSEIF dir = 0 THEN
      cx = px + pw + 1
      IF justTurned = 1 THEN
        cy = py + ph - h
      ELSE
        cy = py + (ph - h) \ 2
      ENDIF
      tA(i) = chA(i)
      tB(i) = chB(i)
      justTurned = 0
    ELSE
      cx = px - w - 1
      IF justTurned = 1 THEN
        cy = py + ph - h
      ELSE
        cy = py + (ph - h) \ 2
      ENDIF
      tA(i) = chB(i)
      tB(i) = chA(i)
      justTurned = 0
    ENDIF

    tX(i) = cx
    tY(i) = cy
    tW(i) = w
    tH(i) = h
    tVert(i) = isVert
    dir = nextDir
  NEXT i

  dir = 2
  justTurned = 0
  FOR i = rootIdx - 1 TO 0 STEP -1
    px = tX(i + 1) : py = tY(i + 1) : pw = tW(i + 1) : ph = tH(i + 1)
    nextDir = dir

    IF chDbl(i) = 1 THEN
      isVert = 1 : w = 13 : h = 26
    ELSE
      isVert = 0 : w = 26 : h = 13
    ENDIF

    IF dir = 2 THEN
      IF px - 1 - w < 26 THEN
        dir = 3
        nextDir = 0
      ENDIF
    ELSEIF dir = 0 THEN
      IF px + pw + 1 + w > 294 THEN
        dir = 3
        nextDir = 2
      ENDIF
    ENDIF

    IF dir = 3 THEN
      IF chDbl(i) = 1 OR tVert(i + 1) = 1 THEN
        IF nextDir = 0 THEN
          cx = px
          tA(i) = chB(i)
          tB(i) = chA(i)
        ELSE
          cx = px + pw - w
          tA(i) = chA(i)
          tB(i) = chB(i)
        ENDIF
        cy = py + (ph - 13) \ 2 - 27 + (13 - h) \ 2
        justTurned = 0
      ELSE
        isVert = 1 : w = 13 : h = 26
        IF nextDir = 0 THEN
          cx = px
        ELSE
          cx = px + pw - w
        ENDIF
        cy = py - h - 1
        tA(i) = chA(i)
        tB(i) = chB(i)
        justTurned = 1
      ENDIF
    ELSEIF justTurned = 1 AND chDbl(i) = 1 THEN
      IF dir = 2 THEN
        cx = px + pw - w
      ELSE
        cx = px
      ENDIF
      cy = py - h - 2
      tA(i) = chA(i)
      tB(i) = chB(i)
      justTurned = 0
    ELSEIF dir = 2 THEN
      cx = px - w - 1
      IF justTurned = 1 THEN
        cy = py
      ELSE
        cy = py + (ph - h) \ 2
      ENDIF
      tA(i) = chA(i)
      tB(i) = chB(i)
      justTurned = 0
    ELSE
      cx = px + pw + 1
      IF justTurned = 1 THEN
        cy = py
      ELSE
        cy = py + (ph - h) \ 2
      ENDIF
      tA(i) = chB(i)
      tB(i) = chA(i)
      justTurned = 0
    ENDIF

    tX(i) = cx
    tY(i) = cy
    tW(i) = w
    tH(i) = h
    tVert(i) = isVert
    dir = nextDir
  NEXT i

  minX = 9999 : maxX = -9999
  minY = 9999 : maxY = -9999
  FOR i = 0 TO chCnt - 1
    IF tX(i) < minX THEN minX = tX(i)
    IF tX(i) + tW(i) > maxX THEN maxX = tX(i) + tW(i)
    IF tY(i) < minY THEN minY = tY(i)
    IF tY(i) + tH(i) > maxY THEN maxY = tY(i) + tH(i)
  NEXT i

  offX = 160 - (minX + maxX) \ 2
  offY = 149 - (minY + maxY) \ 2
  IF maxY + offY > 218 THEN offY = 218 - maxY
  IF minY + offY < 79 THEN offY = 79 - minY

  selDid = -1
  IF pHandCnt > 0 AND selCardIdx < pHandCnt THEN selDid = pHandArr(selCardIdx)

  FOR i = 0 TO chCnt - 1
    isEnd = 0
    IF i = 0 AND curTurn = 0 AND selDid >= 0 THEN
      IF (domA(selDid) = endL OR domB(selDid) = endL) AND (selEndMode = 0 OR endL = endR) THEN isEnd = 1
    ENDIF
    IF i = chCnt - 1 AND curTurn = 0 AND selDid >= 0 THEN
      IF (domA(selDid) = endR OR domB(selDid) = endR) AND (selEndMode = 1 AND endL <> endR) THEN isEnd = 1
    ENDIF

    IF isEnd = 1 THEN
      fgC = ColrBG : bgC = ColrBright
    ELSEIF i = 0 OR i = chCnt - 1 THEN
      fgC = ColrBright : bgC = ColrPanel
    ELSE
      fgC = ColrMid : bgC = ColrBG
    ENDIF

    cx = tX(i) + offX
    cy = tY(i) + offY

    IF tVert(i) = 1 THEN
      DrawTileV(cx, cy, tA(i), tB(i), fgC, bgC)
    ELSE
      DrawTileH(cx, cy, tA(i), tB(i), fgC, bgC)
    ENDIF
  NEXT i
END SUB

SUB DrawPlayerDock
  LOCAL i, x0, did, canP, isS, mStr$, s
  BOX 4, 237, 312, 62, 1, ColrDim, ColrPanel
  TEXT 10, 245, "USR_HAND", "LM", 1, 1, ColrBright, ColrPanel

  mStr$ = "NO:"
  FOR s = 0 TO 6
    IF (missMask(0) AND (1 << s)) <> 0 THEN mStr$ = mStr$ + STR$(s)
  NEXT s
  IF mStr$ = "NO:" THEN mStr$ = "NO:-"
  TEXT 118, 245, mStr$, "LM", 1, 1, ColrMid, ColrPanel

  IF selEndMode = 0 THEN
    TEXT 310, 245, "TARGET: LEFT", "RM", 1, 1, ColrBright, ColrPanel
  ELSE
    TEXT 310, 245, "TARGET: RIGHT", "RM", 1, 1, ColrBright, ColrPanel
  ENDIF

  IF pHandCnt = 0 THEN EXIT SUB
  x0 = 160 - (pHandCnt * 26) \ 2
  FOR i = 0 TO pHandCnt - 1
    did = pHandArr(i)
    canP = 0
    IF curTurn = 0 THEN
      IF endL = -1 THEN
        canP = 1
      ELSEIF (bitM(did) AND (suitMask(endL) OR suitMask(endR))) <> 0 THEN
        canP = 1
      ENDIF
    ENDIF
    IF i = selCardIdx THEN isS = 1 ELSE isS = 0
    DrawPlayerTile(x0 + i * 26, 253, domA(did), domB(did), isS, canP)
  NEXT i
END SUB

SUB DrawFullScreen
  DrawHeader
  DrawTopHUD
  DrawSnakeBoard
  DrawPlayerDock
END SUB
FUNCTION SearchDomAB(startD, maxDepth, alphaIn, betaIn)
  LOCAL d, retVal, pTurn, nxtP, hMask, b4, b16, mvIdx, did, mSd, a, b, nL, nR
  LOCAL s0, s1, s2, s3, sa, sb, gain, resA, evScore, evV, j, k, pNext, pPart, pPrev
  LOCAL wPart, wNext, wPrev, tmpSc, swapId, tmpSd, bestI, mb

  d = startD
  sDepth(d) = maxDepth
  sAlpha(d) = alphaIn
  sBeta(d) = betaIn

DomEnter:
  b4 = d * 4
  pTurn = sTurn(d)

  IF sPass(d) >= 4 THEN
    sa = CalcHandScore(sHand(b4)) + CalcHandScore(sHand(b4 + 2))
    sb = CalcHandScore(sHand(b4 + 1)) + CalcHandScore(sHand(b4 + 3))
    gain = sa + sb
    IF sa < sb THEN
      resA = 190 + gain * 2
    ELSEIF sb < sa THEN
      resA = -(190 + gain * 2)
    ELSE
      resA = 0
    ENDIF
    IF pTurn = 0 OR pTurn = 2 THEN retVal = resA ELSE retVal = -resA
    GOTO DomExit
  ENDIF

  IF sCnt(b4) = 0 OR sCnt(b4 + 2) = 0 THEN
    gain = CalcHandScore(sHand(b4 + 1)) + CalcHandScore(sHand(b4 + 3))
    IF gain < 10 THEN gain = 10
    resA = 220 + gain * 3
    IF pTurn = 0 OR pTurn = 2 THEN retVal = resA ELSE retVal = -resA
    GOTO DomExit
  ENDIF

  IF sCnt(b4 + 1) = 0 OR sCnt(b4 + 3) = 0 THEN
    gain = CalcHandScore(sHand(b4)) + CalcHandScore(sHand(b4 + 2))
    IF gain < 10 THEN gain = 10
    resA = 220 + gain * 3
    IF pTurn = 1 OR pTurn = 3 THEN retVal = resA ELSE retVal = -resA
    GOTO DomExit
  ENDIF

  IF sDepth(d) <= 0 OR d >= MAX_STK - 1 THEN
    FOR j = 0 TO 23
      nnAcc(j) = nnB1(j)
    NEXT j

    hMask = sHand(b4 + pTurn)
    FOR k = 0 TO 27
      IF (hMask AND bitM(k)) <> 0 THEN
        FOR j = 0 TO 23
          nnAcc(j) = nnAcc(j) + nnW1(k, j)
        NEXT j
      ENDIF
      IF (sPlayed(d) AND bitM(k)) <> 0 THEN
        FOR j = 0 TO 23
          nnAcc(j) = nnAcc(j) + nnW1(28 + k, j)
        NEXT j
      ENDIF
    NEXT k

    IF sEndL(d) <> -1 THEN
      a = 56 + sEndL(d)
      b = 56 + sEndR(d)
      FOR j = 0 TO 23
        nnAcc(j) = nnAcc(j) + nnW1(a, j)
      NEXT j
      IF a <> b THEN
        FOR j = 0 TO 23
          nnAcc(j) = nnAcc(j) + nnW1(b, j)
        NEXT j
      ENDIF
    ENDIF

    pNext = (pTurn + 1) AND 3
    pPart = (pTurn + 2) AND 3
    pPrev = (pTurn + 3) AND 3

    a = sMiss(b4 + pPart)
    b = sMiss(b4 + pNext)
    k = sMiss(b4 + pPrev)
    FOR mvIdx = 0 TO 6
      IF (a AND (1 << mvIdx)) <> 0 THEN
        FOR j = 0 TO 23
          nnAcc(j) = nnAcc(j) + nnW1(63 + mvIdx, j)
        NEXT j
      ENDIF
      IF (b AND (1 << mvIdx)) <> 0 THEN
        FOR j = 0 TO 23
          nnAcc(j) = nnAcc(j) + nnW1(70 + mvIdx, j)
        NEXT j
      ENDIF
      IF (k AND (1 << mvIdx)) <> 0 THEN
        FOR j = 0 TO 23
          nnAcc(j) = nnAcc(j) + nnW1(77 + mvIdx, j)
        NEXT j
      ENDIF
    NEXT mvIdx

    wPart = sCnt(b4 + pPart)
    wNext = sCnt(b4 + pNext)
    wPrev = sCnt(b4 + pPrev)
    FOR j = 0 TO 23
      nnAcc(j) = nnAcc(j) + (nnW1(84, j) * wPart + nnW1(85, j) * wNext + nnW1(86, j) * wPrev) \ 7
    NEXT j

    evScore = nnB2
    FOR j = 0 TO 23
      evV = nnAcc(j)
      IF evV > 0 THEN
        IF evV > 127 THEN evV = 127
        evScore = evScore + evV * nnW2(j)
      ENDIF
    NEXT j
    retVal = evScore \ 4096
    GOTO DomExit
  ENDIF

  b16 = d * MAX_MOV
  hMask = sHand(b4 + pTurn)
  GenMovesFlat(hMask, sEndL(d), sEndR(d), b16)
  sMCnt(d) = mCnt
  nxtP = (pTurn + 1) AND 3

  IF sMCnt(d) = 0 THEN
    sIdx(d) = -1
    FOR k = 0 TO 3
      sHand(b4 + 4 + k) = sHand(b4 + k)
      sCnt(b4 + 4 + k) = sCnt(b4 + k)
      sMiss(b4 + 4 + k) = sMiss(b4 + k)
    NEXT k
    IF sEndL(d) <> -1 THEN
      mb = (1 << sEndL(d)) OR (1 << sEndR(d))
      sMiss(b4 + 4 + pTurn) = sMiss(b4 + 4 + pTurn) OR mb
    ENDIF
    sPlayed(d + 1) = sPlayed(d)
    sEndL(d + 1) = sEndL(d)
    sEndR(d + 1) = sEndR(d)
    sPass(d + 1) = sPass(d) + 1
    sTurn(d + 1) = nxtP
    d = d + 1
    sDepth(d) = sDepth(d - 1) - 1
    sAlpha(d) = -sBeta(d - 1)
    sBeta(d) = -sAlpha(d - 1)
    GOTO DomEnter
  ENDIF

  FOR k = 0 TO sMCnt(d) - 2
    bestI = k
    did = sMId(b16 + k)
    tmpSc = domPips(did) + domDbl(did) * 10
    FOR j = k + 1 TO sMCnt(d) - 1
      a = domPips(sMId(b16 + j)) + domDbl(sMId(b16 + j)) * 10
      IF a > tmpSc THEN
        tmpSc = a
        bestI = j
      ENDIF
    NEXT j
    IF bestI <> k THEN
      swapId = sMId(b16 + k) : sMId(b16 + k) = sMId(b16 + bestI) : sMId(b16 + bestI) = swapId
      tmpSd = sMSide(b16 + k) : sMSide(b16 + k) = sMSide(b16 + bestI) : sMSide(b16 + bestI) = tmpSd
    ENDIF
  NEXT k

  sBest(d) = -99999
  sIdx(d) = 0

DomLoop:
  IF sIdx(d) >= sMCnt(d) THEN
    retVal = sBest(d)
    GOTO DomExit
  ENDIF

  b4 = d * 4
  b16 = d * MAX_MOV
  pTurn = sTurn(d)
  nxtP = (pTurn + 1) AND 3
  mvIdx = sIdx(d)
  did = sMId(b16 + mvIdx)
  mSd = sMSide(b16 + mvIdx)
  a = domA(did)
  b = domB(did)

  IF mSd = 2 THEN
    nL = a : nR = b
  ELSEIF mSd = 0 THEN
    IF a = sEndL(d) THEN nL = b ELSE nL = a
    nR = sEndR(d)
  ELSE
    nL = sEndL(d)
    IF a = sEndR(d) THEN nR = b ELSE nR = a
  ENDIF

  FOR k = 0 TO 3
    sHand(b4 + 4 + k) = sHand(b4 + k)
    sCnt(b4 + 4 + k) = sCnt(b4 + k)
    sMiss(b4 + 4 + k) = sMiss(b4 + k)
  NEXT k

  sHand(b4 + 4 + pTurn) = sHand(b4 + pTurn) XOR bitM(did)
  sCnt(b4 + 4 + pTurn) = sCnt(b4 + pTurn) - 1
  sPlayed(d + 1) = sPlayed(d) OR bitM(did)
  sEndL(d + 1) = nL
  sEndR(d + 1) = nR
  sPass(d + 1) = 0
  sTurn(d + 1) = nxtP

  d = d + 1
  sDepth(d) = sDepth(d - 1) - 1
  sAlpha(d) = -sBeta(d - 1)
  sBeta(d) = -sAlpha(d - 1)
  GOTO DomEnter

DomReturn:
  IF sIdx(d) = -1 THEN
    retVal = sVal(d)
    GOTO DomExit
  ENDIF
  IF sVal(d) > sBest(d) THEN sBest(d) = sVal(d)
  IF sBest(d) > sAlpha(d) THEN sAlpha(d) = sBest(d)
  IF sAlpha(d) >= sBeta(d) THEN
    retVal = sBest(d)
    GOTO DomExit
  ENDIF
  sIdx(d) = sIdx(d) + 1
  GOTO DomLoop

DomExit:
  IF d = startD THEN SearchDomAB = retVal : EXIT FUNCTION
  d = d - 1
  sVal(d) = -retVal
  GOTO DomReturn
END FUNCTION
FUNCTION NextRand(lim)
  mcSeed = (mcSeed * 1664525 + 1013904223) AND 2147483647
  NextRand = (mcSeed >> 8) MOD lim
END FUNCTION

FUNCTION DealValidWorld(botP)
  LOCAL i, j, k, used, cc, pick, did, mA, cA, hA, ok
  used = 0
  FOR k = 0 TO 2
    mA = tmpMiss(k)
    cA = tmpCnt(k)
    hA = 0
    FOR i = 0 TO cA - 1
      cc = 0
      FOR j = 0 TO unkCnt - 1
        IF (used AND bitM(j)) = 0 THEN
          did = unkArr(j)
          IF (mA AND ((1 << domA(did)) OR (1 << domB(did)))) = 0 THEN
            dealCand(cc) = j
            cc = cc + 1
          ENDIF
        ENDIF
      NEXT j
      IF cc = 0 THEN
        DealValidWorld = 0
        EXIT FUNCTION
      ENDIF
      pick = dealCand(NextRand(cc))
      used = used OR bitM(pick)
      hA = hA OR bitM(unkArr(pick))
    NEXT i
    sHand(tmpId(k)) = hA
  NEXT k
  sHand(botP) = hand(botP)
  DealValidWorld = 1
END FUNCTION

SUB DecideBotMove(botP, chosenDid, chosenSide)
  LOCAL i, j, k, unknownMask, deadline, did, mSd, a, b, nL, nR, nxtP, val, bestIdx, avgVal, bestAvg
  LOCAL rootCnt
  GenMovesFlat(hand(botP), endL, endR, 0)
  rootCnt = mCnt
  IF rootCnt = 0 THEN
    chosenDid = -1
    chosenSide = -1
    EXIT SUB
  ENDIF

  FOR i = 0 TO rootCnt - 1
    mId(i) = sMId(i)
    mSide(i) = sMSide(i)
    rootScore(i) = 0
    rootSims(i) = 0
  NEXT i

  IF rootCnt = 1 THEN
    chosenDid = mId(0)
    chosenSide = mSide(0)
    PAUSE 220
    EXIT SUB
  ENDIF

  unknownMask = &H0FFFFFFF XOR (hand(botP) OR playedMask)
  unkCnt = 0
  FOR i = 0 TO 27
    IF (unknownMask AND bitM(i)) <> 0 THEN
      unkArr(unkCnt) = i
      unkCnt = unkCnt + 1
    ENDIF
  NEXT i

  FOR k = 0 TO 2
    j = (botP + 1 + k) AND 3
    tmpId(k) = j
    tmpCnt(k) = handCnt(j)
    tmpMiss(k) = missMask(j)
    tmpRest(k) = PopCnt28(tmpMiss(k))
  NEXT k

  FOR i = 0 TO 1
    FOR j = i + 1 TO 2
      IF tmpRest(j) > tmpRest(i) THEN
        k = tmpId(i) : tmpId(i) = tmpId(j) : tmpId(j) = k
        k = tmpCnt(i) : tmpCnt(i) = tmpCnt(j) : tmpCnt(j) = k
        k = tmpMiss(i) : tmpMiss(i) = tmpMiss(j) : tmpMiss(j) = k
        k = tmpRest(i) : tmpRest(i) = tmpRest(j) : tmpRest(j) = k
      ENDIF
    NEXT j
  NEXT i

  deadline = INT(TIMER) + AI_TIME_MS
  nxtP = (botP + 1) AND 3

   DO WHILE TIMER < deadline
    IF DealValidWorld(botP) = 1 THEN
      FOR i = 0 TO rootCnt - 1
        did = mId(i)
        mSd = mSide(i)
        a = domA(did)
        b = domB(did)
        IF mSd = 2 THEN
          nL = a : nR = b
        ELSEIF mSd = 0 THEN
          IF a = endL THEN nL = b ELSE nL = a
          nR = endR
        ELSE
          nL = endL
          IF a = endR THEN nR = b ELSE nR = a
        ENDIF

        FOR k = 0 TO 3
          sHand(4 + k) = sHand(k)
          sCnt(4 + k) = handCnt(k)
          sMiss(4 + k) = missMask(k)
        NEXT k
        sHand(4 + botP) = sHand(4 + botP) XOR bitM(did)
        sCnt(4 + botP) = sCnt(4 + botP) - 1
        sPlayed(1) = playedMask OR bitM(did)
        sEndL(1) = nL
        sEndR(1) = nR
        sPass(1) = 0
        sTurn(1) = nxtP

        val = -SearchDomAB(1, 5, -99999, 99999)
        rootScore(i) = rootScore(i) + val
        rootSims(i) = rootSims(i) + 1
      NEXT i
    ENDIF
  LOOP

  bestIdx = 0
  bestAvg = -999999
  FOR i = 0 TO rootCnt - 1
    IF rootSims(i) > 0 THEN
      avgVal = (rootScore(i) * 100) \ rootSims(i)
    ELSE
      did = mId(i)
      avgVal = domPips(did) * 10 + domDbl(did) * 40
    ENDIF
    IF avgVal > bestAvg THEN
      bestAvg = avgVal
      bestIdx = i
    ENDIF
  NEXT i

  chosenDid = mId(bestIdx)
  chosenSide = mSide(bestIdx)
END SUB
SUB StartNewRound
  LOCAL deck(27), i, j, tmp, p, dMin
  FOR i = 0 TO 27
    deck(i) = i
  NEXT i
  FOR i = 0 TO 26
    j = i + INT(RND() * (28 - i))
    tmp = deck(i) : deck(i) = deck(j) : deck(j) = tmp
  NEXT i

  FOR p = 0 TO 3
    hand(p) = 0
    handCnt(p) = 7
    missMask(p) = 0
    FOR i = 0 TO 6
      hand(p) = hand(p) OR bitM(deck(p * 7 + i))
    NEXT i
  NEXT p

  playedMask = 0
  chCnt = 0
  endL = -1
  endR = -1
  passCnt = 0
  selCardIdx = 0
  selEndMode = 0

  IF roundNum = 1 THEN
    curTurn = 0
    FOR dMin = 1 TO 6
      tmp = pairId(dMin, dMin)
      FOR p = 0 TO 3
        IF (hand(p) AND bitM(tmp)) <> 0 THEN
          curTurn = p
          EXIT FOR
        ENDIF
      NEXT p
      IF (hand(curTurn) AND bitM(tmp)) <> 0 THEN EXIT FOR
    NEXT dMin
    IF (hand(curTurn) AND bitM(pairId(1, 1))) = 0 AND dMin > 6 THEN
      FOR p = 0 TO 3
        IF (hand(p) AND bitM(0)) <> 0 THEN curTurn = p : EXIT FOR
      NEXT p
    ENDIF
    leadTurn = curTurn
  ELSE
    curTurn = leadTurn
  ENDIF

  SyncPlayerState
  needRedraw = 1
END SUB

SUB ExecuteBotTurn
  LOCAL did, mSd, botName$
  SELECT CASE curTurn
    CASE 1 : botName$ = "MR_RIGHT"
    CASE 2 : botName$ = "PARTNER"
    CASE 3 : botName$ = "MR_LEFT"
  END SELECT

  DrawFullScreen
  UpdateStatusBar(botName$ + " THINKING...", ColrBright)
  FRAMEBUFFER COPY F, N

  DecideBotMove(curTurn, did, mSd)
  IF did = -1 THEN
    IF endL <> -1 THEN
      missMask(curTurn) = missMask(curTurn) OR (1 << endL) OR (1 << endR)
    ENDIF
    passCnt = passCnt + 1
    PlaySfx 3
    DrawFullScreen
    UpdateStatusBar(botName$ + " -> PASS!", ColrErrFg)
    FRAMEBUFFER COPY F, N
    PAUSE 550
    curTurn = (curTurn + 1) AND 3
  ELSE
    hand(curTurn) = hand(curTurn) XOR bitM(did)
    handCnt(curTurn) = handCnt(curTurn) - 1
    playedMask = playedMask OR bitM(did)
    AddTileToChain(did, mSd)
    passCnt = 0
    PlaySfx 2
    DrawFullScreen
    UpdateStatusBar(botName$ + " PLAYED [" + STR$(domA(did)) + ":" + STR$(domB(did)) + "]", ColrMid)
    FRAMEBUFFER COPY F, N
    PAUSE 320
    IF handCnt(curTurn) = 0 THEN
      FinishRound(curTurn, 0)
    ELSE
      curTurn = (curTurn + 1) AND 3
    ENDIF
  ENDIF
END SUB

SUB FinishRound(outPlayer, isFish)
  LOCAL sa, sb, pts, rWin, title$, subMsg$, fgC, bgC, pStr$
  sa = CalcHandScore(hand(0)) + CalcHandScore(hand(2))
  sb = CalcHandScore(hand(1)) + CalcHandScore(hand(3))

  IF isFish = 0 THEN
    IF outPlayer = 0 OR outPlayer = 2 THEN
      pts = sb
      IF pts = 0 THEN pts = 10
      pts = pts + eggPts
      eggPts = 0
      scoreB = scoreB + pts
      leadTurn = outPlayer
      rWin = 1
      title$ = ":: ROUND_WON ::"
      subMsg$ = "AI_TEAM +" + STR$(pts) + " PTS (TOTAL " + STR$(scoreB) + ")"
    ELSE
      pts = sa
      IF pts = 0 THEN pts = 10
      pts = pts + eggPts
      eggPts = 0
      scoreA = scoreA + pts
      leadTurn = outPlayer
      rWin = -1
      title$ = ":: ROUND_LOST ::"
      subMsg$ = "USR+PRT +" + STR$(pts) + " PTS (TOTAL " + STR$(scoreA) + ")"
    ENDIF
  ELSE
    pts = sa + sb
    IF sa < sb THEN
      pts = pts + eggPts
      eggPts = 0
      scoreB = scoreB + pts
      leadTurn = (leadTurn + 1) AND 3
      rWin = 1
      title$ = ":: FISH_WON (" + STR$(sa) + "<" + STR$(sb) + ") ::"
      subMsg$ = "AI_TEAM +" + STR$(pts) + " PTS (TOTAL " + STR$(scoreB) + ")"
    ELSEIF sb < sa THEN
      pts = pts + eggPts
      eggPts = 0
      scoreA = scoreA + pts
      leadTurn = (leadTurn + 1) AND 3
      rWin = -1
      title$ = ":: FISH_LOST (" + STR$(sa) + ">" + STR$(sb) + ") ::"
      subMsg$ = "USR+PRT +" + STR$(pts) + " PTS (TOTAL " + STR$(scoreA) + ")"
    ELSE
      eggPts = eggPts + pts
      leadTurn = (leadTurn + 1) AND 3
      rWin = 0
      title$ = ":: FISH_DRAW (" + STR$(sa) + "=" + STR$(sb) + ") ::"
      subMsg$ = "EGG STORED: " + STR$(eggPts) + " PTS!"
    ENDIF
  ENDIF

  DrawFullScreen
  IF rWin >= 0 THEN
    fgC = ColrBright : bgC = ColrPanel
    PlaySfx 4
  ELSE
    fgC = ColrErrFg : bgC = ColrErrBg
    PlaySfx 5
  ENDIF

  BOX 26, 94, 268, 102, 0, bgC, bgC
  BOX 28, 96, 264, 98, 1, fgC, bgC
  TEXT 160, 118, title$, "CM", 1, 1, fgC, bgC
  TEXT 160, 140, subMsg$, "CM", 1, 1, ColrBright, bgC
  pStr$ = "HANDS: USR=" + STR$(CalcHandScore(hand(0))) + " PRT=" + STR$(CalcHandScore(hand(2))) + " AI=" + STR$(sb)
  TEXT 160, 160, pStr$, "CM", 1, 1, ColrMid, bgC
  TEXT 160, 180, "[SPACE] CONTINUE  [ESC] EXIT", "CM", 1, 1, ColrMid, bgC
  FRAMEBUFFER COPY F, N
  PAUSE 200

  DO
    k$ = INKEY$
    IF k$ <> "" THEN
      kAsc = ASC(k$)
      IF kAsc = 27 THEN ExitGame
      IF k$ = " " OR kAsc = 13 THEN EXIT DO
    ENDIF
    PAUSE 15
  LOOP

  IF scoreB >= 101 THEN
    matchOver = 1 : matchWinner = 1
  ELSEIF scoreA >= 101 THEN
    matchOver = 1 : matchWinner = -1
  ELSE
    roundNum = roundNum + 1
    StartNewRound
  ENDIF
END SUB

SUB ShowMatchEndModal
  DrawFullScreen
  IF matchWinner = 1 THEN
    BOX 26, 94, 268, 102, 0, ColrPanel, ColrPanel
    BOX 28, 96, 264, 98, 1, ColrBright, ColrPanel
    TEXT 160, 120, ":: MATCH_VICTORY ::", "CM", 1, 1, ColrBright, ColrPanel
    TEXT 160, 144, "AI TEAM IS GOAT (" + STR$(scoreB) + " PTS)!", "CM", 1, 1, ColrBright, ColrPanel
    TEXT 160, 174, "[SPACE] NEW MATCH  [ESC] EXIT", "CM", 1, 1, ColrMid, ColrPanel
    UpdateStatusBar("MATCH_WON", ColrBright)
    PlaySfx 4
  ELSE
    BOX 26, 94, 268, 102, 0, ColrErrBg, ColrErrBg
    BOX 28, 96, 264, 98, 1, ColrErrFg, ColrErrBg
    TEXT 160, 120, ":: MATCH_DEFEAT ::", "CM", 1, 1, ColrErrFg, ColrErrBg
    TEXT 160, 144, "YOUR TEAM IS GOAT (" + STR$(scoreA) + " PTS)!", "CM", 1, 1, ColrBright, ColrErrBg
    TEXT 160, 174, "[SPACE] RETRY      [ESC] EXIT", "CM", 1, 1, ColrMid, ColrErrBg
    UpdateStatusBar("MATCH_LOST", ColrErrFg)
    PlaySfx 5
  ENDIF
  FRAMEBUFFER COPY F, N
  PAUSE 200

  DO
    k$ = INKEY$
    IF k$ <> "" THEN
      kAsc = ASC(k$)
      IF kAsc = 27 THEN ExitGame
      IF k$ = " " OR kAsc = 13 THEN EXIT DO
    ENDIF
    PAUSE 15
  LOOP
END SUB
DO
  scoreA = 0
  scoreB = 0
  eggPts = 0
  roundNum = 1
  matchOver = 0
  matchWinner = 0
  StartNewRound

  DO
    IF passCnt >= 4 THEN
      FinishRound(curTurn, 1)
      IF matchOver = 1 THEN EXIT DO
      CONTINUE DO
    ENDIF

    IF curTurn <> 0 THEN
      ExecuteBotTurn
      IF matchOver = 1 THEN EXIT DO
      CONTINUE DO
    ENDIF

    SyncPlayerState
    IF mCnt = 0 THEN
      DrawFullScreen
      UpdateStatusBar("NO MOVES! PRESS [SPACE] TO PASS", ColrErrFg)
      FRAMEBUFFER COPY F, N
      DO
        k$ = INKEY$
        IF k$ <> "" THEN
          kAsc = ASC(k$)
          IF kAsc = 27 THEN ExitGame
          IF k$ = " " OR kAsc = 13 THEN EXIT DO
        ENDIF
        PAUSE 15
      LOOP
      IF endL <> -1 THEN
        missMask(0) = missMask(0) OR (1 << endL) OR (1 << endR)
      ENDIF
      passCnt = passCnt + 1
      PlaySfx 3
      curTurn = 1
      needRedraw = 1
      CONTINUE DO
    ENDIF

    IF needRedraw = 1 THEN
      DrawFullScreen
      UpdateStatusBar("YOUR TURN [USR]", ColrBright)
      FRAMEBUFFER COPY F, N
      needRedraw = 0
    ENDIF

    k$ = INKEY$
    IF k$ <> "" THEN
      kAsc = ASC(k$)
      IF kAsc = 27 THEN ExitGame

      IF k$ = "a" OR k$ = "A" OR kAsc = 130 THEN
        IF pHandCnt > 0 THEN
          selCardIdx = (selCardIdx + pHandCnt - 1) MOD pHandCnt
          AutoSelectEnd
          needRedraw = 1
          PlaySfx 0
        ENDIF
      ELSEIF k$ = "d" OR k$ = "D" OR kAsc = 131 THEN
        IF pHandCnt > 0 THEN
          selCardIdx = (selCardIdx + 1) MOD pHandCnt
          AutoSelectEnd
          needRedraw = 1
          PlaySfx 0
        ENDIF
      ELSEIF k$ = "w" OR k$ = "W" OR kAsc = 128 OR k$ = "1" THEN
        selEndMode = 0
        needRedraw = 1
        PlaySfx 0
      ELSEIF k$ = "s" OR k$ = "S" OR kAsc = 129 OR k$ = "2" THEN
        selEndMode = 1
        needRedraw = 1
        PlaySfx 0
      ELSEIF k$ = "r" OR k$ = "R" THEN
        matchOver = 1
        matchWinner = -1
        EXIT DO
     ELSEIF k$ = " " OR kAsc = 13 THEN
        IF pHandCnt > 0 THEN
          kAsc = pHandArr(selCardIdx)
          chosenSide = -1
          FOR mvI = 0 TO mCnt - 1
            IF mId(mvI) = kAsc THEN
              IF endL = -1 THEN
                chosenSide = mSide(mvI)
                EXIT FOR
              ELSEIF endL = endR THEN
                chosenSide = mSide(mvI)
                EXIT FOR
              ELSEIF mSide(mvI) = selEndMode THEN
                chosenSide = mSide(mvI)
                EXIT FOR
              ELSEIF chosenSide = -1 THEN
                chosenSide = mSide(mvI)
              ENDIF
            ENDIF
          NEXT mvI

         IF chosenSide >= 0 THEN
            hand(0) = hand(0) XOR bitM(kAsc)
            handCnt(0) = handCnt(0) - 1
            playedMask = playedMask OR bitM(kAsc)
            AddTileToChain(kAsc, chosenSide)
            passCnt = 0
            PlaySfx 2
            IF handCnt(0) = 0 THEN
              FinishRound(0, 0)
              IF matchOver = 1 THEN EXIT DO
            ELSE
              curTurn = 1
              SyncPlayerState
              DrawFullScreen
              UpdateStatusBar("PLAYED [" + STR$(domA(kAsc)) + ":" + STR$(domB(kAsc)) + "]", ColrMid)
              FRAMEBUFFER COPY F, N
              needRedraw = 1
            ENDIF
          ELSE
            PlaySfx 1
          ENDIF
        ENDIF
      ENDIF
    ENDIF

    PAUSE 15
  LOOP UNTIL matchOver = 1

  ShowMatchEndModal
LOOP

DominoNNUEData:
DATA -1, 0, -8, 10, -3, 3, 6, 15, -6, 17, 1, 6, 2, -13, -1, -30, 2, -2, 3, -3, 7, -66, -7, -7
DATA -2, 5, -3, 8, -7, -1, 2, 10, 9, 12, -1, -2, -8, 0, -3, -47, 1, -24, 4, -5, -2, -29, 2, -4
DATA -22, -5, -3, 10, 7, 2, 2, 9, -6, 12, -1, -1, 6, 2, -3, -47, 1, 0, 4, -5, -3, -28, 1, -7
DATA -3, -2, 0, 9, -10, 2, 2, 10, -4, 12, -1, -1, 4, -1, 14, -50, 1, -2, 4, -6, -4, -30, 3, -45
DATA -2, 1, -1, 7, -12, 2, 0, 10, -6, 14, 21, -2, 2, 2, -5, -46, 1, 0, 4, -7, -9, -28, 6, -3
DATA -2, 0, -2, 8, -10, 2, 25, 11, -5, 14, -2, -3, 4, 4, -4, -47, 0, -2, -10, -6, -4, -29, 7, -6
DATA -5, 0, -5, -6, -6, -14, 4, 11, -6, 21, -1, -2, 2, -2, -2, -48, -29, 0, 4, -4, -2, -27, 0, -8
DATA 1, 1, 10, 8, -2, 5, 5, -5, 12, -2, 1, -10, -1, -14, -2, -36, 1, -27, 8, -5, 12, -42, -4, 6
DATA -24, 2, 7, 5, 9, 7, 2, -4, 9, -3, -1, -1, -6, -5, -3, -48, 1, -23, 4, -8, -1, -28, 1, 1
DATA 0, 4, 10, 5, -4, 5, 2, -5, 10, -4, -1, -1, -4, -3, 15, -47, 0, -24, 4, -7, 3, -29, 4, -16
DATA -1, 4, 6, 2, -5, 5, 0, -4, 10, -6, 23, -2, -5, -6, -5, -48, 0, -23, 3, -9, -6, -26, 4, 3
DATA 0, 4, 8, 3, -5, 7, 26, -4, 12, -6, -3, -2, -2, -3, -6, -48, -1, -26, -10, -7, 1, -28, 4, 1
DATA 0, 3, 8, -11, -2, -10, 2, -5, 12, 3, 0, -2, 2, -9, -2, -49, -28, -26, 5, -8, 0, -29, -2, -1
DATA -30, 1, 8, 7, 19, 8, 5, -4, -7, 2, 2, 1, -1, -9, -1, -37, 1, -2, 3, -4, 5, -42, -7, -3
DATA -25, 1, 10, 6, 10, 8, 1, -5, -6, -4, 0, -1, 3, -4, 15, -49, 0, 0, 4, -9, 2, -28, 3, -23
DATA -25, 2, 8, 4, 11, 11, -1, -6, -7, 0, 24, -1, 4, -3, -3, -48, 1, 0, 2, -9, -5, -26, 5, 1
DATA -28, 0, 7, 6, 12, 11, 24, -5, -7, -1, 0, -2, 5, -1, -3, -47, 0, -1, -12, -8, -1, -30, 6, 0
DATA -29, 2, 6, -11, 14, -10, 2, -5, -7, 8, 1, -3, 2, -8, -1, -49, -28, -1, 3, -9, 1, -27, 3, 0
DATA 0, 2, 16, 5, -1, 7, 3, -4, -6, -1, 1, -1, 0, -7, 26, -37, 0, -2, 3, -6, 6, -46, -5, -28
DATA -1, 3, 11, 2, -6, 8, 0, -5, -5, -3, 26, -1, 4, -4, 19, -48, 1, -1, 2, -10, -4, -28, 13, -22
DATA -1, 1, 12, 3, -5, 7, 23, -4, -4, -3, -1, -1, 4, -2, 20, -49, 0, -2, -14, -7, -2, -28, 13, -22
DATA -2, 6, 11, -15, -2, -9, 3, -5, -6, 2, 0, -1, 3, -9, 23, -49, -25, -1, 4, -6, -3, -28, 5, -25
DATA 0, -2, 7, 3, -4, 8, 1, -5, -7, -4, 36, -1, -3, -5, -5, -35, 0, 0, 3, -5, -1, -42, -7, 3
DATA -2, 2, 8, 1, -7, 12, 23, -5, -7, -4, 26, -2, 2, -1, -6, -47, -1, 0, -15, -9, -5, -28, 12, 1
DATA -3, 7, 4, -16, -2, -11, 1, -6, -6, 4, 29, -3, 1, -6, -1, -50, -27, -1, 3, -12, -4, -28, 8, 0
DATA 0, -5, 11, 4, -3, 6, 32, -4, -7, -1, -1, 2, -5, -4, -5, -37, -1, -1, -24, -6, 4, -47, -5, -2
DATA -3, 5, 6, -18, -1, -11, 28, -5, -7, 5, -1, -3, 3, -5, -2, -50, -27, 0, -16, -6, -1, -27, 9, -1
DATA 4, -5, 8, -27, 4, -15, 3, -7, -13, 13, -3, 7, -7, -50, -1, -35, -47, 2, 7, -17, 13, -58, -14, 8
DATA 2, 4, 5, 2, 1, 2, 0, 0, -1, 4, 0, 4, 5, -4, 1, 5, 1, 1, 0, 6, 4, 3, 1, 3
DATA 1, 3, -1, 0, 1, -2, -3, 0, 0, 1, -1, 1, -7, 4, 0, 4, 1, 0, -1, 4, 0, 3, 4, 1
DATA 0, -3, 0, 1, -1, 0, -3, -1, -2, 1, -1, 2, 5, 4, -1, 3, 1, 2, 0, 3, 2, 4, -1, 1
DATA 1, -1, 0, 0, -2, -1, -2, -1, -1, 0, -1, 2, 3, 3, 2, 3, 1, 1, 0, 2, 0, 3, 0, -1
DATA 0, -1, 0, 0, -1, -1, -2, 0, 0, 2, 1, 2, 3, 2, 0, 3, 1, 1, 0, 3, -1, 4, 1, 2
DATA 1, -1, 1, 1, 0, 0, 0, -1, -1, 2, -1, 1, 2, 3, -1, 3, 1, 2, -1, 3, 2, 3, 2, 0
DATA 3, 0, 1, 1, 1, -3, -2, 0, -1, 2, -1, 1, 3, 3, -1, 3, 0, 2, -1, 2, 1, 4, 1, 1
DATA 3, 1, 1, 1, 2, 2, 0, -1, -5, 1, 1, 0, 0, 0, 1, 7, 1, -3, 1, 5, 6, 3, 1, 3
DATA 1, 0, -2, 0, 2, 0, -2, -3, 0, -3, -1, 2, -5, 4, -1, 2, 1, 0, 0, 2, 0, 3, 2, 1
DATA 2, 1, -2, 0, 3, 0, -2, -2, 1, -2, -2, 2, -5, 4, 2, 4, 0, -1, 0, 3, 1, 2, 1, 1
DATA 2, 1, -2, -1, 2, -1, -1, -1, 0, -3, 1, 2, -5, 3, 0, 2, 0, -1, -1, 1, -1, 4, 1, 2
DATA 2, 1, -1, -1, 1, 1, 0, -2, 2, -2, -1, 1, -4, 4, 0, 4, 1, -2, -1, 3, 1, 2, 0, 2
DATA 3, 2, -1, 0, 2, -4, -2, -3, 1, -1, -1, 1, -4, 3, 0, 3, 0, -1, 0, 2, 1, 3, 3, 1
DATA -4, -1, 0, 0, -5, -1, 0, 0, -1, 0, 0, 2, 0, 0, 1, 6, 1, 1, 0, 3, 5, 1, -2, 2
DATA -1, -3, 0, 0, 1, 1, -2, -3, -1, -1, -2, 1, 3, 2, 1, 3, 1, 2, 1, 2, 1, 3, 0, 1
DATA 0, 0, 0, 0, 2, 2, -1, -2, -1, 1, 1, 1, 3, 1, 1, 3, 1, 1, 0, 3, 0, 4, 0, 2
DATA -1, -1, -1, 0, 2, 1, 0, -2, -1, -1, 0, 1, 1, 2, 1, 2, 1, 1, -1, 0, 1, 3, 0, 1
DATA -2, 1, -1, -1, -2, -7, -2, -2, 0, -1, -1, 1, 4, 2, 0, 3, 0, 2, 1, 2, 1, 3, -1, 3
DATA 1, -3, -1, 0, 3, 1, 1, 0, -2, -1, 0, 2, -1, -1, -1, 6, 0, 1, 0, 4, 4, 2, -2, -3
DATA 1, 0, 1, 0, 1, 1, -2, -2, -1, 1, 2, 1, 3, 1, 3, 2, 1, 1, -1, 2, 0, 3, 1, -1
DATA 2, -1, 0, 0, 1, 1, 0, -2, -1, -1, -1, 1, 1, 1, 2, 2, 1, 1, -1, 2, 0, 4, 0, 0
DATA 2, 0, 0, -1, 0, -5, -2, -2, -1, -2, -1, 3, 1, 3, 1, 2, 0, 2, 0, 3, 0, 4, 0, -1
DATA 1, -5, -2, -1, 0, 0, -1, -1, -1, -1, 1, 2, -4, 0, -1, 5, 1, 1, 0, 3, 4, 3, -3, 1
DATA 1, 0, 0, 0, 0, 1, 1, -2, -2, -2, 1, 1, 1, 3, -1, 3, 1, 1, -2, 3, -1, 2, -1, 2
DATA 2, 0, -1, -1, 1, -4, -1, -2, -1, 0, 1, 1, 3, 3, 0, 2, -1, 2, 1, 1, 0, 3, 0, 2
DATA 1, -6, -2, 0, 0, -1, 3, 0, -2, -2, -2, 2, -5, -1, -1, 5, 0, 1, 0, 5, 3, 3, 0, 1
DATA 2, 0, -1, -1, 0, -6, 0, -2, -1, -2, -2, 1, 0, 6, 0, 2, -2, 3, -1, 3, 1, 3, 1, 2
DATA 0, -8, -1, 0, 3, 3, 0, 1, -2, -1, 1, 4, -5, -7, 2, 4, -6, -1, 0, 3, 8, 2, -3, 3
DATA -17, -4, 24, -12, 6, 2, 2, 39, -5, -20, 2, -10, -2, 5, 3, -5, -22, -17, -6, -9, 0, -8, 1, -1
DATA -15, -1, -7, -5, -3, 3, 2, 0, 31, 1, 2, -7, 5, 2, 3, -4, -19, 33, -7, -4, -7, -1, 5, -17
DATA 44, 0, -4, -10, -70, 4, 4, -2, -4, 0, 2, -10, 2, 4, 1, -4, -22, -19, -6, -5, -7, 0, 7, -12
DATA -18, 2, -12, -7, 2, 5, 7, 3, -6, 13, 2, -9, -1, 1, -77, -4, -21, -17, -5, -3, -9, 0, 0, 27
DATA -18, 2, -2, -3, 1, 5, 9, 2, -6, 7, -54, -9, -3, 1, 5, -6, -23, -20, -3, -2, 3, -3, -5, -19
DATA -18, 0, -6, -4, 0, 2, -40, 1, -5, 3, 5, -9, -1, 6, 4, -5, -22, -18, 43, -4, -4, -1, 2, -15
DATA -19, 10, -6, 30, -12, -16, 4, 1, -3, -16, 0, -11, 10, -13, -4, -4, 34, -20, -6, -3, -9, -2, 17, -16
DATA 1, -11, -2, -3, 11, -9, 5, -4, -2, -14, 5, -1, 3, 8, 7, 6, -6, -5, -1, 8, 2, 3, -9, 5
DATA -4, 3, 3, -1, -5, -6, -2, -4, 10, 7, 0, -2, -35, 11, 2, 7, -4, 13, 0, 12, 0, 2, -6, -1
DATA 12, -13, 1, 0, 0, 1, 0, -3, -1, 5, 0, 2, 2, 4, 1, 6, -4, -5, -2, 10, 1, 3, -5, 0
DATA -1, -14, -3, 0, 1, 0, 2, -1, 1, 4, 1, 0, 2, 0, -8, 5, -4, -2, -2, 9, 2, 3, -5, 7
DATA 1, -8, 0, 1, 3, -1, 1, -1, 0, 2, -10, 0, 0, -5, 2, 5, -3, -3, -1, 9, 4, 4, -3, -2
DATA 0, -8, -2, 1, 4, 2, -15, -1, 0, 5, 2, 2, 1, -5, 4, 5, -2, -2, 0, 8, 0, 4, -6, 3
DATA 0, -10, -2, -4, 0, 10, -3, -1, 1, -3, -3, 1, -5, -2, 2, 6, 13, 0, -2, 9, 2, 3, -3, 4
DATA -2, 12, 1, 0, -5, -1, -1, 9, 3, 9, -1, 5, 2, 0, -2, -4, 4, 1, 1, -4, -8, -6, 4, 0
DATA 4, 7, -2, 0, 11, 1, -1, 0, -5, -2, -1, 4, 12, -9, 3, -4, 1, -11, 1, -4, -13, -1, 2, 0
DATA -11, 13, 1, 0, -3, -3, 0, -1, 3, -3, -1, 5, 3, -2, 4, -4, 2, 2, 2, -3, -10, -4, 3, 3
DATA 2, 10, 0, -1, 1, -2, -1, -2, 0, -6, -1, 4, 2, 1, 7, -4, 2, 1, 1, -2, -14, -3, 2, -4
DATA 4, 11, 1, -2, 2, -1, -2, -3, 1, -1, 1, 6, 4, 5, -2, -3, 5, 5, 2, -1, -21, -2, 1, 5
DATA 2, 9, 1, -1, -1, 1, 9, -3, 2, -2, -3, 6, 3, 4, 1, -4, 1, 3, 1, -4, -12, -4, 5, 1
DATA 0, 11, 2, 8, -1, -10, -1, -3, -1, 1, 0, 4, 6, 1, 3, -2, -11, 0, 1, 0, -13, -5, 4, 1
DATA -2, 5, 4, -1, 1, -1, 0, 7, 1, -5, 1, -25, 0, 0, -2, 0, 1, 1, 0, 1, 4, -3, 8, 2
DATA 1, 5, 0, -1, 2, -1, 0, 1, 4, 0, 1, -30, 10, -6, 1, -1, 3, 5, 1, -1, 6, 1, 5, 1
DATA 7, 5, -1, 0, 8, 3, -1, -1, -3, 1, -1, -25, 0, -1, -2, 1, 1, 4, 1, 3, 6, 2, 7, 1
DATA 2, 7, -4, 1, -3, 1, -1, -1, -1, -1, 0, -24, 0, 1, 4, 0, 2, 3, 1, 0, 7, 1, 2, 9
DATA 4, 4, -3, 3, 1, 0, -2, -4, -3, -4, -6, -33, -2, 1, 0, 0, 0, 4, 2, 0, 7, 2, 1, 4
DATA 5, -2, -1, 0, 2, 0, -6, -3, -2, 1, 1, -38, 0, 6, -1, 0, 1, 2, 0, 0, 6, 0, -1, 2
DATA 0, 2, -3, 6, 2, -13, 0, -2, -3, -1, 3, -32, 1, -3, 0, -2, 4, 0, -1, 1, 2, 1, 9, -2
DATA 9, -21, 14, 16, 14, -13, 22, -17, -21, 23, 19, 12, -17, -31, 17, 22, 8, 11, 19, -5, 11, 36, -16, 12
DATA -15, 14, -7, -15, -11, 16, -9, 7, -5, -12, -15, 0, 15, -6, -12, -35, -11, -8, -10, -83, -84, 22, 16, -16
DATA -14, 16, -20, -19, -12, 17, -10, 12, 5, -17, -15, -54, 17, -3, -13, -22, -11, -10, -19, -51, 14, 19, 18, -21
DATA 4, 9, 7, 6, 8, 11, 11, 8, 4, 8, 8, 4, 10, 3, 8, 2, 4, 6, 6, -2, 2, 8, 11, 4
DATA -4075, 2180, -2723, -2176, -1664, 2442, -3456, 2944, 2944, -2133, -2902, -6294, 2043, 2968, -1920, 18586, -6049, -4225, -2814, -8676, -4945, 7296, 3064, -4182
DATA 104872