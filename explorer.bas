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
CONST MAX_FILES  = 100

DIM STRING fl$(MAX_FILES) LENGTH 64
DIM isDir(MAX_FILES)
DIM cnt, sel, oldSel, scrollOffset
DIM STRING curDir$ LENGTH 128
DIM STRING k$ LENGTH 8
DIM STRING target$ LENGTH 192
DIM STRING ext$ LENGTH 8
DIM kAsc, needFullRedraw, needCopy, isPlaying, isPaused, currentTrackIdx
DIM STRING currentTrackName$ LENGTH 64
DIM STRING currentTrackDir$ LENGTH 128
DIM maxVisible, sndOk, lastBat, lastSndCheck, lastBatCheck

curDir$ = "/"
sel = 1 : oldSel = 1 : scrollOffset = 0
needFullRedraw = 0 : needCopy = 0 : isPlaying = 0 : isPaused = 0
currentTrackIdx = 0 : currentTrackDir$ = "" : currentTrackName$ = ""
lastBat = -1 
lastSndCheck = TIMER : lastBatCheck = TIMER

FRAMEBUFFER CREATE
FRAMEBUFFER WRITE F

InitSound
FlushKeys
ScanDir
RedrawAll

DO
  DO
    IF isPlaying = 1 AND isPaused = 0 THEN
      IF TIMER - lastSndCheck > 500 THEN
        lastSndCheck = TIMER
        IF MM.INFO$(SOUND) = "OFF" THEN PlayNextTrack
      ENDIF
    ENDIF

    IF TIMER - lastBatCheck > 15000 THEN
      lastBatCheck = TIMER
      DrawBattery 0
    ENDIF

    IF needFullRedraw = 1 THEN RedrawAll
    IF needCopy = 1 THEN
      FRAMEBUFFER COPY F, N
      needCopy = 0
    ENDIF
   
    k$ = INKEY$
    IF k$ <> "" THEN
      kAsc = ASC(k$)
      IF kAsc > 0 THEN EXIT DO
    ENDIF
    PAUSE 15
  LOOP

  maxVisible = MaxLines()

  SELECT CASE kAsc
     CASE 128
      IF sel > 1 THEN
        oldSel = sel : sel = sel - 1
        PlaySfx 0
        IF sel <= scrollOffset THEN
          scrollOffset = sel - 1
          DrawList
        ELSE
          UpdateCursor
        ENDIF
        needCopy = 1
        FlushKeys
      ENDIF

    CASE 129
      IF sel < cnt THEN
        oldSel = sel : sel = sel + 1
        PlaySfx 0
        IF sel > scrollOffset + maxVisible THEN
          scrollOffset = sel - maxVisible
          DrawList
        ELSE
          UpdateCursor
        ENDIF
        needCopy = 1
        FlushKeys
      ENDIF

    CASE 13
      IF cnt > 0 THEN
        IF fl$(sel) = ".. [UP]" THEN
          PlaySfx 1 : GoUp : needFullRedraw = 1
        ELSEIF isDir(sel) = 1 THEN
          PlaySfx 1 : GoDown fl$(sel) : needFullRedraw = 1
        ELSE
          target$ = FullPath$(curDir$, fl$(sel))
          ext$ = LCASE$(RIGHT$(target$, 4))
          IF ext$ = ".bas" THEN
            PlaySfx 1 : PAUSE 80 : PLAY STOP : PAUSE 150
            ON ERROR SKIP 1 : CLOSE #0
            ON ERROR CLEAR : ON ERROR ABORT
            FRAMEBUFFER CLOSE : CLS ColrBG : CHDIR "/"
            RUN target$
          ELSEIF ext$ = ".mp3" THEN
            StartTrack sel, fl$(sel), curDir$
          ELSE
            PlaySfx 5
          ENDIF
        ENDIF
      ENDIF

    CASE 32
      IF isPlaying = 1 THEN
        IF isPaused = 1 THEN
          PLAY RESUME : isPaused = 0
        ELSE
          PLAY PAUSE : isPaused = 1
        ENDIF
        DrawStatus
        needCopy = 1
      ENDIF

    CASE 83, 115
      IF isPlaying = 1 THEN
        PLAY STOP : PAUSE 80
        isPlaying = 0 : isPaused = 0
        scrollOffset = MAX(0, MIN(scrollOffset, cnt - MaxLines()))
        PlaySfx 2 : needFullRedraw = 1
      ENDIF

    CASE 127, 8
      IF cnt > 0 AND fl$(sel) <> ".. [UP]" THEN HandleDelete

    CASE 27
      PlaySfx 2 : PAUSE 80 : PLAY STOP : PAUSE 50
      FRAMEBUFFER CLOSE : CLS ColrBG : END

    CASE ELSE
      FlushKeys
  END SELECT
LOOP

FUNCTION MaxLines()
  MaxLines = 13 - (isPlaying * 3)
END FUNCTION

SUB RedrawAll
  CLS ColrBG
  DrawStaticGUI
  DrawList
  FRAMEBUFFER COPY F, N
  needFullRedraw = 0
  needCopy = 0
END SUB

FUNCTION FullPath$(dir$, item$) AS STRING
  IF dir$ = "/" THEN FullPath$ = "/" + item$ ELSE FullPath$ = dir$ + item$
END FUNCTION

SUB FlushKeys
  LOCAL j$ LENGTH 8
  DO WHILE INKEY$ <> "" : j$ = INKEY$ : PAUSE 5 : LOOP
END SUB

SUB StartTrack(idx, tName$, tDir$)
  LOCAL pPath$ LENGTH 192
  LOCAL wasPlaying, vis
  wasPlaying = isPlaying
  currentTrackIdx = idx
  currentTrackName$ = tName$
  currentTrackDir$ = tDir$
  pPath$ = FullPath$(tDir$, tName$)

  IF isPlaying = 1 THEN
    PLAY STOP
    PAUSE 100
  ENDIF

  ON ERROR SKIP 1
  PLAY MP3 pPath$
  IF MM.ERRNO <> 0 THEN
    ON ERROR CLEAR
    ON ERROR ABORT
    isPlaying = 0 : isPaused = 0
    PAUSE 50
    PlaySfx 5
    needFullRedraw = 1
    EXIT SUB
  ENDIF
  ON ERROR ABORT

  PAUSE 300
  isPlaying = 1 : isPaused = 0
  lastSndCheck = TIMER
  FlushKeys
  vis = MaxLines()

  IF curDir$ = tDir$ AND idx > 0 THEN
    oldSel = sel : sel = idx
    IF sel > scrollOffset + vis THEN scrollOffset = sel - vis
    IF sel <= scrollOffset THEN scrollOffset = sel - 1
  ENDIF

  IF wasPlaying = 0 THEN
    needFullRedraw = 1
  ELSE
    IF curDir$ = tDir$ THEN DrawList
    DrawStatus
    needCopy = 1
  ENDIF
END SUB
SUB ShowDialog(title$, line1$, line2$, boxH)
  BOX 4, 41, 312, boxH, 1, ColrErrFg, ColrErrBg
  IF title$ <> "" THEN TEXT 160, 125, title$, "CM", 1, 1, ColrErrFg, ColrErrBg
  IF line1$ <> "" THEN TEXT 160, 155, line1$, "CM", 1, 1, ColrBright, ColrErrBg
  IF line2$ <> "" THEN TEXT 160, 195, line2$, "CM", 1, 1, ColrMid, ColrErrBg
  FRAMEBUFFER COPY F, N
END SUB

SUB HandleDelete
  LOCAL boxH, errCheck, i
  LOCAL conf$ LENGTH 8
  LOCAL delTarget$ LENGTH 192
  LOCAL upName$ LENGTH 64
  LOCAL upCur$ LENGTH 64

  boxH = 273 - (isPlaying * 68)
  PlaySfx 5

  upName$ = UCASE$(fl$(sel))
  IF curDir$ = "/" AND (upName$ = "SYSTEM" OR upName$ = "FLASH") THEN
    ShowDialog "[ SYSTEM PROTECTED ]", "", "Press any key...", boxH
    DO : PAUSE 10 : LOOP WHILE INKEY$ = ""
    FlushKeys : needFullRedraw = 1 : EXIT SUB
  ENDIF

  IF isDir(sel) = 1 THEN
    ShowDialog ":: DELETE DIR? ::", FixLen$(fl$(sel), 26), "[ENTER] YES   [SPACE] NO", boxH
  ELSE
    ShowDialog ":: DELETE FILE? ::", FixLen$(fl$(sel), 26), "[ENTER] YES   [SPACE] NO", boxH
  ENDIF

  DO : conf$ = INKEY$ : PAUSE 10 : LOOP WHILE conf$ = ""
  IF ASC(conf$) = 13 THEN
    upCur$ = UCASE$(currentTrackName$)
    IF isPlaying = 1 AND upName$ = upCur$ AND curDir$ = currentTrackDir$ THEN
      PLAY STOP
      PAUSE 120
      isPlaying = 0 : isPaused = 0
    ENDIF

    delTarget$ = FullPath$(curDir$, fl$(sel))
    errCheck = 0
    PAUSE 20
    ON ERROR SKIP 1
    IF isDir(sel) = 1 THEN RMDIR delTarget$ ELSE KILL delTarget$
    IF MM.ERRNO <> 0 THEN errCheck = 1 + (isDir(sel) = 0)
    ON ERROR CLEAR
    ON ERROR ABORT
    PAUSE 20

    IF errCheck > 0 THEN
      PlaySfx 5
      IF errCheck = 1 THEN
        ShowDialog "[ CANNOT DELETE DIR ]", "Locked or not empty", "Press any key...", boxH
      ELSE
        ShowDialog "[ CANNOT DELETE FILE ]", "", "Press any key...", boxH
      ENDIF
      DO : PAUSE 10 : LOOP WHILE INKEY$ = ""
    ELSE
      IF isPlaying = 0 THEN PlaySfx 3
    ENDIF

    FlushKeys
    ScanDir
    IF isPlaying = 1 AND curDir$ = currentTrackDir$ THEN
      currentTrackIdx = 0
      FOR i = 1 TO cnt
        IF UCASE$(fl$(i)) = upCur$ THEN currentTrackIdx = i : EXIT FOR
      NEXT i
    ENDIF
    IF cnt = 0 THEN sel = 0 ELSE sel = MIN(MAX(sel, 1), cnt)
    scrollOffset = MAX(0, MIN(scrollOffset, cnt - MaxLines()))
  ELSE
    PlaySfx 2
    FlushKeys
  ENDIF
  needFullRedraw = 1
END SUB

SUB InitSound
  sndOk = 0
  ON ERROR SKIP 1 : PLAY STOP
  ON ERROR SKIP 1 : PLAY BBC ENVELOPE 1, 1, 0,0,0, 0,0,0, 65, -25, 0, -127, 45, 0
  IF MM.ERRNO = 0 THEN
    ON ERROR SKIP 1 : PLAY BBC ENVELOPE 2, 1, 0,0,0, 0,0,0, 80, -18, 0, -127, 35, 0
    ON ERROR SKIP 1 : PLAY VOLUME 70, 70
    sndOk = 1
  ENDIF
  ON ERROR CLEAR
  ON ERROR ABORT
END SUB

SUB PlaySfx(sfxId)
  IF sndOk = 0 OR isPlaying = 1 THEN EXIT SUB
  SELECT CASE sfxId
    CASE 0 : ON ERROR SKIP 1 : PLAY BBC SOUND &H11, 2, 18, 1
    CASE 1 : ON ERROR SKIP 1 : PLAY BBC SOUND &H11, 2, 48, 1
    CASE 2 : ON ERROR SKIP 1 : PLAY BBC SOUND &H11, 2, 32, 1
    CASE 3 : ON ERROR SKIP 1 : PLAY BBC SOUND &H11, 2, 42, 2
    CASE 5 : ON ERROR SKIP 1 : PLAY BBC SOUND &H11, 2, 14, 2
  END SELECT
  ON ERROR CLEAR
  ON ERROR ABORT
END SUB

SUB ScanDir
  LOCAL dirStart, fileStart
  LOCAL f$ LENGTH 64
  LOCAL mask$ LENGTH 136

  cnt = 0
  IF curDir$ <> "/" THEN
    cnt = 1 : fl$(1) = ".. [UP]" : isDir(1) = 0
  ENDIF

  mask$ = curDir$ + "*"
  dirStart = cnt + 1
  f$ = DIR$(mask$, DIR)
  DO WHILE f$ <> "" AND cnt < MAX_FILES
    IF f$ <> "." AND f$ <> ".." THEN
      INC cnt : fl$(cnt) = f$ : isDir(cnt) = 1
    ENDIF
    f$ = DIR$()
  LOOP
  IF cnt > dirStart THEN SortRange dirStart, cnt

  fileStart = cnt + 1
  f$ = DIR$(mask$, FILE)
  DO WHILE f$ <> "" AND cnt < MAX_FILES
    IF LCASE$(f$) <> "explorer.bas" THEN
      INC cnt : fl$(cnt) = f$ : isDir(cnt) = 0
    ENDIF
    f$ = DIR$()
  LOOP
  IF cnt > fileStart THEN SortRange fileStart, cnt
END SUB

SUB SortRange(sIdx, eIdx)
  LOCAL i, j, tmpD
  LOCAL tmp$ LENGTH 64
  FOR i = sIdx + 1 TO eIdx
    tmp$ = fl$(i) : tmpD = isDir(i)
    j = i - 1
    DO WHILE j >= sIdx
      IF CompareNatural(fl$(j), tmp$) <= 0 THEN EXIT DO
      fl$(j + 1) = fl$(j) : isDir(j + 1) = isDir(j)
      j = j - 1
    LOOP
    fl$(j + 1) = tmp$ : isDir(j + 1) = tmpD
  NEXT i
END SUB

FUNCTION CompareNatural(a$, b$)
  LOCAL la, lb, ia, ib, ca, cb, na, nb, digits
  LOCAL ua$ LENGTH 64
  LOCAL ub$ LENGTH 64

  ua$ = UCASE$(a$) : ub$ = UCASE$(b$)
  la = LEN(ua$) : lb = LEN(ub$)
  ia = 1 : ib = 1

  DO WHILE ia <= la AND ib <= lb
    ca = PEEK(VAR ua$, ia)
    cb = PEEK(VAR ub$, ib)
    IF ca >= 48 AND ca <= 57 AND cb >= 48 AND cb <= 57 THEN
      na = 0 : digits = 0
      DO WHILE ia <= la AND digits < 15
        ca = PEEK(VAR ua$, ia)
        IF ca < 48 OR ca > 57 THEN EXIT DO
        na = na * 10 + (ca - 48)
        ia = ia + 1 : digits = digits + 1
      LOOP
      nb = 0 : digits = 0
      DO WHILE ib <= lb AND digits < 15
        cb = PEEK(VAR ub$, ib)
        IF cb < 48 OR cb > 57 THEN EXIT DO
        nb = nb * 10 + (cb - 48)
        ib = ib + 1 : digits = digits + 1
      LOOP
      IF na <> nb THEN
        IF na < nb THEN CompareNatural = -1 ELSE CompareNatural = 1
        EXIT FUNCTION
      ENDIF
    ELSE
      IF ca <> cb THEN
        IF ca < cb THEN CompareNatural = -1 ELSE CompareNatural = 1
        EXIT FUNCTION
      ENDIF
      ia = ia + 1 : ib = ib + 1
    ENDIF
  LOOP

  IF la = lb THEN
    CompareNatural = 0
  ELSEIF la < lb THEN
    CompareNatural = -1
  ELSE
    CompareNatural = 1
  ENDIF
END FUNCTION

SUB GoDown(folder$)
  lastSndCheck = TIMER
  curDir$ = FullPath$(curDir$, folder$) + "/"
  sel = 1 : oldSel = 1 : scrollOffset = 0
  ScanDir
END SUB

SUB GoUp
  LOCAL i, p
  IF curDir$ = "/" THEN EXIT SUB
  lastSndCheck = TIMER
  p = 0
  FOR i = LEN(curDir$) - 1 TO 1 STEP -1
    IF MID$(curDir$, i, 1) = "/" THEN p = i : EXIT FOR
  NEXT i
  IF p <= 1 THEN curDir$ = "/" ELSE curDir$ = LEFT$(curDir$, p)
  sel = 1 : oldSel = 1 : scrollOffset = 0
  ScanDir
END SUB

SUB DrawStaticGUI
  LOCAL boxH
  LOCAL dirHdr$ LENGTH 40
  BOX 0, 0, 320, 320, 1, ColrDim, ColrBG
  BOX 0, 0, 320, 18, 0, ColrMid, ColrMid
  TEXT 8, 9, "> PICOCALC_EXP // FILE.SYS", "LM", 1, 1, ColrBG, ColrMid

  DrawBattery 1

  dirHdr$ = "DIR: " + FixLen$(curDir$, 31)
  BOX 4, 21, 312, 16, 0, ColrDim, ColrDim
  TEXT 10, 29, dirHdr$, "LM", 1, 1, ColrBright, ColrDim
  boxH = 273 - (isPlaying * 68)
  BOX 4, 41, 312, boxH, 1, ColrMid, ColrBG
  IF isPlaying = 1 THEN DrawStatus
END SUB

SUB DrawBattery(force)
  LOCAL batVal, batFg, batBg
  LOCAL batTxt$ LENGTH 16
  ON ERROR SKIP 1
  batVal = MM.INFO(BATTERY)
  IF MM.ERRNO <> 0 THEN
    ON ERROR CLEAR
    ON ERROR ABORT
    EXIT SUB
  ENDIF
  ON ERROR ABORT

  IF batVal < 0 OR batVal > 100 THEN EXIT SUB
  IF force = 0 AND batVal = lastBat THEN EXIT SUB
  lastBat = batVal

  batTxt$ = "BAT:" + STR$(batVal) + "%"
  IF batVal <= 20 THEN
    batFg = ColrErrFg
    batBg = ColrErrBg
  ELSE
    batFg = ColrBG
    batBg = ColrMid
  ENDIF

  BOX 248, 2, 68, 14, 0, batBg, batBg
  TEXT 312, 9, batTxt$, "RM", 1, 1, batFg, batBg
  IF force = 0 THEN needCopy = 1
END SUB

FUNCTION FormatItem$(idx) AS STRING
  IF fl$(idx) = ".. [UP]" THEN
    FormatItem$ = fl$(idx)
  ELSEIF isDir(idx) = 1 THEN
    FormatItem$ = "[DIR] " + FixLen$(fl$(idx), 24)
  ELSE
    FormatItem$ = "      " + FixLen$(fl$(idx), 24)
  ENDIF
END FUNCTION

SUB DrawList
  LOCAL i, idx, y, bg, fg, vis
  LOCAL lineTxt$ LENGTH 36
  vis = MaxLines()
  FOR i = 1 TO vis
    idx = scrollOffset + i
    y = 45 + (i - 1) * 20
    IF idx <= cnt THEN
      IF idx = sel THEN
        bg = ColrBright : fg = ColrBG
      ELSE
        bg = ColrBG
        IF isDir(idx) = 1 OR fl$(idx) = ".. [UP]" THEN fg = ColrBright ELSE fg = ColrMid
      ENDIF
      lineTxt$ = FormatItem$(idx)
      BOX 6, y, 308, 18, 0, bg, bg
      TEXT 10, y + 9, lineTxt$, "LM", 1, 1, fg, bg
    ELSE
      BOX 6, y, 308, 18, 0, ColrBG, ColrBG
    ENDIF
  NEXT i
END SUB

SUB UpdateCursor
  LOCAL y, posOld, posNew, fgOld, vis
  LOCAL lineTxt$ LENGTH 36
  vis = MaxLines()
  posOld = oldSel - scrollOffset
  posNew = sel - scrollOffset

  IF oldSel > 0 AND posOld >= 1 AND posOld <= vis THEN
    y = 45 + (posOld - 1) * 20
    IF isDir(oldSel) = 1 OR fl$(oldSel) = ".. [UP]" THEN fgOld = ColrBright ELSE fgOld = ColrMid
    lineTxt$ = FormatItem$(oldSel)
    BOX 6, y, 308, 18, 0, ColrBG, ColrBG
    TEXT 10, y + 9, lineTxt$, "LM", 1, 1, fgOld, ColrBG
  ENDIF
  IF sel > 0 AND posNew >= 1 AND posNew <= vis THEN
    y = 45 + (posNew - 1) * 20
    lineTxt$ = FormatItem$(sel)
    BOX 6, y, 308, 18, 0, ColrBright, ColrBright
    TEXT 10, y + 9, lineTxt$, "LM", 1, 1, ColrBG, ColrBright
  ENDIF
END SUB

SUB DrawStatus
  LOCAL trkShort$ LENGTH 24
  trkShort$ = FixLen$(currentTrackName$, 20)
  BOX 4, 250, 312, 65, 1, ColrDim, ColrPanel
  BOX 5, 251, 310, 63, 0, ColrPanel, ColrPanel
  IF isPaused = 1 THEN
    TEXT 12, 272, "|| PAUSED :", "LM", 1, 1, ColrMid, ColrPanel
  ELSE
    TEXT 12, 272, " > PLAYING:", "LM", 1, 1, ColrBright, ColrPanel
  ENDIF
  TEXT 108, 272, trkShort$, "LM", 1, 1, ColrBright, ColrPanel
  TEXT 12, 297, "[SPACE] PAUSE  [S] STOP  [ESC] EXIT", "LM", 1, 1, ColrMid, ColrPanel
END SUB

SUB PlayNextTrack
  LOCAL sIdx, foundIdx, i
  LOCAL fNext$ LENGTH 64
  LOCAL firstTrk$ LENGTH 64
  LOCAL nextTrk$ LENGTH 64
  LOCAL upTrk$ LENGTH 64
  LOCAL bgMask$ LENGTH 136

  upTrk$ = UCASE$(currentTrackName$)

  IF curDir$ = currentTrackDir$ THEN
    IF cnt = 0 THEN
      PLAY STOP : PAUSE 80
      isPlaying = 0 : isPaused = 0 : needFullRedraw = 1
      EXIT SUB
    ENDIF

    foundIdx = 0
    FOR i = 1 TO cnt
      IF UCASE$(fl$(i)) = upTrk$ THEN foundIdx = i : EXIT FOR
    NEXT i

    IF foundIdx > 0 THEN
      currentTrackIdx = foundIdx
    ELSE
      currentTrackIdx = MIN(MAX(currentTrackIdx, 1), cnt)
    ENDIF

    sIdx = currentTrackIdx
    DO
      sIdx = sIdx + 1
      IF sIdx > cnt THEN sIdx = 1
      IF isDir(sIdx) = 0 AND LCASE$(RIGHT$(fl$(sIdx), 4)) = ".mp3" THEN
        StartTrack sIdx, fl$(sIdx), currentTrackDir$
        EXIT SUB
      ENDIF
      IF sIdx = currentTrackIdx THEN EXIT DO
    LOOP
  ELSE
    firstTrk$ = "" : nextTrk$ = ""
    bgMask$ = currentTrackDir$ + "*.mp3"
    fNext$ = DIR$(bgMask$, FILE)
    DO WHILE fNext$ <> ""
      IF firstTrk$ = "" OR CompareNatural(fNext$, firstTrk$) < 0 THEN firstTrk$ = fNext$
      IF CompareNatural(fNext$, currentTrackName$) > 0 THEN
        IF nextTrk$ = "" OR CompareNatural(fNext$, nextTrk$) < 0 THEN nextTrk$ = fNext$
      ENDIF
      fNext$ = DIR$()
    LOOP

    IF nextTrk$ = "" THEN nextTrk$ = firstTrk$
    IF nextTrk$ <> "" AND UCASE$(nextTrk$) <> upTrk$ THEN
      StartTrack 0, nextTrk$, currentTrackDir$
      EXIT SUB
    ENDIF
  ENDIF

  PLAY STOP : PAUSE 80
  isPlaying = 0 : isPaused = 0
  scrollOffset = MAX(0, MIN(scrollOffset, cnt - MaxLines()))
  needFullRedraw = 1
END SUB

FUNCTION FixLen$(file$, maxL) AS STRING
  IF LEN(file$) > maxL THEN FixLen$ = LEFT$(file$, maxL - 3) + "..." ELSE FixLen$ = file$
END FUNCTION