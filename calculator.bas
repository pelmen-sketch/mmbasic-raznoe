CLEAR
OPTION EXPLICIT
OPTION BASE 1

CONST ColrBG     = RGB(0, 0, 0)
CONST ColrPanel  = RGB(0, 18, 8)
CONST ColrBright = RGB(40, 255, 110)
CONST ColrMid    = RGB(20, 170, 70)
CONST ColrDim    = RGB(10, 85, 35)
CONST ColrErrFg  = RGB(255, 60, 60)
CONST ColrErrBg  = RGB(45, 0, 0)

DIM STRING Expr(6) LENGTH 128, ExprDisplay(6) LENGTH 128, VarTag(6) LENGTH 2
DIM STRING ExprIn LENGTH 160, ExprCur LENGTH 160, ExprDispCur LENGTH 128
DIM STRING k$ LENGTH 8, calcCmd$ LENGTH 4, lastCh$ LENGTH 4
DIM FLOAT Ans(6), A, B, C, X, Y, Z, AnsCur
DIM INTEGER kAsc, scanIdx, openBr, closeBr

VarTag(1)="A" : VarTag(2)="B" : VarTag(3)="C"
VarTag(4)="X" : VarTag(5)="Y" : VarTag(6)="Z"

FRAMEBUFFER CREATE
FRAMEBUFFER WRITE F
ResetCalc

DO
  ExprIn = ""

  DO
    DO : k$ = INKEY$ : IF k$ = "" THEN PAUSE 10 : LOOP WHILE k$ = ""
    kAsc = ASC(k$)

    IF kAsc = 27 THEN
      FRAMEBUFFER CLOSE
      CLS ColrBG
      RUN "explorer.bas"

    ELSEIF kAsc = 8 THEN
      IF LEN(ExprIn) > 0 THEN
        IF RIGHT$(ExprIn, 4) = "SIN(" OR RIGHT$(ExprIn, 4) = "COS(" OR RIGHT$(ExprIn, 4) = "SQR(" THEN
          ExprIn = LEFT$(ExprIn, LEN(ExprIn) - 4)
        ELSE
          ExprIn = LEFT$(ExprIn, LEN(ExprIn) - 1)
        ENDIF
        IF ExprIn = "" THEN UpdateInfoBar ELSE DrawInputBox ExprIn
        FRAMEBUFFER COPY F, N
      ENDIF

    ELSEIF kAsc = 13 OR kAsc = 10 THEN
      CountBrackets ExprIn, openBr, closeBr
      DO WHILE openBr > closeBr
        ExprIn = ExprIn + ")"
        INC closeBr
      LOOP
      EXIT DO

    ELSEIF k$ = "M" OR k$ = "m" THEN
      IF ExprIn = "" AND Expr(1) <> "" THEN
        Z = Y : Expr(6) = Expr(5) : ExprDisplay(6) = ExprDisplay(5) : Ans(6) = Z
        Y = X : Expr(5) = Expr(4) : ExprDisplay(5) = ExprDisplay(4) : Ans(5) = Y
        X = Ans(1) : Expr(4) = Expr(1) : ExprDisplay(4) = ExprDisplay(1) : Ans(4) = X
        DrawList
        UpdateInfoBar
        FRAMEBUFFER COPY F, N
      ENDIF

    ELSEIF kAsc >= 32 AND kAsc <= 126 THEN
      k$ = UCASE$(k$)
      IF k$ = "," THEN k$ = "."
      lastCh$ = RIGHT$(ExprIn, 1)

      IF k$ = "." THEN
        IF CanAddDot(ExprIn) = 0 THEN
          k$ = ""
        ELSEIF lastCh$ = "" OR INSTR("+-*/^( ", lastCh$) > 0 THEN
          k$ = "0."
        ENDIF

      ELSEIF k$ = " " THEN
        IF IsInsideTrig(ExprIn) = 1 THEN
          IF HasSpaceInTrig(ExprIn) = 0 AND (lastCh$ >= "0" AND lastCh$ <= "9") THEN
            k$ = " "
          ELSEIF HasSpaceInTrig(ExprIn) = 1 AND ((lastCh$ >= "0" AND lastCh$ <= "9") OR INSTR("ABCXYZ)", lastCh$) > 0) THEN
            k$ = ")"
          ELSE
            k$ = ""
          ENDIF
        ELSE
          CountBrackets ExprIn, openBr, closeBr
          IF openBr > closeBr AND ((lastCh$ >= "0" AND lastCh$ <= "9") OR INSTR("ABCXYZ)", lastCh$) > 0) THEN
            k$ = ")"
          ELSE
            k$ = ""
          ENDIF
        ENDIF

      ELSEIF k$ = "(" THEN
        CountBrackets ExprIn, openBr, closeBr
        IF openBr > closeBr AND ((lastCh$ >= "0" AND lastCh$ <= "9") OR INSTR("ABCXYZ)", lastCh$) > 0) THEN
          k$ = ")"
        ENDIF

      ELSEIF k$ = "S" THEN
        k$ = "SIN("
      ELSEIF k$ = "K" THEN
        k$ = "COS("
      ELSEIF k$ = "Q" THEN
        k$ = "SQR("

      ELSEIF ExprIn = "" AND INSTR("+*/^", k$) > 0 THEN
        k$ = "A" + k$
      ELSEIF ExprIn = "-" AND k$ = "-" THEN
        ExprIn = "A"
      ELSEIF INSTR("+-*/^", k$) > 0 AND INSTR("+-*/^", lastCh$) > 0 AND lastCh$ <> "" THEN
        IF k$ = "-" AND INSTR("*/^", lastCh$) > 0 THEN
          k$ = "(-"
        ELSE
          ExprIn = LEFT$(ExprIn, LEN(ExprIn) - 1)
        ENDIF
      ENDIF

      IF k$ <> "" AND LEN(ExprIn) + LEN(k$) <= 100 THEN
        ExprIn = ExprIn + k$
      ENDIF

      IF ExprIn <> "" THEN
        DrawInputBox ExprIn
        FRAMEBUFFER COPY F, N
      ENDIF
    ENDIF
  LOOP

  IF ExprIn = "R" THEN
    ResetCalc
  ELSEIF ExprIn <> "" THEN
    ExprDispCur = ExprIn

    scanIdx = 1
    DO WHILE scanIdx < LEN(ExprDispCur)
      calcCmd$ = MID$(ExprDispCur, scanIdx, 1)
      k$ = MID$(ExprDispCur, scanIdx + 1, 1)
      IF (calcCmd$ >= "0" AND calcCmd$ <= "9") OR INSTR("ABCXYZ)", calcCmd$) > 0 THEN
        IF INSTR("ABCXYZSC(", k$) > 0 OR (INSTR("ABCXYZ)", calcCmd$) > 0 AND k$ >= "0" AND k$ <= "9") THEN
          IF NOT (calcCmd$ = "C" AND MID$(ExprDispCur, scanIdx, 4) = "COS(") THEN
            ExprDispCur = LEFT$(ExprDispCur, scanIdx) + "*" + MID$(ExprDispCur, scanIdx + 1)
            INC scanIdx
          ENDIF
        ENDIF
      ENDIF
      INC scanIdx
    LOOP

    ExprIn = ExprDispCur
    ExprIn = ReplaceVar$(ExprIn, "A", NumFmt$(A))
    ExprIn = ReplaceVar$(ExprIn, "B", NumFmt$(B))
    ExprIn = ReplaceVar$(ExprIn, "C", NumFmt$(C))
    ExprIn = ReplaceVar$(ExprIn, "X", NumFmt$(X))
    ExprIn = ReplaceVar$(ExprIn, "Y", NumFmt$(Y))
    ExprIn = ReplaceVar$(ExprIn, "Z", NumFmt$(Z))

    ExprIn = ConvertTrig$(ExprIn, "SIN")
    ExprIn = ConvertTrig$(ExprIn, "COS")
    ExprCur = ExprIn

    ON ERROR IGNORE
    AnsCur = EVAL(ExprIn)

    IF MM.ERRNO OR STR$(AnsCur) = "inf" OR STR$(AnsCur) = "-inf" OR STR$(AnsCur) = "nan" THEN
      ExprCur = "?? " + ExprCur
      ExprDispCur = "?? " + ExprDispCur
      AnsCur = 0
      BOX 4, 24, 312, 62, 1, ColrErrFg, ColrErrBg
      TEXT 160, 55, "[ SYNTAX ERROR ]", "CM", 1, 2, ColrErrFg, ColrErrBg
      FRAMEBUFFER COPY F, N
      PAUSE 1000
    ELSE
      ExprDispCur = FormatTrigDisplay$(ExprDispCur)
      UpdtStack
    ENDIF
    ON ERROR ABORT

    DrawList
    UpdateInfoBar
    FRAMEBUFFER COPY F, N
  ENDIF
LOOP

SUB ResetCalc
  ARRAY SET 0, Ans()
  ARRAY SET "", Expr()
  ARRAY SET "", ExprDisplay()
  A = 0 : B = 0 : C = 0 : X = 0 : Y = 0 : Z = 0
  CLS ColrBG
  DrawStaticGUI
  DrawList
  UpdateInfoBar
  FRAMEBUFFER COPY F, N
END SUB

FUNCTION CanAddDot(s AS STRING) AS INTEGER
  LOCAL i AS INTEGER, ch AS INTEGER
  CanAddDot = 1
  FOR i = LEN(s) TO 1 STEP -1
    ch = PEEK(VAR s, i)
    IF ch = 46 THEN
      CanAddDot = 0
      EXIT FUNCTION
    ELSEIF ch = 43 OR ch = 45 OR ch = 42 OR ch = 47 OR ch = 94 OR ch = 40 OR ch = 32 THEN
      EXIT FUNCTION
    ENDIF
  NEXT i
END FUNCTION

SUB CountBrackets(s AS STRING, ob AS INTEGER, cb AS INTEGER)
  LOCAL i AS INTEGER, ch AS INTEGER
  ob = 0 : cb = 0
  FOR i = 1 TO LEN(s)
    ch = PEEK(VAR s, i)
    IF ch = 40 THEN INC ob
    IF ch = 41 THEN INC cb
  NEXT i
END SUB

FUNCTION IsInsideTrig(s AS STRING) AS INTEGER
  LOCAL i AS INTEGER, depth AS INTEGER, ch AS INTEGER
  IsInsideTrig = 0
  depth = 0
  FOR i = LEN(s) TO 1 STEP -1
    ch = PEEK(VAR s, i)
    IF ch = 41 THEN
      INC depth
    ELSEIF ch = 40 THEN
      IF depth = 0 THEN
        IF i >= 4 THEN
          IF MID$(s, i - 3, 4) = "SIN(" OR MID$(s, i - 3, 4) = "COS(" THEN
            IsInsideTrig = 1
          ENDIF
        ENDIF
        EXIT FUNCTION
      ELSE
        depth = depth - 1
      ENDIF
    ENDIF
  NEXT i
END FUNCTION

FUNCTION HasSpaceInTrig(s AS STRING) AS INTEGER
  LOCAL i AS INTEGER, ch AS INTEGER
  HasSpaceInTrig = 0
  FOR i = LEN(s) TO 1 STEP -1
    ch = PEEK(VAR s, i)
    IF ch = 32 THEN
      HasSpaceInTrig = 1
      EXIT FUNCTION
    ELSEIF ch = 40 THEN
      EXIT FUNCTION
    ENDIF
  NEXT i
END FUNCTION
FUNCTION ConvertTrig$(src AS STRING, fn AS STRING) AS STRING
  LOCAL p AS INTEGER, i AS INTEGER, depth AS INTEGER, spPos AS INTEGER
  LOCAL arg$ LENGTH 128, degPart$ LENGTH 64, minPart$ LENGTH 64, repl$ LENGTH 160, res$ LENGTH 255
  res$ = src
  p = INSTR(res$, fn + "(")
  DO WHILE p > 0
    depth = 1
    i = p + 4
    DO WHILE i <= LEN(res$) AND depth > 0
      IF PEEK(VAR res$, i) = 40 THEN INC depth
      IF PEEK(VAR res$, i) = 41 THEN depth = depth - 1
      INC i
    LOOP
    IF depth = 0 THEN
      arg$ = TRIM$(MID$(res$, p + 4, i - p - 5))
      spPos = INSTR(arg$, " ")
      IF spPos > 0 THEN
        degPart$ = TRIM$(LEFT$(arg$, spPos - 1))
        minPart$ = TRIM$(MID$(arg$, spPos + 1))
        repl$ = fn + "(((" + degPart$ + ")+(" + minPart$ + ")/60)*PI/180)"
      ELSE
        repl$ = fn + "((" + arg$ + ")*PI/180)"
      ENDIF
      res$ = LEFT$(res$, p - 1) + repl$ + MID$(res$, i)
      p = INSTR(p + 4, res$, fn + "(")
    ELSE
      EXIT DO
    ENDIF
  LOOP
  ConvertTrig$ = res$
END FUNCTION

FUNCTION PrettyExpr$(src AS STRING) AS STRING
  LOCAL p AS INTEGER, res$ LENGTH 160
  res$ = src
  p = INSTR(res$, "SQR(")
  DO WHILE p > 0
    res$ = LEFT$(res$, p - 1) + CHR$(251) + "(" + MID$(res$, p + 4)
    p = INSTR(p + 2, res$, "SQR(")
  LOOP
  PrettyExpr$ = res$
END FUNCTION

FUNCTION FormatTrigDisplay$(src AS STRING) AS STRING
  LOCAL p AS INTEGER, i AS INTEGER, depth AS INTEGER, spPos AS INTEGER
  LOCAL fn$ LENGTH 8, arg$ LENGTH 128, newArg$ LENGTH 128, res$ LENGTH 160
  res$ = src
  p = 1
  DO WHILE p <= LEN(res$) - 3
    fn$ = MID$(res$, p, 4)
    IF fn$ = "SIN(" OR fn$ = "COS(" THEN
      depth = 1
      i = p + 4
      DO WHILE i <= LEN(res$) AND depth > 0
        IF PEEK(VAR res$, i) = 40 THEN INC depth
        IF PEEK(VAR res$, i) = 41 THEN depth = depth - 1
        INC i
      LOOP
      IF depth = 0 THEN
        arg$ = MID$(res$, p + 4, i - p - 5)
        spPos = INSTR(arg$, " ")
        IF spPos > 0 THEN
          newArg$ = LEFT$(arg$, spPos - 1) + CHR$(96) + MID$(arg$, spPos + 1) + "'"
        ELSE
          newArg$ = arg$ + CHR$(96)
        ENDIF
        res$ = LEFT$(res$, p + 3) + newArg$ + ")" + MID$(res$, i)
        p = p + 4
      ELSE
        INC p
      ENDIF
    ELSE
      INC p
    ENDIF
  LOOP
  FormatTrigDisplay$ = PrettyExpr$(res$)
END FUNCTION

SUB UpdtStack
  Expr(3) = Expr(2) : ExprDisplay(3) = ExprDisplay(2) : Ans(3) = Ans(2)
  Expr(2) = Expr(1) : ExprDisplay(2) = ExprDisplay(1) : Ans(2) = Ans(1)

  Expr(1) = ExprCur
  ExprDisplay(1) = ExprDispCur
  Ans(1) = AnsCur

  A = Ans(1) : B = Ans(2) : C = Ans(3)
END SUB

SUB DrawStaticGUI
  BOX 0, 0, 320, 320, 1, ColrDim, ColrBG
  BOX 0, 0, 320, 18, 0, ColrMid, ColrMid
  TEXT 8, 9, "> PICOCALC_TERM // MATH.SYS", "LM", 1, 1, ColrBG, ColrMid
  TEXT 312, 9, "READY", "RM", 1, 1, ColrBG, ColrMid

  BOX 4, 92, 312, 82, 1, ColrMid, ColrBG
  BOX 4, 92, 312, 15, 0, ColrDim, ColrDim
  TEXT 10, 99, ":: STACK_BUFFER [A-C]", "LM", 1, 1, ColrBright, ColrDim

  BOX 4, 180, 312, 82, 1, ColrMid, ColrBG
  BOX 4, 180, 312, 15, 0, ColrDim, ColrDim
  TEXT 10, 187, ":: MEM_REGISTERS [X-Z]", "LM", 1, 1, ColrBright, ColrDim

  BOX 4, 268, 312, 48, 1, ColrDim, ColrPanel
  TEXT 10, 281, "[M] STO A->X", "LM", 1, 1, ColrMid, ColrPanel
  TEXT 155, 281, "[S/K/Q] SIN/COS/" + CHR$(251), "LM", 1, 1, ColrMid, ColrPanel
  TEXT 10, 300, "[R] CLR_ALL", "LM", 1, 1, ColrMid, ColrPanel
  TEXT 155, 300, "[ESC] SYS_EXIT", "LM", 1, 1, ColrMid, ColrPanel
END SUB

SUB DrawList
  LOCAL i AS INTEGER, y AS INTEGER, valStr$ LENGTH 24, exprStr$ LENGTH 24
  FOR i = 1 TO 6
    IF i <= 3 THEN y = 112 + (i - 1) * 19 ELSE y = 200 + (i - 4) * 19
    BOX 6, y, 308, 17, 0, ColrBG, ColrBG

    IF Expr(i) <> "" THEN
      BOX 9, y + 1, 13, 15, 1, ColrBright, ColrBright
      TEXT 12, y + 8, VarTag(i), "LM", 1, 1, ColrBG, ColrBright
      valStr$ = FixLen$(NumFmt$(Ans(i)), 14)
      TEXT 32, y + 8, valStr$, "LM", 1, 1, ColrBright, ColrBG
      exprStr$ = FixLen$(ExprDisplay(i), 18)
      TEXT 310, y + 8, exprStr$, "RM", 1, 1, ColrMid, ColrBG
    ELSE
      TEXT 10, y + 8, VarTag(i) + "> ...................... NULL", "LM", 1, 1, ColrDim, ColrBG
    ENDIF
  NEXT i
END SUB

SUB DrawInputBox(txt$)
  LOCAL dispTxt$ LENGTH 32, shown$ LENGTH 160
  shown$ = PrettyExpr$(txt$)
  BOX 4, 24, 312, 62, 1, ColrBright, ColrPanel
  TEXT 10, 34, "CMD_IN>", "LM", 1, 1, ColrBright, ColrPanel
  TEXT 310, 34, "[MODE: DEG MIN]", "RM", 1, 1, ColrMid, ColrPanel

  IF LEN(shown$) > 16 THEN
    dispTxt$ = "<" + RIGHT$(shown$, 16) + CHR$(219)
  ELSE
    dispTxt$ = shown$ + CHR$(219)
  ENDIF
  TEXT 310, 63, dispTxt$, "RM", 1, 2, ColrBright, ColrPanel
END SUB

SUB UpdateInfoBar
  BOX 4, 24, 312, 62, 1, ColrMid, ColrBG
  TEXT 10, 34, "OUT[A]>", "LM", 1, 1, ColrMid, ColrBG

  IF ExprDisplay(1) <> "" THEN
    TEXT 310, 34, FixLen$(ExprDisplay(1), 24), "RM", 1, 1, ColrMid, ColrBG
  ENDIF
  TEXT 310, 63, FixLen$(NumFmt$(Ans(1)), 18), "RM", 1, 2, ColrBright, ColrBG
END SUB

FUNCTION NumFmt$(v AS FLOAT) AS STRING
  LOCAL s$ LENGTH 32, dotPos AS INTEGER
  IF v = 0 THEN
    NumFmt$ = "0"
    EXIT FUNCTION
  ENDIF
  IF ABS(v) >= 1E12 OR (ABS(v) > 0 AND ABS(v) < 1E-6) THEN
    NumFmt$ = STR$(v)
    EXIT FUNCTION
  ENDIF
  s$ = FORMAT$(v, "%.8f")
  dotPos = INSTR(s$, ".")
  IF dotPos > 0 THEN
    DO WHILE RIGHT$(s$, 1) = "0"
      s$ = LEFT$(s$, LEN(s$) - 1)
    LOOP
    IF RIGHT$(s$, 1) = "." THEN s$ = LEFT$(s$, LEN(s$) - 1)
  ENDIF
  NumFmt$ = s$
END FUNCTION

FUNCTION FixLen$(file$, maxL AS INTEGER) AS STRING
  IF LEN(file$) > maxL THEN FixLen$ = LEFT$(file$, maxL - 3) + "..." ELSE FixLen$ = file$
END FUNCTION

FUNCTION ReplaceVar$(src$, varName$, valStr$) AS STRING
  LOCAL p AS INTEGER, prevCh AS INTEGER, nextCh AS INTEGER, isWord AS INTEGER, cleanVal$ LENGTH 32
  cleanVal$ = TRIM$(valStr$)
  p = INSTR(src$, varName$)
  DO WHILE p > 0
    isWord = 0
    IF p > 1 THEN
      prevCh = PEEK(VAR src$, p - 1)
      IF prevCh >= 65 AND prevCh <= 90 THEN isWord = 1
    ENDIF
    IF p < LEN(src$) THEN
      nextCh = PEEK(VAR src$, p + 1)
      IF (nextCh >= 65 AND nextCh <= 90) OR (nextCh >= 48 AND nextCh <= 57) THEN
        isWord = 1
      ENDIF
    ENDIF

    IF isWord = 0 THEN
      IF LEFT$(cleanVal$, 1) = "-" THEN
        src$ = LEFT$(src$, p - 1) + "(" + cleanVal$ + ")" + MID$(src$, p + 1)
        p = INSTR(p + LEN(cleanVal$) + 2, src$, varName$)
      ELSE
        src$ = LEFT$(src$, p - 1) + cleanVal$ + MID$(src$, p + 1)
        p = INSTR(p + LEN(cleanVal$), src$, varName$)
      ENDIF
    ELSE
      p = INSTR(p + 1, src$, varName$)
    ENDIF
  LOOP
  ReplaceVar$ = src$
END FUNCTION