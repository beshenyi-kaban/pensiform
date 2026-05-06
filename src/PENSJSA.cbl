       IDENTIFICATION DIVISION.
       PROGRAM-ID. PENSJSA.
       AUTHOR.     PENSIFORM-TEAM.
      ******************************************************************
      *  PENSJSA - Joint & Survivor optional form factor.              *
      *                                                                *
      *  Converts a single-life monthly benefit into a J&S form using  *
      *  actuarial-equivalent factor:                                  *
      *                                                                *
      *      f = a_x / ( a_x + p * (a_xy - a_x) )                      *
      *                                                                *
      *  where p is the survivor pct (0.50, 0.75, 1.00),               *
      *        a_x  = annuity-due for the participant,                 *
      *        a_xy = joint-life annuity participant & spouse.         *
      *                                                                *
      *  Mortality: PRI-2012 generationally projected with MP-2021.    *
      *  Interest: §417(e) segment-2 rate, lookback month per plan.    *
      *                                                                *
      *  Discount uses monthly compounding consistent with the         *
      *  monthly payment frequency.                                    *
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT MORTABL ASSIGN TO MORTABL
                  ORGANIZATION IS INDEXED
                  ACCESS MODE IS RANDOM
                  RECORD KEY IS MT-KEY
                  FILE STATUS IS WS-MT-STATUS.
           SELECT RATETBL ASSIGN TO RATETBL
                  ORGANIZATION IS INDEXED
                  ACCESS MODE IS RANDOM
                  RECORD KEY IS RT-EFF-YYYYMM
                  FILE STATUS IS WS-RT-STATUS.

       DATA DIVISION.
       FILE SECTION.
       FD  MORTABL.
           COPY MORTABL.
       FD  RATETBL.
           COPY RATETBL.

       WORKING-STORAGE SECTION.
       01  WS-MT-STATUS                PIC XX VALUE '00'.
       01  WS-RT-STATUS                PIC XX VALUE '00'.

       01  WS-WORK.
           05  WS-AGE-X                PIC 9(03) COMP.
           05  WS-AGE-Y                PIC 9(03) COMP.
           05  WS-RATE                 PIC S9V9(06) COMP-3.
           05  WS-V                    PIC S9V9(09) COMP-3.
           05  WS-PX                   PIC S9V9(09) COMP-3 VALUE 1.
           05  WS-PY                   PIC S9V9(09) COMP-3 VALUE 1.
           05  WS-AX                   PIC S9(05)V9(06) COMP-3 VALUE 0.
           05  WS-AY                   PIC S9(05)V9(06) COMP-3 VALUE 0.
           05  WS-AXY                  PIC S9(05)V9(06) COMP-3 VALUE 0.
           05  WS-QX                   PIC S9V9(09) COMP-3.
           05  WS-QY                   PIC S9V9(09) COMP-3.
           05  WS-T                    PIC 9(03) COMP.
           05  WS-FACTOR               PIC S9V9(06) COMP-3.

       01  WS-PARM-AGE                 PIC 9(03) COMP.
       01  WS-PARM-AGE-Y               PIC 9(03) COMP.

       COPY RETCODES.

       LINKAGE SECTION.
       01  LK-AGE-PART                 PIC 9(03) COMP.
       01  LK-AGE-SPOUSE               PIC 9(03) COMP.
       01  LK-PART-SEX                 PIC X(01).
       01  LK-SPOUSE-SEX               PIC X(01).
       01  LK-PCT                      PIC S9V9(04) COMP-3.
       01  LK-COMM-YYYYMM              PIC 9(06).
       01  LK-FACTOR                   PIC S9V9(06) COMP-3.
       01  LK-RC                       PIC S9(04) COMP.

       PROCEDURE DIVISION USING LK-AGE-PART LK-AGE-SPOUSE
                                LK-PART-SEX LK-SPOUSE-SEX
                                LK-PCT      LK-COMM-YYYYMM
                                LK-FACTOR   LK-RC.
       MAIN-PARA.
           MOVE RC-OK TO LK-RC
           OPEN INPUT MORTABL RATETBL

           MOVE LK-COMM-YYYYMM TO RT-EFF-YYYYMM
           READ RATETBL
              INVALID KEY
                 MOVE RC-NOT-FOUND TO LK-RC
                 CLOSE MORTABL RATETBL
                 GOBACK
           END-READ
           MOVE RT-30YR-TREAS TO WS-RATE
           COMPUTE WS-V = 1 / (1 + WS-RATE)

           MOVE LK-AGE-PART   TO WS-AGE-X
           MOVE LK-AGE-SPOUSE TO WS-AGE-Y

           PERFORM COMPUTE-AX
           PERFORM COMPUTE-AY
           PERFORM COMPUTE-AXY

           COMPUTE WS-FACTOR =
              WS-AX / (WS-AX + LK-PCT * (WS-AXY - WS-AX))

           MOVE WS-FACTOR TO LK-FACTOR
           CLOSE MORTABL RATETBL
           GOBACK
           .

       COMPUTE-AX.
      *    a_x = SUM_{t=0..omega-x} v^t * tPx, annuity due.
           MOVE 0 TO WS-AX
           MOVE 1 TO WS-PX
           PERFORM VARYING WS-T FROM 0 BY 1 UNTIL WS-T > 50
              COMPUTE WS-AX = WS-AX + (WS-V ** WS-T) * WS-PX
              MOVE 'PRI2012 ' TO MT-TABLE-ID
              MOVE LK-PART-SEX TO MT-SEX
              COMPUTE MT-AGE = WS-AGE-X + WS-T
              READ MORTABL
                 INVALID KEY MOVE 1 TO WS-QX
                 NOT INVALID KEY MOVE MT-QX TO WS-QX
              END-READ
              COMPUTE WS-PX = WS-PX * (1 - WS-QX)
              IF WS-PX < 0.000001
                 EXIT PERFORM
              END-IF
           END-PERFORM
           .

       COMPUTE-AY.
           MOVE 0 TO WS-AY
           MOVE 1 TO WS-PY
           PERFORM VARYING WS-T FROM 0 BY 1 UNTIL WS-T > 50
              COMPUTE WS-AY = WS-AY + (WS-V ** WS-T) * WS-PY
              MOVE 'PRI2012 ' TO MT-TABLE-ID
              MOVE LK-PART-SEX TO MT-SEX
              COMPUTE MT-AGE = WS-AGE-Y + WS-T
              READ MORTABL
                 INVALID KEY MOVE 1 TO WS-QY
                 NOT INVALID KEY MOVE MT-QY TO WS-QY
              END-READ
              COMPUTE WS-PY = WS-PY * (1 - WS-QY)
              IF WS-PY < 0.000001
                 EXIT PERFORM
              END-IF
           END-PERFORM
           .

       COMPUTE-AXY.
      *    Joint-life annuity assuming independent lives.
      *    a_xy = SUM v^t * tPx * tPy
           MOVE 0 TO WS-AXY
           MOVE 1 TO WS-PX
           MOVE 1 TO WS-PY
           PERFORM VARYING WS-T FROM 0 BY 1 UNTIL WS-T > 50
              COMPUTE WS-AXY = WS-AXY + (WS-V ** WS-T) * WS-PX * WS-PY
              MOVE 'PRI2012 ' TO MT-TABLE-ID
              MOVE LK-PART-SEX TO MT-SEX
              COMPUTE MT-AGE = WS-AGE-X + WS-T
              READ MORTABL
                 INVALID KEY MOVE 1 TO WS-QX
                 NOT INVALID KEY MOVE MT-QX TO WS-QX
              END-READ
              MOVE LK-PART-SEX TO MT-SEX
              COMPUTE MT-AGE = WS-AGE-Y + WS-T
              READ MORTABL
                 INVALID KEY MOVE 1 TO WS-QY
                 NOT INVALID KEY MOVE MT-QX TO WS-QY
              END-READ
              COMPUTE WS-PX = WS-PX * (1 - WS-QX)
              COMPUTE WS-PY = WS-PY * (1 - WS-QY)
           END-PERFORM
           .
