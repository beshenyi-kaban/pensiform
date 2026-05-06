       IDENTIFICATION DIVISION.
       PROGRAM-ID. PENSLMP.
       AUTHOR.     PENSIFORM-TEAM.
      ******************************************************************
      *  PENSLMP - Lump-sum present value under IRC §417(e)(3).        *
      *                                                                *
      *  PV(monthly_benefit) = 12 * MB * a_x^(12)                      *
      *  where a_x^(12) is computed using the three §417(e) segment    *
      *  rates (years 1-5 / 6-20 / 21+) applied to expected payments   *
      *  by deferral year, with mortality from PRI-2012 unisex blend   *
      *  (prescribed Applicable Mortality Table).                      *
      *                                                                *
      *  Lookback month is plan-elected (PM-FILLER(8:2) holds offset   *
      *  in months from stability-period start).  Default = 0.         *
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
           05  WS-S1                   PIC S9V9(06) COMP-3.
           05  WS-S2                   PIC S9V9(06) COMP-3.
           05  WS-S3                   PIC S9V9(06) COMP-3.
           05  WS-V                    PIC S9V9(09) COMP-3.
           05  WS-PX                   PIC S9V9(09) COMP-3 VALUE 1.
           05  WS-AX                   PIC S9(05)V9(06) COMP-3 VALUE 0.
           05  WS-QX                   PIC S9V9(09) COMP-3.
           05  WS-T                    PIC 9(03) COMP.
           05  WS-DISC                 PIC S9(05)V9(09) COMP-3.

       01  WS-PV                       PIC S9(11)V99 COMP-3.

       COPY RETCODES.

       LINKAGE SECTION.
       01  LK-MONTHLY-BEN              PIC S9(07)V99 COMP-3.
       01  LK-AGE                      PIC 9(03) COMP.
       01  LK-SEX                      PIC X(01).
       01  LK-COMM-YYYYMM              PIC 9(06).
       01  LK-PV                       PIC S9(11)V99 COMP-3.
       01  LK-RC                       PIC S9(04) COMP.

       PROCEDURE DIVISION USING LK-MONTHLY-BEN LK-AGE LK-SEX
                                LK-COMM-YYYYMM LK-PV LK-RC.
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
           MOVE RT-SEG1 TO WS-S1
           MOVE RT-SEG2 TO WS-S2
           MOVE RT-SEG3 TO WS-S3

           MOVE 0 TO WS-AX
           MOVE 1 TO WS-PX
           MOVE 1 TO WS-DISC

           PERFORM VARYING WS-T FROM 0 BY 1 UNTIL WS-T > 60
      *       Pick segment rate by years of deferral.
              EVALUATE TRUE
                 WHEN WS-T < 5
                    COMPUTE WS-V = 1 / (1 + WS-S1)
                 WHEN WS-T < 20
                    COMPUTE WS-V = 1 / (1 + WS-S2)
                 WHEN OTHER
                    COMPUTE WS-V = 1 / (1 + WS-S3)
              END-EVALUATE
              COMPUTE WS-DISC = WS-DISC * WS-V
              COMPUTE WS-AX   = WS-AX + WS-DISC * WS-PX

              MOVE 'PRI2012U' TO MT-TABLE-ID
              MOVE 'U'        TO MT-SEX
              COMPUTE MT-AGE = LK-AGE + WS-T
              READ MORTABL
                 INVALID KEY MOVE 1 TO WS-QX
                 NOT INVALID KEY MOVE MT-QX TO WS-QX
              END-READ
              COMPUTE WS-PX = WS-PX * (1 - WS-QX)
              IF WS-PX < 0.000001
                 EXIT PERFORM
              END-IF
           END-PERFORM

           COMPUTE WS-PV ROUNDED = LK-MONTHLY-BEN * WS-AX
           MOVE WS-PV TO LK-PV

           CLOSE MORTABL RATETBL
           GOBACK
           .
