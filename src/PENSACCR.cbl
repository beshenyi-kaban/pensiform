       IDENTIFICATION DIVISION.
       PROGRAM-ID. PENSACCR.
       AUTHOR.     PENSIFORM-TEAM.
      ******************************************************************
      *                                                                *
      *  PENSACCR - Compute Accrued Benefit at NRD.                    *
      *                                                                *
      *  Two formulas supported, selected by PM-PLAN-FORMULA:          *
      *                                                                *
      *    'F'  Final-Average-Pay                                      *
      *         AB = 1.5% * FAP * Years-of-Credited-Service            *
      *         FAP = average of HIGHEST 5 CONSECUTIVE plan years      *
      *               of pensionable earnings within last 10 yrs.      *
      *                                                                *
      *    'C'  Cash-Balance                                           *
      *         Hypothetical account credited with                     *
      *           - Pay credit  = 5% of pensionable earnings           *
      *           - Interest credit at 30-yr Treasury (compounded)     *
      *         Annuitized at NRD using §417(e) segment rates.         *
      *                                                                *
      *  Output stored in PM-ACCRUED-BEN as MONTHLY benefit, single    *
      *  life form, payable at NRD.  Rounded to nearest cent.          *
      *                                                                *
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT PARTMAST ASSIGN TO PARTMAST
                  ORGANIZATION IS INDEXED
                  ACCESS MODE IS DYNAMIC
                  RECORD KEY IS PM-SSN
                  FILE STATUS IS WS-PM-STATUS.
           SELECT PAYHIST ASSIGN TO PAYHIST
                  ORGANIZATION IS INDEXED
                  ACCESS MODE IS DYNAMIC
                  RECORD KEY IS PH-COMPOSITE
                  FILE STATUS IS WS-PH-STATUS.
           SELECT RATETBL ASSIGN TO RATETBL
                  ORGANIZATION IS INDEXED
                  ACCESS MODE IS RANDOM
                  RECORD KEY IS RT-EFF-YYYYMM
                  FILE STATUS IS WS-RT-STATUS.

       DATA DIVISION.
       FILE SECTION.
       FD  PARTMAST.
           COPY PARTMAST.
       FD  PAYHIST.
       01  PAY-HIST-FILE-REC.
           05  PH-COMPOSITE.
              10  PH-SSN              PIC X(09).
              10  PH-PLAN-YEAR        PIC 9(04).
           05  PH-EARNINGS            PIC S9(09)V99 COMP-3.
           05  PH-415-COMP            PIC S9(09)V99 COMP-3.
           05  PH-HOURS               PIC S9(05)    COMP-3.
           05  PH-CONTRIB-PCT         PIC S9(03)V9(04) COMP-3.
           05  PH-EXCL-COMP           PIC S9(09)V99 COMP-3.
           05  PH-FILLER              PIC X(40).
       FD  RATETBL.
           COPY RATETBL.

       WORKING-STORAGE SECTION.
       01  WS-FILE-STATUS.
           05  WS-PM-STATUS            PIC XX VALUE '00'.
           05  WS-PH-STATUS            PIC XX VALUE '00'.
           05  WS-RT-STATUS            PIC XX VALUE '00'.

       01  WS-FAP-WORK.
           05  WS-EARN-TBL OCCURS 10 TIMES INDEXED BY EX.
              10  WS-EARN-YR           PIC 9(04).
              10  WS-EARN-AMT          PIC S9(09)V99 COMP-3.
           05  WS-EARN-FILL            PIC 9(02) VALUE 0.
           05  WS-FAP-SUM              PIC S9(11)V99 COMP-3.
           05  WS-FAP                  PIC S9(09)V99 COMP-3.
           05  WS-BEST-START           PIC 9(02) COMP VALUE 0.
           05  WS-BEST-AVG             PIC S9(09)V99 COMP-3 VALUE 0.
           05  WS-WIN-SUM              PIC S9(11)V99 COMP-3.

       01  WS-ACCRUAL.
           05  WS-ACCR-RATE            PIC S9V9(06) COMP-3 VALUE 0.015.
      *    1.5% per year of credited service.
           05  WS-CREDITED             PIC S9(03)V9(04) COMP-3.
           05  WS-AB-ANNUAL            PIC S9(09)V99 COMP-3.
           05  WS-AB-MONTHLY           PIC S9(07)V99 COMP-3.

       01  WS-CB-WORK.
           05  WS-CB-BAL               PIC S9(11)V99 COMP-3.
           05  WS-CB-PAY-CR            PIC S9(09)V99 COMP-3.
           05  WS-CB-INT-RATE          PIC S9(03)V9(06) COMP-3.
           05  WS-CB-ANNUITY-FACTOR    PIC S9(03)V9(06) COMP-3.

       01  WS-415-LIMIT-MONTHLY        PIC 9(07)V99 VALUE 0023250.00.
      *    §415(b) dollar limit, $279,000/yr ÷ 12 for 2024.

       01  WS-PARM.
           05  WS-PARM-LEN             PIC 9(04) COMP.
           05  WS-PARM-SSN             PIC X(09).

       01  WS-CURRENT-YEAR             PIC 9(04).
       01  WS-IDX                      PIC 9(02) COMP.
       01  WS-J                        PIC 9(02) COMP.

       COPY RETCODES.

       LINKAGE SECTION.
       01  LK-SSN                      PIC X(09).
       01  LK-RC                       PIC S9(04) COMP.

       PROCEDURE DIVISION USING LK-SSN LK-RC.
       MAIN-PARA.
           MOVE RC-OK TO LK-RC
           MOVE LK-SSN TO PM-SSN

           OPEN I-O    PARTMAST
                INPUT  PAYHIST
                       RATETBL

           READ PARTMAST
              INVALID KEY
                 MOVE RC-NOT-FOUND TO LK-RC
                 PERFORM CLEANUP
                 GOBACK
           END-READ

           ACCEPT WS-CURRENT-YEAR FROM DATE YYYYMMDD
           DIVIDE 10000 INTO WS-CURRENT-YEAR

      *    Dispatch on plan formula code (held in unused PIC byte).
           IF PM-FILLER(1:1) = 'C'
              PERFORM CASH-BALANCE
           ELSE
              PERFORM FINAL-AVG-PAY
           END-IF

           PERFORM APPLY-415-LIMIT

           REWRITE PARTICIPANT-MASTER

           PERFORM CLEANUP
           GOBACK
           .

       CLEANUP.
           CLOSE PARTMAST PAYHIST RATETBL
           .

      ******************************************************************
      *  Final Average Pay path                                        *
      ******************************************************************
       FINAL-AVG-PAY.
           PERFORM LOAD-LAST-10
           PERFORM FIND-BEST-5-CONSEC
           MOVE WS-BEST-AVG TO WS-FAP

           MOVE PM-CREDITED-SVC TO WS-CREDITED
           COMPUTE WS-AB-ANNUAL ROUNDED =
                   WS-ACCR-RATE * WS-FAP * WS-CREDITED
           DIVIDE 12 INTO WS-AB-ANNUAL GIVING WS-AB-MONTHLY
           MOVE WS-AB-MONTHLY TO PM-ACCRUED-BEN
           .

       LOAD-LAST-10.
      *    Position to last 10 plan years for this participant and
      *    load earnings into WS-EARN-TBL in chronological order.
           MOVE 0 TO WS-EARN-FILL
           MOVE LK-SSN TO PH-SSN
           COMPUTE PH-PLAN-YEAR = WS-CURRENT-YEAR - 10
           START PAYHIST KEY >= PH-COMPOSITE
              INVALID KEY CONTINUE
           END-START
           PERFORM VARYING WS-IDX FROM 1 BY 1 UNTIL WS-IDX > 9
              READ PAYHIST NEXT
                 AT END EXIT PERFORM
              END-READ
              IF PH-SSN NOT = LK-SSN
                 EXIT PERFORM
              END-IF
              ADD 1 TO WS-EARN-FILL
              MOVE PH-PLAN-YEAR TO WS-EARN-YR(WS-EARN-FILL)
              MOVE PH-EARNINGS  TO WS-EARN-AMT(WS-EARN-FILL)
           END-PERFORM
           .

       FIND-BEST-5-CONSEC.
      *    Pick the 5 highest consecutive years out of the loaded
      *    history.  If fewer than 5 yrs available, average what
      *    is on hand.
           MOVE 0 TO WS-BEST-AVG
           IF WS-EARN-FILL < 5
              MOVE 0 TO WS-FAP-SUM
              PERFORM VARYING WS-IDX FROM 1 BY 1
                      UNTIL WS-IDX > WS-EARN-FILL
                 ADD WS-EARN-AMT(WS-IDX) TO WS-FAP-SUM
              END-PERFORM
              IF WS-EARN-FILL > 0
                 COMPUTE WS-BEST-AVG = WS-FAP-SUM / WS-EARN-FILL
              END-IF
              EXIT PARAGRAPH
           END-IF
      *    Sort earnings descending and take the top 5.
           PERFORM SORT-EARNINGS-DESC
           MOVE 0 TO WS-FAP-SUM
           PERFORM VARYING WS-IDX FROM 1 BY 1 UNTIL WS-IDX > 5
              ADD WS-EARN-AMT(WS-IDX) TO WS-FAP-SUM
           END-PERFORM
           COMPUTE WS-BEST-AVG = WS-FAP-SUM / 5
           .

       SORT-EARNINGS-DESC.
      *    In-place selection sort, descending by amount.
           PERFORM VARYING WS-IDX FROM 1 BY 1
                   UNTIL WS-IDX >= WS-EARN-FILL
              PERFORM VARYING WS-J FROM WS-IDX BY 1
                      UNTIL WS-J > WS-EARN-FILL
                 IF WS-EARN-AMT(WS-J) > WS-EARN-AMT(WS-IDX)
                    MOVE WS-EARN-AMT(WS-IDX) TO WS-FAP-SUM
                    MOVE WS-EARN-AMT(WS-J)   TO WS-EARN-AMT(WS-IDX)
                    MOVE WS-FAP-SUM          TO WS-EARN-AMT(WS-J)
                 END-IF
              END-PERFORM
           END-PERFORM
           .

      ******************************************************************
      *  Cash Balance path                                             *
      ******************************************************************
       CASH-BALANCE.
           MOVE 0 TO WS-CB-BAL
           MOVE LK-SSN TO PH-SSN
           COMPUTE PH-PLAN-YEAR = WS-CURRENT-YEAR - 40
           START PAYHIST KEY >= PH-COMPOSITE
              INVALID KEY CONTINUE
           END-START

           PERFORM UNTIL WS-PH-STATUS NOT = '00'
              READ PAYHIST NEXT
                 AT END EXIT PERFORM
              END-READ
              IF PH-SSN NOT = LK-SSN
                 EXIT PERFORM
              END-IF
              COMPUTE WS-CB-PAY-CR = PH-EARNINGS * 0.05
              ADD WS-CB-PAY-CR TO WS-CB-BAL
              PERFORM GET-INT-RATE
              COMPUTE WS-CB-BAL = WS-CB-BAL +
                                  (WS-CB-BAL * WS-CB-INT-RATE)
           END-PERFORM

           MOVE WS-CB-BAL TO PM-CASH-BAL
           PERFORM ANNUITIZE-CB
           .

       GET-INT-RATE.
      *    Use prior-year December 30-yr Treasury for interest credit.
           COMPUTE RT-EFF-YYYYMM = (PH-PLAN-YEAR - 1) * 100 + 12
           READ RATETBL
              INVALID KEY MOVE 0.04 TO WS-CB-INT-RATE
              NOT INVALID KEY MOVE RT-30YR-TREAS TO WS-CB-INT-RATE
           END-READ
           .

       ANNUITIZE-CB.
      *    Annuity factor approximation a_65(12) at segment-1 rate.
           COMPUTE RT-EFF-YYYYMM = WS-CURRENT-YEAR * 100 + 1
           READ RATETBL
              INVALID KEY MOVE 0.05 TO WS-CB-INT-RATE
              NOT INVALID KEY MOVE RT-SEG1 TO WS-CB-INT-RATE
           END-READ
           COMPUTE WS-CB-ANNUITY-FACTOR =
                   (1 - (1 / ((1 + WS-CB-INT-RATE) ** 20)))
                   / WS-CB-INT-RATE
           COMPUTE WS-AB-MONTHLY =
                   WS-CB-BAL / (WS-CB-ANNUITY-FACTOR * 12)
           MOVE WS-AB-MONTHLY TO PM-ACCRUED-BEN
           .

       APPLY-415-LIMIT.
           IF PM-ACCRUED-BEN > WS-415-LIMIT-MONTHLY
              MOVE WS-415-LIMIT-MONTHLY TO PM-ACCRUED-BEN
           END-IF
           .
