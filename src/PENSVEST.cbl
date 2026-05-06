       IDENTIFICATION DIVISION.
       PROGRAM-ID. PENSVEST.
       AUTHOR.     PENSIFORM-TEAM.
      ******************************************************************
      *  PENSVEST - Apply ERISA §203 vesting schedule.                 *
      *                                                                *
      *  Plan election (per PM-FILLER(2:1)):                           *
      *     '5'  - 5-year cliff:    0% < 5 yrs, 100% at 5 yrs+         *
      *     'G'  - 3-to-7 graded:   20/40/60/80/100 at yrs 3,4,5,6,7   *
      *                                                                *
      *  Service for vesting (PM-VESTING-SVC) is computed elsewhere    *
      *  and includes pre-break service per ERISA §203(b)(3) "rule of  *
      *  parity": pre-break service of a non-vested participant is     *
      *  disregarded if break-in-service >= max(5, prior service).     *
      *                                                                *
      *  Output: PM-FILLER(3:5) = vested percentage as 9V9999          *
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT PARTMAST ASSIGN TO PARTMAST
                  ORGANIZATION IS INDEXED
                  ACCESS MODE IS DYNAMIC
                  RECORD KEY IS PM-SSN
                  FILE STATUS IS WS-PM-STATUS.

       DATA DIVISION.
       FILE SECTION.
       FD  PARTMAST.
           COPY PARTMAST.

       WORKING-STORAGE SECTION.
       01  WS-PM-STATUS                PIC XX VALUE '00'.
       01  WS-VEST-PCT                 PIC S9V9(04) COMP-3 VALUE 0.
       01  WS-SVC-INT                  PIC 9(03)    COMP   VALUE 0.
       01  WS-BREAK-LEN                PIC 9(03)    COMP   VALUE 0.
       01  WS-PRIOR-SVC                PIC 9(03)    COMP   VALUE 0.

       COPY RETCODES.

       LINKAGE SECTION.
       01  LK-SSN                      PIC X(09).
       01  LK-RC                       PIC S9(04) COMP.

       PROCEDURE DIVISION USING LK-SSN LK-RC.
       MAIN-PARA.
           MOVE RC-OK TO LK-RC
           OPEN I-O PARTMAST
           MOVE LK-SSN TO PM-SSN
           READ PARTMAST
              INVALID KEY
                 MOVE RC-NOT-FOUND TO LK-RC
                 CLOSE PARTMAST
                 GOBACK
           END-READ

           PERFORM CHECK-RULE-OF-PARITY
           PERFORM APPLY-SCHEDULE

           MOVE WS-VEST-PCT TO PM-FILLER(3:5)
           REWRITE PARTICIPANT-MASTER
           CLOSE PARTMAST
           GOBACK
           .

       CHECK-RULE-OF-PARITY.
      *    If participant terminated, was non-vested, and was rehired
      *    after a break >= prior service, pre-break service is wiped.
           IF PM-TERM-DT NOT = 0 AND PM-REHIRE-DT NOT = 0
              COMPUTE WS-BREAK-LEN =
                  (PM-REHIRE-DT - PM-TERM-DT) / 10000
              COMPUTE WS-PRIOR-SVC = PM-VESTING-SVC
              IF WS-BREAK-LEN > WS-PRIOR-SVC
                 COMPUTE PM-VESTING-SVC =
                         PM-VESTING-SVC - WS-PRIOR-SVC
              END-IF
           END-IF
           .

       APPLY-SCHEDULE.
           COMPUTE WS-SVC-INT = PM-VESTING-SVC

           EVALUATE PM-FILLER(2:1)
              WHEN '5'
                 IF WS-SVC-INT > 5
                    MOVE 1.0000 TO WS-VEST-PCT
                 ELSE
                    MOVE 0.0000 TO WS-VEST-PCT
                 END-IF
              WHEN 'G'
                 EVALUATE WS-SVC-INT
                    WHEN 0  MOVE 0.0000 TO WS-VEST-PCT
                    WHEN 1  MOVE 0.0000 TO WS-VEST-PCT
                    WHEN 2  MOVE 0.0000 TO WS-VEST-PCT
                    WHEN 3  MOVE 0.2000 TO WS-VEST-PCT
                    WHEN 4  MOVE 0.4000 TO WS-VEST-PCT
                    WHEN 5  MOVE 0.6000 TO WS-VEST-PCT
                    WHEN 6  MOVE 0.8000 TO WS-VEST-PCT
                    WHEN OTHER MOVE 1.0000 TO WS-VEST-PCT
                 END-EVALUATE
              WHEN OTHER
                 MOVE 1.0000 TO WS-VEST-PCT
           END-EVALUATE
           .
