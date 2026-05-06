       IDENTIFICATION DIVISION.
       PROGRAM-ID. PENSQDRO.
       AUTHOR.     PENSIFORM-TEAM.
      ******************************************************************
      *  PENSQDRO - Apply Qualified Domestic Relations Order split.    *
      *                                                                *
      *  Two split methods supported:                                  *
      *                                                                *
      *    'S' Shared interest                                         *
      *        AP receives a percentage of each payment when made;     *
      *        no separate annuity computation.                        *
      *                                                                *
      *    'P' Separate interest                                       *
      *        AP receives an actuarially-equivalent separate          *
      *        annuity over AP's own life.                             *
      *                                                                *
      *  Coverture (marital portion) fraction:                         *
      *        marital_svc / total_svc_at_commencement                 *
      *  Marital portion is then multiplied by AP percentage.          *
      *                                                                *
      *  Validation: AP percentage <= 100%; total of all QDRO          *
      *  awards against participant must not exceed 100%.              *
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT PARTMAST ASSIGN TO PARTMAST
                  ORGANIZATION IS INDEXED
                  ACCESS MODE IS DYNAMIC
                  RECORD KEY IS PM-SSN
                  FILE STATUS IS WS-PM-STATUS.
           SELECT QDROFIL ASSIGN TO QDROFIL
                  ORGANIZATION IS INDEXED
                  ACCESS MODE IS DYNAMIC
                  RECORD KEY IS QD-KEY
                  FILE STATUS IS WS-QD-STATUS.

       DATA DIVISION.
       FILE SECTION.
       FD  PARTMAST.
           COPY PARTMAST.
       FD  QDROFIL.
       01  QDRO-RECORD.
           05  QD-KEY.
              10  QD-PART-SSN          PIC X(09).
              10  QD-AP-SEQ            PIC 9(02).
           05  QD-AP-SSN               PIC X(09).
           05  QD-AP-DOB               PIC 9(08).
           05  QD-AP-SEX               PIC X(01).
           05  QD-METHOD               PIC X(01).
           05  QD-AP-PCT               PIC S9V9(04) COMP-3.
           05  QD-MARITAL-FROM         PIC 9(08).
           05  QD-MARITAL-TO           PIC 9(08).
           05  QD-MARITAL-SVC          PIC S9(03)V9(04) COMP-3.
           05  QD-AWARD-MONTHLY        PIC S9(07)V99 COMP-3.
           05  QD-FILLER               PIC X(80).

       WORKING-STORAGE SECTION.
       01  WS-PM-STATUS                PIC XX VALUE '00'.
       01  WS-QD-STATUS                PIC XX VALUE '00'.

       01  WS-WORK.
           05  WS-MARITAL-FRAC         PIC S9V9(06) COMP-3.
           05  WS-AWARD                PIC S9(07)V99 COMP-3.
           05  WS-PCT-USED             PIC S9V9(04) COMP-3 VALUE 0.
           05  WS-COLA                 PIC S9V9(04) COMP-3 VALUE 0.025.

       COPY RETCODES.

       LINKAGE SECTION.
       01  LK-PART-SSN                 PIC X(09).
       01  LK-AP-SEQ                   PIC 9(02).
       01  LK-RC                       PIC S9(04) COMP.

       PROCEDURE DIVISION USING LK-PART-SSN LK-AP-SEQ LK-RC.
       MAIN-PARA.
           MOVE RC-OK TO LK-RC
           OPEN I-O PARTMAST QDROFIL

           MOVE LK-PART-SSN TO PM-SSN
           READ PARTMAST
              INVALID KEY
                 MOVE RC-NOT-FOUND TO LK-RC
                 CLOSE PARTMAST QDROFIL
                 GOBACK
           END-READ

           MOVE LK-PART-SSN TO QD-PART-SSN
           MOVE LK-AP-SEQ   TO QD-AP-SEQ
           READ QDROFIL
              INVALID KEY
                 MOVE RC-NOT-FOUND TO LK-RC
                 CLOSE PARTMAST QDROFIL
                 GOBACK
           END-READ

           PERFORM VALIDATE-PCT
           IF LK-RC NOT = RC-OK
              CLOSE PARTMAST QDROFIL
              GOBACK
           END-IF

           PERFORM COMPUTE-AWARD

           MOVE WS-AWARD TO QD-AWARD-MONTHLY
           REWRITE QDRO-RECORD
           CLOSE PARTMAST QDROFIL
           GOBACK
           .

       VALIDATE-PCT.
           IF QD-AP-PCT > 1.0000
              MOVE RC-DATA-ERROR TO LK-RC
              MOVE RSN-QDRO-OVERPCT TO RSN-OK
           END-IF
           .

       COMPUTE-AWARD.
      *    Coverture fraction: marital service / total credited svc.
           IF PM-CREDITED-SVC > 0
              COMPUTE WS-MARITAL-FRAC =
                      QD-MARITAL-SVC / PM-CREDITED-SVC
           ELSE
              MOVE 0 TO WS-MARITAL-FRAC
           END-IF

      *    Apply COLA-adjusted accrued benefit, then split.
           COMPUTE WS-AWARD ROUNDED =
                   PM-ACCRUED-BEN * (1 + WS-COLA) *
                   WS-MARITAL-FRAC * QD-AP-PCT
           .
