       IDENTIFICATION DIVISION.
       PROGRAM-ID. PENSPBGC.
       AUTHOR.     PENSIFORM-TEAM.
      ******************************************************************
      *  PENSPBGC - PBGC §4006 premium computation.                    *
      *                                                                *
      *  Flat-rate premium    : per-participant rate * participant ct  *
      *                          (count as of last day of preceding    *
      *                          plan year)                            *
      *  Variable-rate premium: rate per $1,000 of Unfunded Vested     *
      *                          Benefits, capped per participant      *
      *                                                                *
      *  Output written to PBGCOUT (one record per plan).              *
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT PARTMAST ASSIGN TO PARTMAST
                  ORGANIZATION IS INDEXED
                  ACCESS MODE IS SEQUENTIAL
                  RECORD KEY IS PM-SSN
                  FILE STATUS IS WS-PM-STATUS.
           SELECT PBGCOUT ASSIGN TO PBGCOUT
                  ORGANIZATION IS SEQUENTIAL
                  FILE STATUS IS WS-PB-STATUS.

       DATA DIVISION.
       FILE SECTION.
       FD  PARTMAST.
           COPY PARTMAST.
       FD  PBGCOUT RECORDING MODE IS F.
       01  PB-REC                       PIC X(200).

       WORKING-STORAGE SECTION.
       01  WS-PM-STATUS                 PIC XX VALUE '00'.
       01  WS-PB-STATUS                 PIC XX VALUE '00'.

       01  WS-RATES.
      *    Per-participant flat rate, single-employer 2024 ($101).
           05  WS-FLAT-RATE             PIC 9(03)V99 VALUE 101.00.
      *    Variable-rate per $1,000 of UVB ($52 for 2024).
           05  WS-VRP-RATE              PIC 9(03)V99 VALUE 52.00.
      *    Per-participant cap on VRP ($686 for 2024).
           05  WS-VRP-CAP-PP            PIC 9(05)V99 VALUE 686.00.

       01  WS-COUNTERS.
           05  WS-PART-CT               PIC 9(09) COMP VALUE 0.
           05  WS-MVA                   PIC S9(13)V99 COMP-3 VALUE 0.
           05  WS-VESTED-LIAB           PIC S9(13)V99 COMP-3 VALUE 0.
           05  WS-UVB                   PIC S9(13)V99 COMP-3 VALUE 0.
           05  WS-FLAT-PREM             PIC S9(13)V99 COMP-3 VALUE 0.
           05  WS-VRP                   PIC S9(13)V99 COMP-3 VALUE 0.
           05  WS-VRP-CAP               PIC S9(13)V99 COMP-3 VALUE 0.
           05  WS-VRP-FINAL             PIC S9(13)V99 COMP-3 VALUE 0.
           05  WS-TOTAL                 PIC S9(13)V99 COMP-3 VALUE 0.

       01  WS-EOF                       PIC X VALUE 'N'.
           88  WS-AT-EOF                VALUE 'Y'.

       COPY RETCODES.

       LINKAGE SECTION.
       01  LK-PLAN-MVA                 PIC S9(13)V99 COMP-3.
       01  LK-PLAN-YEAR                PIC 9(04).
       01  LK-RC                       PIC S9(04) COMP.

       PROCEDURE DIVISION USING LK-PLAN-MVA LK-PLAN-YEAR LK-RC.
       MAIN-PARA.
           MOVE RC-OK TO LK-RC
           MOVE LK-PLAN-MVA TO WS-MVA
           OPEN INPUT  PARTMAST
                OUTPUT PBGCOUT

           PERFORM READ-PARTS
           PERFORM COMPUTE-FLAT
           PERFORM COMPUTE-VRP
           PERFORM WRITE-OUTPUT

           CLOSE PARTMAST PBGCOUT
           GOBACK
           .

       READ-PARTS.
           PERFORM UNTIL WS-AT-EOF
              READ PARTMAST NEXT
                 AT END SET WS-AT-EOF TO TRUE
                 NOT AT END
                    PERFORM ACCUM-PART
              END-READ
           END-PERFORM
           .

       ACCUM-PART.
           IF NOT PM-DECEASED
              ADD 1 TO WS-PART-CT
              ADD PM-PBGC-VESTED-LIAB TO WS-VESTED-LIAB
           END-IF
           .

       COMPUTE-FLAT.
           COMPUTE WS-FLAT-PREM ROUNDED =
                   WS-PART-CT * WS-FLAT-RATE
           .

       COMPUTE-VRP.
           COMPUTE WS-UVB = WS-VESTED-LIAB - WS-MVA
           IF WS-UVB < 0
              MOVE 0 TO WS-UVB
           END-IF
           COMPUTE WS-VRP ROUNDED = (WS-UVB / 1000) * WS-VRP-RATE
           COMPUTE WS-VRP-CAP = WS-PART-CT * WS-VRP-CAP-PP
           IF WS-VRP > WS-VRP-CAP
              MOVE WS-VRP-CAP TO WS-VRP-FINAL
           ELSE
              MOVE WS-VRP TO WS-VRP-FINAL
           END-IF
           COMPUTE WS-TOTAL = WS-FLAT-PREM + WS-VRP-FINAL
           .

       WRITE-OUTPUT.
           STRING 'PBGC ' LK-PLAN-YEAR
                  ' COUNT='   WS-PART-CT
                  ' FLAT='    WS-FLAT-PREM
                  ' VRP='     WS-VRP-FINAL
                  ' TOTAL='   WS-TOTAL
                  DELIMITED BY SIZE INTO PB-REC
           WRITE PB-REC
           .
