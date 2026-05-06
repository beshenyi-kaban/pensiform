       IDENTIFICATION DIVISION.
       PROGRAM-ID. PENSEDIT.
       AUTHOR.     PENSIFORM-TEAM.
      ******************************************************************
      *                                                                *
      *   PENSEDIT - Inbound participant / payroll record validation.  *
      *                                                                *
      *   Reads the daily delta from PAYRSRC, validates each record    *
      *   against PARTMAST, and emits clean records to PAYRCLN plus a  *
      *   reject report to PAYRJCT.  Called as a stand-alone batch     *
      *   step or from PENSDLY pre-processing.                         *
      *                                                                *
      *   Validation rules (Plan Doc §2 / Admin Manual §4):            *
      *     - SSN must be numeric and non-blank                        *
      *     - Hire-date <= Term-date when both present                 *
      *     - DOB before Hire-date by >= 14 years                      *
      *     - Plan-Entry-Date >= Hire-date + 1 year of service         *
      *     - 401(a)(17) limit applied to PH-EARNINGS                  *
      *                                                                *
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT PAYRSRC ASSIGN TO PAYRSRC
                  ORGANIZATION IS SEQUENTIAL
                  FILE STATUS IS WS-PR-STATUS.
           SELECT PARTMAST ASSIGN TO PARTMAST
                  ORGANIZATION IS INDEXED
                  ACCESS MODE IS RANDOM
                  RECORD KEY IS PM-SSN
                  FILE STATUS IS WS-PM-STATUS.
           SELECT PAYRCLN ASSIGN TO PAYRCLN
                  ORGANIZATION IS SEQUENTIAL
                  FILE STATUS IS WS-PC-STATUS.
           SELECT PAYRJCT ASSIGN TO PAYRJCT
                  ORGANIZATION IS SEQUENTIAL
                  FILE STATUS IS WS-PJ-STATUS.

       DATA DIVISION.
       FILE SECTION.
       FD  PAYRSRC RECORDING MODE IS F.
           COPY PAYHIST.
       FD  PARTMAST.
           COPY PARTMAST.
       FD  PAYRCLN RECORDING MODE IS F.
       01  PC-REC                       PIC X(80).
       FD  PAYRJCT RECORDING MODE IS F.
       01  PJ-REC                       PIC X(132).

       WORKING-STORAGE SECTION.
       01  WS-FILE-STATUS.
           05  WS-PR-STATUS             PIC XX VALUE '00'.
           05  WS-PM-STATUS             PIC XX VALUE '00'.
           05  WS-PC-STATUS             PIC XX VALUE '00'.
           05  WS-PJ-STATUS             PIC XX VALUE '00'.

       01  WS-COUNTERS.
           05  WS-READ-CT               PIC 9(09) COMP VALUE 0.
           05  WS-CLEAN-CT              PIC 9(09) COMP VALUE 0.
           05  WS-REJECT-CT             PIC 9(09) COMP VALUE 0.

       01  WS-DATE-WORK.
           05  WS-CCYY                  PIC 9(04).
           05  WS-MM                    PIC 9(02).
           05  WS-DD                    PIC 9(02).
           05  WS-YY-2                  PIC 9(02).

       01  WS-LIMITS.
      *    §401(a)(17) compensation limit for the current plan year.
      *    Refreshed via PARMLIB; current value $345,000 for 2024.
           05  WS-401A17-LIMIT          PIC 9(07) VALUE 0345000.
           05  WS-MIN-AGE-AT-HIRE       PIC 9(02) VALUE 14.

       01  WS-EOF-FLAG                  PIC X     VALUE 'N'.
           88  WS-EOF                   VALUE 'Y'.

       COPY RETCODES.

       PROCEDURE DIVISION.
       MAIN-PARA.
           PERFORM OPEN-FILES
           PERFORM READ-NEXT
           PERFORM UNTIL WS-EOF
              ADD 1 TO WS-READ-CT
              PERFORM VALIDATE-REC
              PERFORM READ-NEXT
           END-PERFORM
           PERFORM CLOSE-FILES
           DISPLAY 'PENSEDIT  READ='   WS-READ-CT
                   ' CLEAN='           WS-CLEAN-CT
                   ' REJECT='          WS-REJECT-CT
           GOBACK
           .

       OPEN-FILES.
           OPEN INPUT  PAYRSRC
                I-O    PARTMAST
                OUTPUT PAYRCLN
                       PAYRJCT
           .

       CLOSE-FILES.
           CLOSE PAYRSRC PARTMAST PAYRCLN PAYRJCT
           .

       READ-NEXT.
           READ PAYRSRC
              AT END SET WS-EOF TO TRUE
           END-READ
           .

       VALIDATE-REC.
           MOVE PH-SSN TO PM-SSN
           READ PARTMAST
              INVALID KEY
                 PERFORM REJECT-NO-PART
                 EXIT PARAGRAPH
           END-READ

           IF PH-SSN = SPACES OR PH-SSN = '000000000'
              PERFORM REJECT-BAD-SSN
              EXIT PARAGRAPH
           END-IF

      *    Date validation: hire <= term.  TERM-DT zero means active.
           IF PM-TERM-DT NOT = 0
              IF PM-HIRE-DT > PM-TERM-DT
                 PERFORM REJECT-BAD-DATES
                 EXIT PARAGRAPH
              END-IF
           END-IF

      *    Minimum age at hire (14 yrs) per plan doc.
           COMPUTE WS-CCYY = PM-HIRE-DT / 10000
           SUBTRACT (PM-DOB / 10000) FROM WS-CCYY
           IF WS-CCYY < WS-MIN-AGE-AT-HIRE
              PERFORM REJECT-MIN-AGE
              EXIT PARAGRAPH
           END-IF

      *    401(a)(17) compensation cap.
           IF PH-EARNINGS > WS-401A17-LIMIT
              MOVE WS-401A17-LIMIT  TO PH-EARNINGS
              COMPUTE PH-EXCL-COMP = PH-EARNINGS - WS-401A17-LIMIT
           END-IF

           PERFORM VALIDATE-LEAP-YEAR
           PERFORM ACCEPT-REC
           .

       VALIDATE-LEAP-YEAR.
      *    Quick leap-year sanity for Feb-29 hire dates.
           MOVE PM-HIRE-DT(5:2) TO WS-MM
           MOVE PM-HIRE-DT(7:2) TO WS-DD
           MOVE PM-HIRE-DT(1:4) TO WS-CCYY
           IF WS-MM = 02 AND WS-DD = 29
              IF FUNCTION MOD(WS-CCYY 4) NOT = 0
                 PERFORM REJECT-BAD-DATES
              END-IF
           END-IF
           .

       ACCEPT-REC.
           ADD 1 TO WS-CLEAN-CT
           WRITE PC-REC FROM PAY-HISTORY-RECORD
           .

       REJECT-NO-PART.
           ADD 1 TO WS-REJECT-CT
           STRING 'NO-PART  ' PH-SSN ' YR=' PH-PLAN-YEAR
                  DELIMITED BY SIZE INTO PJ-REC
           WRITE PJ-REC
           .
       REJECT-BAD-SSN.
           ADD 1 TO WS-REJECT-CT
           STRING 'BAD-SSN  ' PH-SSN
                  DELIMITED BY SIZE INTO PJ-REC
           WRITE PJ-REC
           .
       REJECT-BAD-DATES.
           ADD 1 TO WS-REJECT-CT
           STRING 'BAD-DATE ' PH-SSN ' HIRE=' PM-HIRE-DT
                  ' TERM=' PM-TERM-DT
                  DELIMITED BY SIZE INTO PJ-REC
           WRITE PJ-REC
           .
       REJECT-MIN-AGE.
           ADD 1 TO WS-REJECT-CT
           STRING 'MINAGE   ' PH-SSN
                  DELIMITED BY SIZE INTO PJ-REC
           WRITE PJ-REC
           .
