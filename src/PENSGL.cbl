       IDENTIFICATION DIVISION.
       PROGRAM-ID. PENSGL.
       AUTHOR.     PENSIFORM-TEAM.
      ******************************************************************
      *  PENSGL - Pension subledger -> GL hand-off.                    *
      *                                                                *
      *  Reads BENPAID (benefit payments made today) and PENSACT       *
      *  (actuarial cost components from valuation) and emits GLFEED.  *
      *                                                                *
      *  Postings (debit/credit per ASC 715):                          *
      *                                                                *
      *    Service cost          DR  Pension Expense                   *
      *                          CR  Pension Liability (PBO)           *
      *    Interest cost         DR  Pension Expense                   *
      *                          CR  Pension Liability (PBO)           *
      *    Expected return       DR  Pension Expense                   *
      *                          CR  Plan Assets                       *
      *    Benefit payment       DR  Pension Liability                 *
      *                          CR  Cash                              *
      *                                                                *
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT BENPAID ASSIGN TO BENPAID
                  ORGANIZATION IS INDEXED
                  ACCESS MODE IS SEQUENTIAL
                  RECORD KEY IS BP-KEY
                  FILE STATUS IS WS-BP-STATUS.
           SELECT PENSACT ASSIGN TO PENSACT
                  ORGANIZATION IS SEQUENTIAL
                  FILE STATUS IS WS-PA-STATUS.
           SELECT GLFEED  ASSIGN TO GLFEED
                  ORGANIZATION IS SEQUENTIAL
                  FILE STATUS IS WS-GL-STATUS.

       DATA DIVISION.
       FILE SECTION.
       FD  BENPAID.
       01  BENEFIT-PAID-REC.
           05  BP-KEY.
              10  BP-SSN              PIC X(09).
              10  BP-PAY-DT           PIC 9(08).
              10  BP-SEQ              PIC 9(04).
           05  BP-GROSS               PIC S9(09)V99 COMP-3.
           05  BP-FED-WH              PIC S9(09)V99 COMP-3.
           05  BP-STATE-WH            PIC S9(09)V99 COMP-3.
           05  BP-NET                 PIC S9(09)V99 COMP-3.
           05  BP-FILLER              PIC X(60).
       FD  PENSACT RECORDING MODE IS F.
       01  PENSACT-REC.
           05  PA-VAL-DT              PIC 9(08).
           05  PA-SERVICE-COST        PIC S9(13)V99 COMP-3.
           05  PA-INTEREST-COST       PIC S9(13)V99 COMP-3.
           05  PA-EXPECTED-RETURN     PIC S9(13)V99 COMP-3.
           05  PA-AMORT-PSC           PIC S9(13)V99 COMP-3.
           05  PA-AMORT-LOSS          PIC S9(13)V99 COMP-3.
           05  PA-FILLER              PIC X(80).
       FD  GLFEED  RECORDING MODE IS F.
           COPY GLPOST.

       WORKING-STORAGE SECTION.
       01  WS-BP-STATUS               PIC XX VALUE '00'.
       01  WS-PA-STATUS               PIC XX VALUE '00'.
       01  WS-GL-STATUS               PIC XX VALUE '00'.

       01  WS-EOF.
           05  WS-BP-EOF              PIC X VALUE 'N'.
              88 WS-BP-AT-EOF         VALUE 'Y'.
           05  WS-PA-EOF              PIC X VALUE 'N'.
              88 WS-PA-AT-EOF         VALUE 'Y'.

       01  WS-ACCOUNTS.
           05  WS-CO                   PIC X(04) VALUE 'PEN1'.
           05  WS-ACT-EXP              PIC X(10) VALUE '6100PEXP  '.
           05  WS-ACT-PBO              PIC X(10) VALUE '2200PBO   '.
           05  WS-ACT-ASSETS           PIC X(10) VALUE '1300PASS  '.
           05  WS-ACT-CASH             PIC X(10) VALUE '1100CASH  '.
           05  WS-ACT-WHFED            PIC X(10) VALUE '2110WHFED '.
           05  WS-ACT-WHST             PIC X(10) VALUE '2120WHST  '.

       01  WS-BATCH                    PIC X(10) VALUE 'PENSGL0001'.
       01  WS-RUN-DT                   PIC 9(08).

       COPY RETCODES.

       PROCEDURE DIVISION.
       MAIN-PARA.
           ACCEPT WS-RUN-DT FROM DATE YYYYMMDD
           OPEN INPUT  BENPAID PENSACT
                OUTPUT GLFEED

           PERFORM POST-ACTUARIAL
           PERFORM POST-PAYMENTS

           CLOSE BENPAID PENSACT GLFEED
           GOBACK
           .

       POST-ACTUARIAL.
           READ PENSACT
              AT END SET WS-PA-AT-EOF TO TRUE
                     EXIT PARAGRAPH
           END-READ

      *    Service cost: DR expense / CR PBO
           PERFORM PREP-COMMON
           MOVE WS-ACT-EXP TO GL-ACCOUNT
           MOVE 'DR'       TO GL-DR-CR
           MOVE PA-SERVICE-COST TO GL-AMOUNT
           MOVE 'SVC COST'      TO GL-DESC
           WRITE GL-POSTING-RECORD
           MOVE WS-ACT-PBO TO GL-ACCOUNT
           MOVE 'CR'       TO GL-DR-CR
           WRITE GL-POSTING-RECORD

      *    Interest cost: DR expense / CR PBO
           PERFORM PREP-COMMON
           MOVE WS-ACT-EXP TO GL-ACCOUNT
           MOVE 'DR'       TO GL-DR-CR
           MOVE PA-INTEREST-COST TO GL-AMOUNT
           MOVE 'INT COST'       TO GL-DESC
           WRITE GL-POSTING-RECORD
           MOVE WS-ACT-PBO TO GL-ACCOUNT
           MOVE 'CR'       TO GL-DR-CR
           WRITE GL-POSTING-RECORD

      *    Expected return on plan assets (income).
           PERFORM PREP-COMMON
           MOVE WS-ACT-EXP    TO GL-ACCOUNT
           MOVE 'DR'          TO GL-DR-CR
           MOVE PA-EXPECTED-RETURN TO GL-AMOUNT
           MOVE 'EXP RET'     TO GL-DESC
           WRITE GL-POSTING-RECORD
           MOVE WS-ACT-ASSETS TO GL-ACCOUNT
           MOVE 'CR'          TO GL-DR-CR
           WRITE GL-POSTING-RECORD
           .

       POST-PAYMENTS.
           PERFORM UNTIL WS-BP-AT-EOF
              READ BENPAID NEXT
                 AT END SET WS-BP-AT-EOF TO TRUE
                 NOT AT END
                    PERFORM POST-ONE-PAYMENT
              END-READ
           END-PERFORM
           .

       POST-ONE-PAYMENT.
           PERFORM PREP-COMMON
           MOVE BP-SSN     TO GL-SRC-REF
           MOVE WS-ACT-PBO TO GL-ACCOUNT
           MOVE 'DR'       TO GL-DR-CR
           MOVE BP-GROSS   TO GL-AMOUNT
           MOVE 'BEN PAY'  TO GL-DESC
           WRITE GL-POSTING-RECORD

           MOVE WS-ACT-CASH TO GL-ACCOUNT
           MOVE 'CR'        TO GL-DR-CR
           MOVE BP-NET      TO GL-AMOUNT
           WRITE GL-POSTING-RECORD

           IF BP-FED-WH > 0
              MOVE WS-ACT-WHFED TO GL-ACCOUNT
              MOVE 'CR'         TO GL-DR-CR
              MOVE BP-FED-WH    TO GL-AMOUNT
              WRITE GL-POSTING-RECORD
           END-IF
           IF BP-STATE-WH > 0
              MOVE WS-ACT-WHST  TO GL-ACCOUNT
              MOVE 'CR'         TO GL-DR-CR
              MOVE BP-STATE-WH  TO GL-AMOUNT
              WRITE GL-POSTING-RECORD
           END-IF
           .

       PREP-COMMON.
           MOVE WS-BATCH TO GL-BATCH-ID
           MOVE WS-RUN-DT TO GL-EFF-DT
           MOVE WS-CO     TO GL-COMPANY
           MOVE SPACES    TO GL-COST-CENTER
           MOVE 'USD'     TO GL-CURRENCY
           MOVE 'PENSGL  ' TO GL-SRC-MODULE
           MOVE SPACES    TO GL-SRC-REF
           MOVE SPACES    TO GL-DESC
           .
