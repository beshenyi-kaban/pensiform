      ******************************************************************
      * PARTMAST - Participant master record (KSDS, key=PM-SSN)        *
      * LRECL=512 RECFM=FB                                              *
      ******************************************************************
       01  PARTICIPANT-MASTER.
           05  PM-SSN                  PIC X(09).
           05  PM-NAME.
               10  PM-LAST             PIC X(20).
               10  PM-FIRST            PIC X(15).
               10  PM-MI               PIC X(01).
           05  PM-DOB                  PIC 9(08).
      *    Birth date in CCYYMMDD; pivot 1929 used elsewhere when only
      *    YYMMDD supplied by upstream feed.
           05  PM-SEX                  PIC X(01).
               88  PM-MALE             VALUE 'M'.
               88  PM-FEMALE           VALUE 'F'.
               88  PM-UNSPEC           VALUE 'U' 'X' SPACE.
           05  PM-HIRE-DT              PIC 9(08).
           05  PM-TERM-DT              PIC 9(08).
           05  PM-REHIRE-DT            PIC 9(08).
           05  PM-PLAN-ENTRY-DT        PIC 9(08).
           05  PM-NRD                  PIC 9(08).
      *    Normal Retirement Date - age 65 / 5th anniv of participation.
           05  PM-STATUS               PIC X(01).
               88  PM-ACTIVE           VALUE 'A'.
               88  PM-TERM-VESTED      VALUE 'T' 'V'.
               88  PM-RETIRED          VALUE 'R'.
               88  PM-DECEASED         VALUE 'D'.
               88  PM-QDRO-AP          VALUE 'Q'.
           05  PM-CREDITED-SVC         PIC S9(03)V9(04) COMP-3.
      *    Credited service in years; 1/12 increments per Plan §3.02.
           05  PM-VESTING-SVC          PIC S9(03)V9(04) COMP-3.
           05  PM-FAP-AMOUNT           PIC S9(09)V99    COMP-3.
      *    Final Average Pay; highest 5 consecutive of last 10 yrs.
           05  PM-CASH-BAL             PIC S9(11)V99    COMP-3.
           05  PM-ACCRUED-BEN          PIC S9(07)V99    COMP-3.
      *    Monthly accrued benefit at NRD, single-life form.
           05  PM-OPT-FORM             PIC X(02).
               88  PM-SLA              VALUE 'SL'.
               88  PM-J50              VALUE 'J5'.
               88  PM-J75              VALUE 'J7'.
               88  PM-J100             VALUE 'JT'.
               88  PM-10CC             VALUE 'TC'.
           05  PM-SPOUSE-DOB           PIC 9(08).
           05  PM-COMM-DT              PIC 9(08).
           05  PM-QDRO-FLAG            PIC X(01).
               88  PM-QDRO-PRESENT     VALUE 'Y'.
               88  PM-QDRO-NONE        VALUE 'N' SPACE.
           05  PM-PBGC-VESTED-LIAB     PIC S9(11)V99    COMP-3.
           05  PM-FILLER               PIC X(120).
