      ******************************************************************
      * PAYHIST - Pensionable-earnings history (ESDS, RBA-addressed).   *
      * One record per participant per plan-year. Indexed externally    *
      * by AIX path PAYHIDX (PM-SSN + PH-PLAN-YEAR).                    *
      ******************************************************************
       01  PAY-HISTORY-RECORD.
           05  PH-SSN                  PIC X(09).
           05  PH-PLAN-YEAR            PIC 9(04).
           05  PH-EARNINGS             PIC S9(09)V99 COMP-3.
      *    Pensionable earnings; excludes overtime per Plan §1.36.
           05  PH-415-COMP             PIC S9(09)V99 COMP-3.
      *    §415(c)(3) compensation - includes elective deferrals.
           05  PH-HOURS                PIC S9(05)    COMP-3.
           05  PH-CONTRIB-PCT          PIC S9(03)V9(04) COMP-3.
           05  PH-EXCL-COMP            PIC S9(09)V99 COMP-3.
      *    Compensation excluded due to §401(a)(17) limit.
           05  PH-FILLER               PIC X(40).
