      ******************************************************************
      * MORTABL - Mortality table q_x (PRI-2012 base + MP-2021 proj).   *
      * KSDS key = MT-TABLE-ID + MT-SEX + MT-AGE.                       *
      * q_x stored as decimal probability of death within next year.    *
      ******************************************************************
       01  MORT-TABLE-RECORD.
           05  MT-KEY.
               10  MT-TABLE-ID         PIC X(08).
               10  MT-SEX              PIC X(01).
               10  MT-AGE              PIC 9(03).
           05  MT-QX                   PIC S9V9(09)  COMP-3.
           05  MT-LX                   PIC S9(09)    COMP-3.
      *    Number living at age x (radix 1,000,000 at age 0).
           05  MT-FILLER               PIC X(20).
