      ******************************************************************
      * RATETBL - IRS §417(e)(3) segment rates (lookback month).        *
      * KSDS key = RT-EFF-YYYYMM.                                       *
      ******************************************************************
       01  RATE-TABLE-RECORD.
           05  RT-EFF-YYYYMM           PIC 9(06).
           05  RT-SEG1                 PIC S9(03)V9(06) COMP-3.
      *    Segment 1: years 1-5  (annual effective rate, decimal).
           05  RT-SEG2                 PIC S9(03)V9(06) COMP-3.
      *    Segment 2: years 6-20.
           05  RT-SEG3                 PIC S9(03)V9(06) COMP-3.
      *    Segment 3: years 21+.
           05  RT-30YR-TREAS           PIC S9(03)V9(06) COMP-3.
      *    Retained for grandfathered §417(e) calcs (pre-PPA).
           05  RT-PBGC-VRP-RATE        PIC S9(03)V9(06) COMP-3.
      *    PBGC variable-rate premium discount rate (alt method).
           05  RT-FILLER               PIC X(40).
