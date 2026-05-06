      ******************************************************************
      * GLPOST - GL feed record. QSAM, LRECL=200 RECFM=FB.              *
      ******************************************************************
       01  GL-POSTING-RECORD.
           05  GL-BATCH-ID             PIC X(10).
           05  GL-EFF-DT               PIC 9(08).
           05  GL-COMPANY              PIC X(04).
           05  GL-ACCOUNT              PIC X(10).
           05  GL-COST-CENTER          PIC X(06).
           05  GL-DR-CR                PIC X(02).
               88  GL-DEBIT            VALUE 'DR'.
               88  GL-CREDIT           VALUE 'CR'.
           05  GL-AMOUNT               PIC S9(13)V99 COMP-3.
           05  GL-CURRENCY             PIC X(03).
           05  GL-SRC-MODULE           PIC X(08).
           05  GL-SRC-REF              PIC X(20).
           05  GL-DESC                 PIC X(40).
           05  GL-FILLER               PIC X(80).
