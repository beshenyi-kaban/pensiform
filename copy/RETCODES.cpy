      ******************************************************************
      * RETCODES - Common return / reason codes.                        *
      ******************************************************************
       01  WS-RETURN-CODES.
           05  RC-OK                   PIC S9(04) COMP VALUE +0.
           05  RC-WARN                 PIC S9(04) COMP VALUE +4.
           05  RC-NOT-FOUND            PIC S9(04) COMP VALUE +8.
           05  RC-DATA-ERROR           PIC S9(04) COMP VALUE +12.
           05  RC-FATAL                PIC S9(04) COMP VALUE +16.

       01  WS-REASON.
           05  RSN-OK                  PIC X(04) VALUE '0000'.
           05  RSN-NO-PARTICIPANT      PIC X(04) VALUE 'P001'.
           05  RSN-NO-RATE             PIC X(04) VALUE 'R001'.
           05  RSN-NO-MORT             PIC X(04) VALUE 'M001'.
           05  RSN-PRE-NRD             PIC X(04) VALUE 'A010'.
           05  RSN-NEG-BEN             PIC X(04) VALUE 'A020'.
           05  RSN-415-EXCEEDED        PIC X(04) VALUE 'A030'.
           05  RSN-NOT-VESTED          PIC X(04) VALUE 'V001'.
           05  RSN-QDRO-OVERPCT        PIC X(04) VALUE 'Q001'.
