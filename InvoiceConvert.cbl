
       >>SOURCE FORMAT IS FREE
       IDENTIFICATION DIVISION.
       PROGRAM-ID. InvoiceConvert.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.

       SELECT Invoice-Input
        ASSIGN TO "InvoiceInput.dat"
        ORGANIZATION IS LINE SEQUENTIAL
        FILE STATUS IS WS-INPUT-STATUS.

       SELECT Invoice-Indexed
        ASSIGN TO "INVOICE.DAT"
        ORGANIZATION IS INDEXED
        ACCESS MODE IS SEQUENTIAL
        RECORD KEY IS Order-Number
        ALTERNATE RECORD KEY IS Invoice-Customer-Number
            WITH DUPLICATES
        FILE STATUS IS WS-INDEX-STATUS.

       DATA DIVISION.
       FILE SECTION.

       FD Invoice-Input.
        01 Invoice-Input-Record.
           05 Input-Order-Number    PIC 9(7).
           05 Input-Customer-Number PIC 9(6).
           05 Input-Invoice-Amount  PIC 9(4)V99.

       FD Invoice-Indexed.
       01 Invoice-Record.
           05 Order-Number          PIC 9(7).
           05 Invoice-Customer-Number PIC 9(6).
           05 Invoice-Amount        PIC 9(5)V99.

       WORKING-STORAGE SECTION.

       01 WS-INPUT-STATUS PIC XX.
       01 WS-INDEX-STATUS PIC XX.

       PROCEDURE DIVISION.

       MAIN-PROCEDURE.

       OPEN INPUT Invoice-Input

       IF WS-INPUT-STATUS NOT = "00"
        DISPLAY "ERROR OPENING INVOICE INPUT: "
            WS-INPUT-STATUS
        STOP RUN
       END-IF

       OPEN OUTPUT Invoice-Indexed

       IF WS-INDEX-STATUS NOT = "00"
        DISPLAY "ERROR OPENING INVOICE INDEXED FILE: "
            WS-INDEX-STATUS
        CLOSE Invoice-Input
        STOP RUN
       END-IF

       PERFORM UNTIL WS-INPUT-STATUS = "10"

        READ Invoice-Input
            AT END
                CONTINUE
            NOT AT END

                MOVE Input-Order-Number
                    TO Order-Number

                MOVE Input-Customer-Number
                    TO Invoice-Customer-Number

                MOVE Input-Invoice-Amount
                    TO Invoice-Amount

                WRITE Invoice-Record

                IF WS-INDEX-STATUS NOT = "00"
                    DISPLAY "ERROR WRITING INVOICE: "
                        WS-INDEX-STATUS
                END-IF

        END-READ

           END-PERFORM

           CLOSE Invoice-Input
           CLOSE Invoice-Indexed

           DISPLAY "INVOICE INDEXED FILE CREATED"

       STOP RUN.
