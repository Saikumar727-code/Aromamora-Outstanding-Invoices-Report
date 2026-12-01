
       >>SOURCE FORMAT IS FREE
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CustomerConvert.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.

       SELECT Customer-Input
        ASSIGN TO "CustomerInput.dat"
        ORGANIZATION IS LINE SEQUENTIAL
        FILE STATUS IS WS-INPUT-STATUS.

       SELECT Customer-Indexed
        ASSIGN TO "CUSTOMER.DAT"
        ORGANIZATION IS INDEXED
        ACCESS MODE IS SEQUENTIAL
        RECORD KEY IS Customer-Number
        ALTERNATE RECORD KEY IS Customer-Name
            WITH DUPLICATES
        ALTERNATE RECORD KEY IS Customer-Country
            WITH DUPLICATES
        FILE STATUS IS WS-INDEX-STATUS.

       DATA DIVISION.
       FILE SECTION.

       FD Customer-Input.
       01 Customer-Input-Record.
       05 Input-Customer-Number PIC 9(6).
       05 Input-Customer-Name   PIC X(25).
       05 Input-Customer-Address PIC X(40).
       05 Input-Customer-Country PIC X(15).
       05 Input-Customer-Balance PIC 9(7).
       05 Input-Last-Order-Date  PIC 9(8).

       FD Customer-Indexed.
       01 Customer-Record.
       05 Customer-Number       PIC 9(6).
       05 Customer-Name         PIC X(25).
       05 Customer-Address      PIC X(40).
       05 Customer-Country      PIC X(15).
       05 Customer-Balance      PIC 9(5)V99.
       05 Date-Of-Last-Order    PIC 9(8).

       WORKING-STORAGE SECTION.

       01 WS-INPUT-STATUS PIC XX.
       01 WS-INDEX-STATUS PIC XX.

       PROCEDURE DIVISION.

       MAIN-PROCEDURE.

       OPEN INPUT Customer-Input

           IF WS-INPUT-STATUS NOT = "00"
           DISPLAY "ERROR OPENING CUSTOMER INPUT: "
            WS-INPUT-STATUS
           STOP RUN
       END-IF

       OPEN OUTPUT Customer-Indexed

           IF WS-INDEX-STATUS NOT = "00"
        DISPLAY "ERROR OPENING CUSTOMER INDEXED FILE: "
            WS-INDEX-STATUS
        CLOSE Customer-Input
        STOP RUN
         END-IF

           PERFORM UNTIL WS-INPUT-STATUS = "10"

        READ Customer-Input
            AT END
                CONTINUE
            NOT AT END
                MOVE Input-Customer-Number
                    TO Customer-Number

                MOVE Input-Customer-Name
                    TO Customer-Name

                MOVE Input-Customer-Address
                    TO Customer-Address

                MOVE Input-Customer-Country
                    TO Customer-Country

                MOVE Input-Customer-Balance
                    TO Customer-Balance

                MOVE Input-Last-Order-Date
                    TO Date-Of-Last-Order

                WRITE Customer-Record

                IF WS-INDEX-STATUS NOT = "00"
                    DISPLAY "ERROR WRITING CUSTOMER: "
                        WS-INDEX-STATUS
                END-IF
        END-READ

           END-PERFORM

           CLOSE Customer-Input
           CLOSE Customer-Indexed

           DISPLAY "CUSTOMER INDEXED FILE CREATED"

       STOP RUN.
