>>SOURCE FORMAT IS FREE
IDENTIFICATION DIVISION.
PROGRAM-ID. AromaInvoicesRpt.

ENVIRONMENT DIVISION.
INPUT-OUTPUT SECTION.
FILE-CONTROL.

    SELECT Customer-File
        ASSIGN TO "CUSTOMER.DAT"
        ORGANIZATION IS INDEXED
        ACCESS MODE IS DYNAMIC
        RECORD KEY IS Customer-Number
        ALTERNATE RECORD KEY IS Customer-Name
            WITH DUPLICATES
        ALTERNATE RECORD KEY IS Customer-Country
            WITH DUPLICATES
        FILE STATUS IS WS-CUST-STATUS.

    SELECT Invoice-File
        ASSIGN TO "INVOICE.DAT"
        ORGANIZATION IS INDEXED
        ACCESS MODE IS DYNAMIC
        RECORD KEY IS Order-Number
        ALTERNATE RECORD KEY IS Invoice-Customer-Number
            WITH DUPLICATES
        FILE STATUS IS WS-INV-STATUS.

    SELECT Report-File
        ASSIGN TO "AromaReport.txt"
        ORGANIZATION IS LINE SEQUENTIAL
        FILE STATUS IS WS-REPORT-STATUS.

DATA DIVISION.
FILE SECTION.

FD Customer-File.
01 Customer-Record.
   05 Customer-Number          PIC 9(6).
   05 Customer-Name            PIC X(25).
   05 Customer-Address         PIC X(40).
   05 Customer-Country         PIC X(15).
   05 Customer-Balance         PIC 9(5)V99.
   05 Date-Of-Last-Order       PIC 9(8).

FD Invoice-File.
01 Invoice-Record.
   05 Order-Number             PIC 9(7).
   05 Invoice-Customer-Number  PIC 9(6).
   05 Invoice-Amount            PIC 9(5)V99.

FD Report-File
    REPORT IS Outstanding-Report.

WORKING-STORAGE SECTION.

01 WS-CUST-STATUS              PIC XX.
01 WS-INV-STATUS               PIC XX.
01 WS-REPORT-STATUS            PIC XX.

01 WS-END-CUSTOMER             PIC X VALUE "N".
01 WS-END-INVOICE              PIC X VALUE "N".

01 WS-CURRENT-CUSTOMER         PIC 9(6) VALUE ZERO.
01 WS-CURRENT-NAME             PIC X(25) VALUE SPACES.

01 WS-TOTAL-OUTSTANDING        PIC 9(9)V99 VALUE ZERO.

REPORT SECTION.

RD Outstanding-Report
    PAGE LIMIT IS 60 LINES
    HEADING 1
    FIRST DETAIL 10
    LAST DETAIL 49
    FOOTING 60
    CONTROL IS WS-CURRENT-NAME.

01 PAGE-HEADING TYPE PAGE HEADING.
   05 LINE NUMBER IS 1.
      10 COLUMN 1 PIC X(25)
         VALUE "PROGRAMMER : SAI KUMAR".
      10 COLUMN 100 PIC X(7)
         VALUE "PAGE : ".

   05 LINE NUMBER IS 3.
      10 COLUMN 35 PIC X(30)
         VALUE "OUTSTANDING INVOICES REPORT".

   05 LINE NUMBER IS 8.
      10 COLUMN 1 PIC X(25)
         VALUE "CUSTOMER NAME".
      10 COLUMN 28 PIC X(10)
         VALUE "CUST NO.".
      10 COLUMN 43 PIC X(10)
         VALUE "ORDER NO.".
      10 COLUMN 56 PIC X(10)
         VALUE "AMOUNT".

01 CUSTOMER-DETAIL TYPE DETAIL.
   05 LINE NUMBER IS PLUS 1.
      10 COLUMN 1 PIC X(25)
         SOURCE Customer-Name.
      10 COLUMN 28 PIC 9(6)
         SOURCE Customer-Number.
      10 COLUMN 43 PIC 9(7)
         SOURCE Order-Number.
      10 COLUMN 56 PIC Z,ZZZ,ZZ9.99
         SOURCE Invoice-Amount.

01 CUSTOMER-BALANCE-FOOTING
   TYPE CONTROL FOOTING WS-CURRENT-NAME.
   05 LINE NUMBER IS PLUS 1.
      10 COLUMN 43 PIC X(18)
         VALUE "CUSTOMER BALANCE :".
      10 COLUMN 62 PIC Z,ZZZ,ZZ9.99
         SOURCE Customer-Balance.

01 REPORT-FOOTING TYPE REPORT FOOTING.
   05 LINE NUMBER IS PLUS 2.
      10 COLUMN 43 PIC X(27)
         VALUE "TOTAL AMOUNT OUTSTANDING :".
      10 COLUMN 72 PIC Z,ZZZ,ZZ9.99
         SOURCE WS-TOTAL-OUTSTANDING.

   05 LINE NUMBER IS PLUS 3.
      10 COLUMN 43 PIC X(22)
         VALUE "*** END OF REPORT ***".

PROCEDURE DIVISION.

MAIN-PROCEDURE.

    OPEN INPUT Customer-File
    IF WS-CUST-STATUS NOT = "00"
        DISPLAY "ERROR OPENING CUSTOMER FILE: "
            WS-CUST-STATUS
        STOP RUN
    END-IF

    OPEN INPUT Invoice-File
    IF WS-INV-STATUS NOT = "00"
        DISPLAY "ERROR OPENING INVOICE FILE: "
            WS-INV-STATUS
        CLOSE Customer-File
        STOP RUN
    END-IF

    OPEN OUTPUT Report-File
    IF WS-REPORT-STATUS NOT = "00"
        DISPLAY "ERROR OPENING REPORT FILE: "
            WS-REPORT-STATUS
        CLOSE Customer-File
        CLOSE Invoice-File
        STOP RUN
    END-IF

    INITIATE Outstanding-Report

    MOVE "N" TO WS-END-CUSTOMER

    START Customer-File
        KEY IS NOT LESS THAN Customer-Name
        INVALID KEY
            MOVE "Y" TO WS-END-CUSTOMER
    END-START

    PERFORM UNTIL WS-END-CUSTOMER = "Y"

        READ Customer-File NEXT RECORD
            AT END
                MOVE "Y" TO WS-END-CUSTOMER
            NOT AT END
                PERFORM PROCESS-CUSTOMER
        END-READ

    END-PERFORM

    TERMINATE Outstanding-Report

    CLOSE Report-File
    CLOSE Customer-File
    CLOSE Invoice-File

    STOP RUN.

PROCESS-CUSTOMER.

    MOVE Customer-Number TO WS-CURRENT-CUSTOMER
    MOVE Customer-Name TO WS-CURRENT-NAME

    MOVE "N" TO WS-END-INVOICE

    START Invoice-File
        KEY IS NOT LESS THAN Invoice-Customer-Number
        INVALID KEY
            MOVE "Y" TO WS-END-INVOICE
    END-START

    PERFORM UNTIL WS-END-INVOICE = "Y"

        READ Invoice-File NEXT RECORD
            AT END
                MOVE "Y" TO WS-END-INVOICE
            NOT AT END
                IF Invoice-Customer-Number
                    = WS-CURRENT-CUSTOMER
                    ADD Invoice-Amount
                        TO WS-TOTAL-OUTSTANDING
                    GENERATE CUSTOMER-DETAIL
                ELSE
                    MOVE "Y" TO WS-END-INVOICE
                END-IF
        END-READ

    END-PERFORM.