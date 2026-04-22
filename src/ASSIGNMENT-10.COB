       IDENTIFICATION DIVISION.
       PROGRAM-ID. ASSIGNMENT-10.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT BANK-FILE ASSIGN TO "data/BANKS.txt"
               ORGANIZATION IS LINE SEQUENTIAL.
           SELECT TRANSACTION-FILE ASSIGN TO "data/TRANSACTIONS.txt"
               ORGANIZATION IS LINE SEQUENTIAL.
           SELECT STATEMENTS-FILE ASSIGN TO "docs/BANK-STATEMENTS.txt"
               ORGANIZATION IS LINE SEQUENTIAL.


       DATA DIVISION.
       FILE SECTION.
       FD  BANK-FILE.
       01  BANK-RECORD.
           COPY BANK.
       FD  TRANSACTION-FILE.
       01  TRANS-RECORD.
           COPY TRANSACT.
       FD  STATEMENTS-FILE.
       01  STMNT-RECORD             PIC U(120)  VALUE SPACES.

       WORKING-STORAGE SECTION.
       01  BANKS.
           05  BANK-COUNT           PIC 999    VALUE ZEROES.
           05  BANK-INFO OCCURS 1 TO 999 TIMES
                   DEPENDING ON BANK-COUNT
                   INDEXED BY BANK-INDEX.
               COPY BANK.

       01  TRANSACTIONS.
           05  CUST-MAX            PIC 9(5)    VALUE ZEROES.
           05  CUSTOMER OCCURS 1 TO 10000 TIMES
                   DEPENDING ON CUST-MAX
                   INDEXED BY CUST-IX.
               06  TRANS-COUNT      PIC 9(3)    VALUE ZEROES.
               06  TRANSACTION OCCURS 100 TIMES.
                   COPY TRANSACT.

       77  USD-CONVERSION-RATE      PIC 9V99    VALUE 6.80.
       77  EUR-CONVERSION-RATE      PIC 9V99    VALUE 7.50.
       77  RECIPIENT-INDENT         PIC X(20)   VALUE SPACES.
       77  BUBBLE-IX                PIC 999     VALUE ZEROES.

       01  CURRENT-INFO.
           COPY A10-BOOK.

       01  CPR-FOUND                PIC X       VALUE "N".
           88  FOUND                            VALUE "Y".
       01  EOF-SWITCH               PIC X       VALUE "N".
           88  EOF                              VALUE "Y".


       PROCEDURE DIVISION.
       MAIN-PROCEDURE.
           PERFORM READ-BANKS
           PERFORM READ-TRANSACTIONS
           OPEN OUTPUT STATEMENTS-FILE
           PERFORM PRINT-STATEMENT VARYING CUST-IX FROM 1 BY 1
                   UNTIL CUST-IX > CUST-MAX
           CLOSE STATEMENTS-FILE
           STOP RUN.

       READ-BANKS.
           DISPLAY "Banks going in!"
           MOVE "N" TO EOF-SWITCH
           OPEN INPUT BANK-FILE
           PERFORM UNTIL EOF
           READ BANK-FILE
               AT END
                   MOVE "Y" TO EOF-SWITCH
               NOT AT END
                   ADD 1 TO BANK-COUNT
                   MOVE BANK-RECORD TO BANK-INFO(BANK-COUNT)
           END-READ
           END-PERFORM
           DISPLAY "Read " BANK-COUNT " banks."
           CLOSE BANK-FILE
           EXIT.

       READ-TRANSACTIONS.
           DISPLAY "Transactions incoming!"
           OPEN INPUT TRANSACTION-FILE
           COPY READINTO REPLACING
               ==:IN-FILE:== BY TRANSACTION-FILE
               ==:IN-RECORD:== BY TRANS-RECORD
               ==:KEY-VAR:== BY TRANS-CPR
               ==:MATCH-VAR:== BY CPR-FOUND
               ==:MATCH-88:== BY FOUND
               ==:ABSOLUTE-MAX:== BY 10000
               ==:OUTER-MAX:== BY CUST-MAX
               ==:OUTER-IX:== BY CUST-IX
               ==:CURRENT-KEY:== BY CURRENT-CPR
               ==:OUTER-TABLE:== BY CUSTOMER
               ==:INNER-TABLE:== BY TRANSACTION
               ==:INNER-COUNT:== BY TRANS-COUNT
               ==:INNER-MAX:== BY 100
               ==CURRENT-IX== BY CURRENT-INDEX.
           CLOSE TRANSACTION-FILE
           DISPLAY "Read " CUST-MAX " customers."
           MOVE SPACES TO CURRENT-CPR
           EXIT.

       WRITE-LINE-OUT.
           WRITE STMNT-RECORD
           INITIALIZE STMNT-RECORD
           EXIT.

       WRITE-TRANSACTION.
           INITIALIZE CURRENT-AMOUNT CURRENT-TYPE CURRENT-AMOUNT-DKK
                   DKK-STRING AMOUNT-STRING

           MOVE FUNCTION TRIM(TRANS-AMOUNT
               OF TRANSACTION(CUST-IX, CURRENT-INDEX))
                   TO CURRENT-AMOUNT
           MOVE CURRENT-AMOUNT TO PRETTY-NUMBER
           MOVE TRANS-TIMESTAMP
                   OF TRANSACTION(CUST-IX, CURRENT-INDEX)
                   TO CURRENT-TIMESTAMP
           INSPECT CURRENT-TIMESTAMP REPLACING ALL '.' BY ':'
           MOVE TRANS-TYPE
                   OF TRANSACTION(CUST-IX, CURRENT-INDEX)
                   TO CURRENT-TYPE
           IF TRANS-CURRENCY
                   OF TRANSACTION(CUST-IX, CURRENT-INDEX) = "USD"
               MULTIPLY USD-CONVERSION-RATE BY CURRENT-AMOUNT
           ELSE
               IF TRANS-CURRENCY
                       OF TRANSACTION(CUST-IX, CURRENT-INDEX) = "EUR"
                   MULTIPLY EUR-CONVERSION-RATE BY CURRENT-AMOUNT
               END-IF
           END-IF
           IF FUNCTION TRIM(CURRENT-TYPE) = "Indbetaling"
               MOVE "Deposit" TO CURRENT-TYPE
           ELSE
               IF FUNCTION TRIM(CURRENT-TYPE) = "Udbetaling"
                   MOVE "Withdrawal" TO CURRENT-TYPE
               ELSE
                   MOVE "Direct Transfer" TO CURRENT-TYPE
               END-IF
           END-IF
           IF CURRENT-AMOUNT > 0
               ADD CURRENT-AMOUNT TO CURRENT-INBOUND
           ELSE
               ADD CURRENT-AMOUNT TO CURRENT-OUTBOUND
           END-IF
           MOVE CURRENT-AMOUNT TO CURRENT-AMOUNT-DKK
           MOVE FUNCTION TRIM(CURRENT-AMOUNT-DKK) TO DKK-STRING
           STRING FUNCTION TRIM(PRETTY-NUMBER) " "
               TRANS-CURRENCY OF TRANSACTION(CUST-IX, CURRENT-INDEX)
               DELIMITED BY SIZE INTO AMOUNT-STRING

           STRING "| " CURRENT-TIMESTAMP(1:10)
               " |  " CURRENT-TIMESTAMP(12:8)
               "  |  " CURRENT-TYPE
               " | " DKK-STRING
               " | " AMOUNT-STRING
               " | " TRANS-STORE OF TRANSACTION(CUST-IX, CURRENT-INDEX)
               "|" DELIMITED BY SIZE INTO STMNT-RECORD
           PERFORM WRITE-LINE-OUT
           EXIT.

       SORT-TRANSACTIONS.
           COPY BB-SORT REPLACING
               ==:IX-OUTER:== BY ==CURRENT-INDEX==
               ==:IX-INNER:== BY ==BUBBLE-IX==
               ==:TABLE-NAME:(== BY ==TRANSACTION(CUST-IX, ==
               ==:TABLE-NAME:== BY ==TRANSACTION==
               ==:SORT-FIELD:== BY ==TRANS-TIMESTAMP==
               ==:TABLE-MAX:== BY ==TRANS-COUNT(CUST-IX)==
               ==TEMP-ENTRY== BY ==TRANS-RECORD==.
           EXIT.

       PRINT-STATEMENT.
           INITIALIZE BALANCE CURRENT-INBOUND CURRENT-OUTBOUND
                   CURRENT-BANK
           MOVE TRANS-BANK-CODE OF TRANSACTION(CUST-IX, 1)
               TO CURRENT-BANK
           MOVE 50000.00 TO BALANCE
           MOVE "====================================" TO STMNT-RECORD
           PERFORM WRITE-LINE-OUT.
           STRING "Customer: " FUNCTION TRIM(
                   TRANS-NAME IN TRANSACTION(CUST-IX 1))
               DELIMITED BY SIZE INTO STMNT-RECORD
           PERFORM WRITE-LINE-OUT
           STRING "Address: " FUNCTION TRIM(
                   TRANS-ADDRESS IN TRANSACTION(CUST-IX 1))
               DELIMITED BY SIZE INTO STMNT-RECORD
           PERFORM WRITE-LINE-OUT
           PERFORM WRITE-LINE-OUT
           STRING RECIPIENT-INDENT "Bank: "
               BANK-NAME IN BANK-INFO(CURRENT-BANK)
               DELIMITED BY SIZE INTO STMNT-RECORD
           PERFORM WRITE-LINE-OUT
           STRING RECIPIENT-INDENT "Bank Address: " FUNCTION TRIM(
                   BANK-ADDRESS IN BANK-INFO(CURRENT-BANK))
               DELIMITED BY SIZE INTO STMNT-RECORD
           PERFORM WRITE-LINE-OUT
           STRING RECIPIENT-INDENT "Phone Number: " FUNCTION TRIM(
                   BANK-PHONE IN BANK-INFO(CURRENT-BANK))
               DELIMITED BY SIZE INTO STMNT-RECORD
           PERFORM WRITE-LINE-OUT
           STRING RECIPIENT-INDENT "Email Address: "
               FUNCTION TRIM(BANK-EMAIL IN BANK-INFO(CURRENT-BANK))
               DELIMITED BY SIZE INTO STMNT-RECORD
           PERFORM WRITE-LINE-OUT
           PERFORM WRITE-LINE-OUT
           PERFORM WRITE-LINE-OUT.
           STRING "Account statement for account number: "
               FUNCTION TRIM(TRANS-ACCT-ID
                   IN TRANSACTION(CUST-IX 1))
               DELIMITED BY SIZE INTO STMNT-RECORD
           PERFORM WRITE-LINE-OUT.
           STRING
               "|    Date    |    Time    | Transaction Type |"
               "   Amount (DKK)   | Amount (Currency) |"
               "     Store name      |"
               DELIMITED BY SIZE INTO STMNT-RECORD
           PERFORM WRITE-LINE-OUT
           STRING
               "|------------|------------|------------------|"
               "------------------|-------------------|"
               "---------------------|"
               DELIMITED BY SIZE INTO STMNT-RECORD.
           PERFORM WRITE-LINE-OUT.
           *> In-place bubble sort of transactions
           PERFORM SORT-TRANSACTIONS
           PERFORM WRITE-TRANSACTION VARYING CURRENT-INDEX FROM 1 BY 1
                   UNTIL CURRENT-INDEX > TRANS-COUNT(CUST-IX)
           STRING
               "|------------|------------|------------------|"
               "------------------|-------------------|"
               "---------------------|"
               DELIMITED BY SIZE INTO STMNT-RECORD.
           PERFORM WRITE-LINE-OUT.
           ADD CURRENT-INBOUND TO BALANCE
           ADD CURRENT-OUTBOUND TO BALANCE
           MOVE CURRENT-INBOUND TO PRETTY-NUMBER
           STRING "Total inbound (DKK): " FUNCTION TRIM(PRETTY-NUMBER)
               DELIMITED BY SIZE INTO STMNT-RECORD
           PERFORM WRITE-LINE-OUT
           MOVE CURRENT-OUTBOUND TO PRETTY-NUMBER
           STRING "Total outbound (DKK): "FUNCTION TRIM(PRETTY-NUMBER)
               DELIMITED BY SIZE INTO STMNT-RECORD
           PERFORM WRITE-LINE-OUT
           MOVE BALANCE TO PRETTY-NUMBER
           STRING "Balance (DKK): " FUNCTION TRIM(PRETTY-NUMBER)
               DELIMITED BY SIZE INTO STMNT-RECORD
           PERFORM WRITE-LINE-OUT
           PERFORM WRITE-LINE-OUT
           MOVE "Kind regards," TO STMNT-RECORD
           PERFORM WRITE-LINE-OUT
           MOVE FUNCTION TRIM(BANK-NAME IN BANK-INFO(CURRENT-BANK))
               TO STMNT-RECORD
           PERFORM WRITE-LINE-OUT.
           EXIT.
