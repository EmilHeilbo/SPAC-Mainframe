       IDENTIFICATION DIVISION.
       PROGRAM-ID. ASSIGNMENT-11.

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
           05  BANK-COUNT           PIC 999       VALUE ZEROES.
           05  BANK-INFO       OCCURS 1 TO 500 TIMES
                               DEPENDING ON BANK-COUNT
                               INDEXED BY BANK-INDEX.
               COPY BANK.

       01  TRANSACTIONS.
           05  CUST-MAX             PIC 9(5)       VALUE ZEROES.
           05  TEMP-CUSTOMER        PIC X(20032).
           05  CUSTOMER        OCCURS 1 TO 10000 TIMES
                               DEPENDING ON CUST-MAX
                               INDEXED BY CUST-IX.
               06  CUST-CPR         PIC X(11)      VALUE SPACES.
               06  CUST-BALANCE     PIC S9(15)V99  VALUE 50000.00.
               06  TRANS-COUNT      PIC 9(3)       VALUE ZEROES.
               06  TRANSACTION OCCURS 100 TIMES    INDEXED BY TRANS-IX.
                   COPY TRANSACT.

       77  USD-RATE                 PIC 9V99       VALUE 6.80.
       77  EUR-RATE                 PIC 9V99       VALUE 7.50.
       77  RECIPIENT-INDENT         PIC X(20)      VALUE SPACES.
       77  BUBBLE-IX                PIC 9(5).

       01  STATISTICS.
           05  MAX-REPORTS          PIC 9(5)       VALUE ZEROES.
           05  TOP-CUSTOMERS   OCCURS 3 TIMES      INDEXED BY IX.
               10  TOP-CUSTOMER     PIC 9(5)       VALUE ZEROES.
           05  TEMP-REPORT          PIC X(80)      VALUE SPACES.
           05  TEMP-TYPE            PIC X(15)      VALUE SPACES.
           05  INBOUND-PRETTY       PIC Z(11)9.99.
           05  OUTBOUND-PRETTY      PIC Z(11)9.99+.
           05  MONTHLY-STATS   OCCURS 1 TO 10000 TIMES
                               DEPENDING ON MAX-REPORTS
                               INDEXED BY REPORT-IX.
               10  STAT-PERIOD      PIC X(7)       VALUE SPACES.      *>YYYY-MM
               10  INBOUND-DKK      PIC S9(15)V99  VALUE ZEROES.
               10  OUTBOUND-DKK     PIC S9(15)V99  VALUE ZEROES.
               10  COUNT-INBOUND    PIC 9(7)       VALUE ZEROES.
               10  COUNT-OUTBOUND   PIC 9(7)       VALUE ZEROES.
               10  COUNT-WITHDRAW   PIC 9(7)       VALUE ZEROES.

       01  STORES.
           05  TOP-STORES     OCCURS 5 TIMES.
               10  TOP-STORE        PIC 9(3)       VALUE ZEROES.
           05  MAX-STORES           PIC 9(6)       VALUE ZEROES.
           05  STORE           OCCURS 1 TO 100 TIMES
                               DEPENDING ON MAX-STORES
                               INDEXED BY STORE-IX.
               10  STORE-NAME       PIC X(20)      VALUE SPACES.
               10  STORE-TX-COUNT   PIC 9(8)       VALUE ZEROES.
               10  TURNOVER         PIC 9(15)V99   VALUE ZEROES.

       01  CURRENT-INFO.
           05  CURRENT-AMOUNT       PIC S9(13)V99  VALUE ZEROES.
           05  CURRENT-CPR          PIC X(15).
           05  CURRENT-IX           PIC 9(5)       VALUE ZEROES.
           05  CURRENT-CURRENCY     PIC X(3).
           05  CURRENT-BALANCE      PIC Z(14)9.99+.

       01  INSTANCE-FOUND           PIC X       VALUE "N".
           88  FOUND                            VALUE "Y".
       01  EOF-SWITCH               PIC X       VALUE "N".
           88  EOF                              VALUE "Y".


       PROCEDURE DIVISION.
       MAIN-PROCEDURE.
           PERFORM READ-BANKS.
           PERFORM READ-TRANSACTIONS.
           DISPLAY "Calculating balances of " CUST-MAX " customers"
           PERFORM CALCULATE-BALANCE VARYING CUST-IX FROM 1 BY 1
                   UNTIL CUST-IX > CUST-MAX.
      *    Option to sort customers by balance exists as a sanity-check
           *>PERFORM BUBBLE-SORT-CUSTOMERS.
           *>PERFORM VARYING IX FROM 1 BY 1 UNTIL IX > 3
           *>    MOVE IX TO TOP-CUSTOMER(IX)
           *>END-PERFORM
      *    Quick pass over CUSTOMERS to find the highest balances
           *>PERFORM FIND-TOP-CUSTOMERS
           *>PERFORM DISPLAY-TOP-3-CUSTOMERS
           PERFORM GENERATE-MONTHLY-STATS
           PERFORM DISPLAY-MONTHLY-STATS
           DISPLAY "Generating store statistics"
           PERFORM GENERATE-STORE-STATS
           PERFORM FIND-TOP-STORES
           PERFORM DISPLAY-STORE-STATS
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
           MOVE "N" TO EOF-SWITCH
           PERFORM UNTIL EOF
           READ TRANSACTION-FILE
               AT END
                   MOVE "Y" TO EOF-SWITCH
               NOT AT END
                   *> Check if customer already exists
                   IF NOT TRANS-CPR IN TRANS-RECORD = CURRENT-CPR
                           AND NOT CUST-MAX = 10000
                       MOVE "N" TO INSTANCE-FOUND
                       IF CUST-MAX > 0
                       SET CUST-IX TO 1
                       SEARCH CUSTOMER VARYING CUST-IX
                       WHEN CUST-CPR(CUST-IX) = FUNCTION TRIM(
                               TRANS-CPR IN TRANS-RECORD)
                       PERFORM
                           MOVE TRANS-CPR IN TRANS-RECORD TO CURRENT-CPR
                           MOVE CUST-IX TO CURRENT-IX
                           MOVE "Y" TO INSTANCE-FOUND
                       END-PERFORM
                       END-IF
                       IF NOT FOUND
                           ADD 1 TO CUST-MAX
                           MOVE CUST-MAX TO CUST-IX
                       ELSE
                           SET CUST-IX TO CURRENT-IX
                       END-IF
                       MOVE TRANS-CPR IN TRANS-RECORD TO CURRENT-CPR
                       MOVE FUNCTION TRIM(CURRENT-CPR) TO CUST-CPR
                               IN CUSTOMER(CUST-IX)
                   END-IF
                   IF TRANS-COUNT(CUST-IX) < 100
                       ADD 1 TO TRANS-COUNT(CUST-IX)
                       MOVE TRANS-RECORD TO TRANSACTION(CUST-IX
                                               TRANS-COUNT(CUST-IX))
                   END-IF
           END-READ
           END-PERFORM
           CLOSE TRANSACTION-FILE
           DISPLAY "Read " CUST-MAX " customers."
           MOVE SPACES TO CURRENT-CPR
           EXIT.

       CONVERT-CURRENT-AMOUNT.
           IF CURRENT-CURRENCY = "DKK"
               CONTINUE
           ELSE
               IF CURRENT-CURRENCY = "USD"
                   MULTIPLY USD-RATE BY CURRENT-AMOUNT
               ELSE
                   IF CURRENT-CURRENCY = "EUR"
                       MULTIPLY EUR-RATE BY CURRENT-AMOUNT
                   END-IF
               END-IF
           END-IF
           EXIT.

       CALCULATE-BALANCE.
           PERFORM VARYING CURRENT-IX FROM 1 BY 1
                   UNTIL CURRENT-IX > TRANS-COUNT OF CUSTOMER(CUST-IX)
               INITIALIZE CURRENT-AMOUNT
               MOVE TRANS-CURRENCY OF TRANSACTION(CUST-IX, CURRENT-IX)
                       TO CURRENT-CURRENCY
               MOVE TRANS-AMOUNT OF TRANSACTION(CUST-IX, CURRENT-IX)
                       TO CURRENT-AMOUNT
               PERFORM CONVERT-CURRENT-AMOUNT
               ADD CURRENT-AMOUNT TO CUST-BALANCE(CUST-IX)
           END-PERFORM
           EXIT.

       FIND-TOP-CUSTOMERS.
           PERFORM VARYING CUST-IX FROM 1 BY 1 UNTIL CUST-IX > CUST-MAX
               MOVE "N" TO INSTANCE-FOUND
               PERFORM VARYING IX FROM 1 BY 1
                       UNTIL IX > 3 OR FOUND
                   EVALUATE TRUE
                       WHEN TOP-CUSTOMER(IX) =0
                           PERFORM
                           MOVE "Y" TO INSTANCE-FOUND
                           MOVE CUST-IX TO TOP-CUSTOMER(IX)
                           END-PERFORM
                       WHEN CUST-BALANCE(CUST-IX)
                               > CUST-BALANCE(TOP-CUSTOMER(IX))
                           PERFORM
                           MOVE "Y" TO INSTANCE-FOUND
                           IF IX < 3
                               MOVE TOP-CUSTOMER(IX)
                                   TO TOP-CUSTOMER(IX + 1)
                           END-IF
                           MOVE CUST-IX TO TOP-CUSTOMER(IX)
                           END-PERFORM
                       WHEN OTHER
                           CONTINUE
                   END-EVALUATE
               END-PERFORM
           END-PERFORM
           EXIT.

       BUBBLE-SORT-CUSTOMERS.
           DISPLAY "Sorting "CUST-MAX" customers, this may take a bit.."
           DISPLAY "Estimated time is 7 seconds per 1'000 customers"
           PERFORM VARYING CUST-IX FROM 1 BY 1 UNTIL CUST-IX > CUST-MAX
               PERFORM VARYING BUBBLE-IX FROM 1 BY 1
                       UNTIL BUBBLE-IX >= CUST-MAX - CUST-IX + 1
                   IF CUST-BALANCE OF CUSTOMER(BUBBLE-IX)
                           < CUST-BALANCE OF CUSTOMER(BUBBLE-IX + 1)
                       MOVE CUSTOMER(BUBBLE-IX) TO TEMP-CUSTOMER
                       MOVE CUSTOMER(BUBBLE-IX + 1)
                               TO CUSTOMER(BUBBLE-IX)
                       MOVE TEMP-CUSTOMER TO CUSTOMER(BUBBLE-IX + 1)
                   END-IF
               END-PERFORM
           END-PERFORM
           EXIT.

       DISPLAY-TOP-3-CUSTOMERS.
           PERFORM VARYING IX FROM 1 BY 1 UNTIL IX > 3
               INITIALIZE CURRENT-BALANCE
               MOVE CUST-BALANCE(TOP-CUSTOMER(IX))
                   TO CURRENT-BALANCE
               DISPLAY "Customer ID: " FUNCTION TRIM(TRANS-ACCT-ID OF
                       TRANSACTION(TOP-CUSTOMER(IX), 1))
                   "; Name: " FUNCTION TRIM(TRANS-NAME OF
                           TRANSACTION(TOP-CUSTOMER(IX), 1))
                   "; Balance: " FUNCTION TRIM(CURRENT-BALANCE) " DKK"
           END-PERFORM
           EXIT.

       BUBBLE-SORT-REPORTS.
           DISPLAY "Sorting " MAX-REPORTS " reports using BUBBLE SORT"
           PERFORM VARYING REPORT-IX FROM 1 BY 1
                   UNTIL REPORT-IX > MAX-REPORTS
               PERFORM VARYING BUBBLE-IX FROM 1 BY 1
                       UNTIL BUBBLE-IX >= MAX-REPORTS - REPORT-IX + 1
                   IF STAT-PERIOD(BUBBLE-IX)
                           > STAT-PERIOD(BUBBLE-IX + 1)
                       MOVE MONTHLY-STATS(BUBBLE-IX) TO TEMP-REPORT
                       MOVE MONTHLY-STATS(BUBBLE-IX + 1)
                               TO MONTHLY-STATS(BUBBLE-IX)
                       MOVE TEMP-REPORT TO MONTHLY-STATS(BUBBLE-IX + 1)
                   END-IF
               END-PERFORM
           END-PERFORM
           EXIT.

       GENERATE-MONTHLY-STATS.
      *    Iterate over all customers and all transactions,
      *    calculating the DKK value of each transaction
      *    and checking if the current period, eg. 2026-04, exists.
           *> Outer loop - customers:
           PERFORM VARYING CUST-IX FROM 1 BY 1 UNTIL CUST-IX > CUST-MAX
               *> Inner loop - transactions:
               PERFORM VARYING TRANS-IX FROM 1 BY 1
                       UNTIL TRANS-IX > TRANS-COUNT OF CUSTOMER(CUST-IX)
                   *> Convert amount to DKK
                   MOVE TRANS-CURRENCY OF TRANSACTION(CUST-IX, TRANS-IX)
                           TO CURRENT-CURRENCY
                   MOVE TRANS-AMOUNT OF TRANSACTION(CUST-IX, TRANS-IX)
                           TO CURRENT-AMOUNT
                   PERFORM CONVERT-CURRENT-AMOUNT
                   *> Check if current period exists, create new if not
                   MOVE "N" TO INSTANCE-FOUND
                   INITIALIZE CURRENT-IX
                   IF MAX-REPORTS > 0
                       SET REPORT-IX TO 1
                       SEARCH MONTHLY-STATS VARYING REPORT-IX
                               WHEN TRANS-TIMESTAMP OF TRANSACTION(
                                   CUST-IX, TRANS-IX)(1:7)
                               = STAT-PERIOD(REPORT-IX)
                           PERFORM
                               MOVE "Y" TO INSTANCE-FOUND
                               MOVE REPORT-IX TO CURRENT-IX
                           END-PERFORM
                       END-IF
                   IF NOT FOUND
                       ADD 1 TO MAX-REPORTS
                       MOVE MAX-REPORTS TO CURRENT-IX
                       MOVE TRANS-TIMESTAMP OF TRANSACTION(
                               CUST-IX, TRANS-IX)(1:7)
                           TO STAT-PERIOD(CURRENT-IX)
                   END-IF
                   IF CURRENT-AMOUNT < 0
                       ADD CURRENT-AMOUNT TO OUTBOUND-DKK(CURRENT-IX)
                   ELSE
                       ADD CURRENT-AMOUNT TO INBOUND-DKK(CURRENT-IX)
                   END-IF
                   EVALUATE TRANS-TYPE OF TRANSACTION(CUST-IX, TRANS-IX)
                       WHEN "Indbetaling    "
                           ADD 1 TO COUNT-INBOUND(CURRENT-IX)
                       WHEN "Udbetaling     "
                           ADD 1 TO COUNT-OUTBOUND(CURRENT-IX)
                       WHEN OTHER
                           ADD 1 TO COUNT-WITHDRAW(CURRENT-IX)
                   END-EVALUATE
               END-PERFORM
           END-PERFORM
      *    Now it's time to sort them all from earliest to latest
           PERFORM BUBBLE-SORT-REPORTS
           EXIT.

       DISPLAY-MONTHLY-STATS.
           DISPLAY "/---------|-----------------"
               "|------------------|------------------\"
           DISPLAY "| YYYY-MM |  Inbound (DKK)  "
               "|  Outbound (DKK)  | Most common type |"
           DISPLAY "|---------|-----------------"
               "|------------------|------------------|"
           PERFORM VARYING REPORT-IX FROM 1 BY 1
                   UNTIL REPORT-IX > MAX-REPORTS
               INITIALIZE INBOUND-PRETTY OUTBOUND-PRETTY
               MOVE INBOUND-DKK(REPORT-IX) TO INBOUND-PRETTY
               MOVE OUTBOUND-DKK(REPORT-IX) TO OUTBOUND-PRETTY
               INITIALIZE TEMP-TYPE
               EVALUATE TRUE
                   WHEN COUNT-INBOUND(REPORT-IX)
                           > COUNT-OUTBOUND(REPORT-IX)
                       AND COUNT-INBOUND(REPORT-IX)
                           > COUNT-WITHDRAW(REPORT-IX)
                       MOVE "Inbound" TO TEMP-TYPE
                   WHEN COUNT-OUTBOUND(REPORT-IX)
                           > COUNT-INBOUND(REPORT-IX)
                       AND COUNT-OUTBOUND(REPORT-IX)
                           > COUNT-WITHDRAW(REPORT-IX)
                       MOVE "Outbound" TO TEMP-TYPE
                   WHEN COUNT-WITHDRAW(REPORT-IX)
                           > COUNT-INBOUND(REPORT-IX)
                       AND COUNT-WITHDRAW(REPORT-IX)
                           > COUNT-OUTBOUND(REPORT-IX)
                       MOVE "Outbound" TO TEMP-TYPE
                   WHEN OTHER
                       MOVE "Multiple tied" TO TEMP-TYPE
               END-EVALUATE
               DISPLAY "| " STAT-PERIOD(REPORT-IX) " | "
                   INBOUND-PRETTY " | " OUTBOUND-PRETTY " |  "
                   TEMP-TYPE " |"
           END-PERFORM
           DISPLAY "\---------|-----------------"
               "|------------------|------------------/"
           EXIT.

       GENERATE-STORE-STATS.
           *> Outer loop - customers:
           PERFORM VARYING CUST-IX FROM 1 BY 1 UNTIL CUST-IX > CUST-MAX
               *> Inner loop - transactions:
               PERFORM VARYING TRANS-IX FROM 1 BY 1
                       UNTIL TRANS-IX > TRANS-COUNT OF CUSTOMER(CUST-IX)
                   *> Convert amount to DKK
                   MOVE TRANS-CURRENCY OF TRANSACTION(CUST-IX, TRANS-IX)
                           TO CURRENT-CURRENCY
                   MOVE TRANS-AMOUNT OF TRANSACTION(CUST-IX, TRANS-IX)
                           TO CURRENT-AMOUNT
                   PERFORM CONVERT-CURRENT-AMOUNT
                   *> Check if store exists, create new if not
                   MOVE "N" TO INSTANCE-FOUND
                   INITIALIZE CURRENT-IX
                   IF MAX-STORES > 0
                       SET STORE-IX TO 1
                       SEARCH STORE VARYING STORE-IX
                       WHEN STORE-NAME(STORE-IX) = TRANS-STORE
                               OF TRANSACTION(CUST-IX, TRANS-IX)
                       PERFORM
                           MOVE "Y" TO INSTANCE-FOUND
                           MOVE STORE-IX TO CURRENT-IX
                       END-PERFORM
                   END-IF
                   IF NOT FOUND
                       ADD 1 TO MAX-STORES
                       MOVE MAX-STORES TO CURRENT-IX
                       MOVE TRANS-STORE OF TRANSACTION(CUST-IX TRANS-IX)
                           TO STORE-NAME(CURRENT-IX)
                   END-IF
                   ADD 1 TO STORE-TX-COUNT(CURRENT-IX)
                   IF CURRENT-AMOUNT < 0
                       MULTIPLY -1 BY CURRENT-AMOUNT
                   END-IF
                   ADD CURRENT-AMOUNT TO TURNOVER(CURRENT-IX)
               END-PERFORM
           END-PERFORM.
           EXIT.

       DISPLAY-STORE-STATS.
           INITIALIZE CURRENT-IX INBOUND-PRETTY
           DISPLAY "|      Store Name      | Tx Count |"
           DISPLAY "|----------------------|----------|"
           PERFORM VARYING CURRENT-IX FROM 1 BY 1
                   UNTIL CURRENT-IX > MAX-STORES
               DISPLAY "| " STORE-NAME(CURRENT-IX) " | "
                   STORE-TX-COUNT(CURRENT-IX) " |"
           END-PERFORM
           DISPLAY "Top stores by turnover:"
           PERFORM VARYING IX FROM 1 BY 1 UNTIL IX > 5
               INITIALIZE INBOUND-PRETTY
               MOVE TURNOVER(TOP-STORE(IX)) TO INBOUND-PRETTY
               DISPLAY STORE-NAME(TOP-STORE(IX)) ": "
                   INBOUND-PRETTY " DKK"
           END-PERFORM
           EXIT.

       FIND-TOP-STORES.
           PERFORM VARYING STORE-IX FROM 1 BY 1
                   UNTIL STORE-IX > MAX-STORES
               MOVE "N" TO INSTANCE-FOUND
               PERFORM VARYING IX FROM 1 BY 1
                       UNTIL IX > 5 OR FOUND
               EVALUATE TRUE
                   WHEN TOP-STORE(IX) = 0
                       PERFORM
                       MOVE "Y" TO INSTANCE-FOUND
                       MOVE STORE-IX TO TOP-STORE(IX)
                       END-PERFORM
                   WHEN TURNOVER(TOP-STORE(IX)) < TURNOVER(STORE-IX)
                       PERFORM
                       MOVE "Y" TO INSTANCE-FOUND
                       IF IX < 5
                           MOVE TOP-STORE(IX) TO TOP-STORE(IX + 1)
                       END-IF
                       MOVE STORE-IX TO TOP-STORE(IX)
                       END-PERFORM
                   WHEN OTHER
                       CONTINUE
               END-EVALUATE
               END-PERFORM
           END-PERFORM
           EXIT.
