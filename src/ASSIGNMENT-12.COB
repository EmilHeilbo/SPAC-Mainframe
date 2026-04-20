       IDENTIFICATION DIVISION.
       PROGRAM-ID. ASSIGNMENT-12.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT SANCTIONS-FILE
               ASSIGN TO "data/SanctionList.txt"
               ORGANIZATION IS LINE SEQUENTIAL.
           SELECT CUSTOMERS-FILE
               ASSIGN TO "data/SanctionList.txt"
               ORGANIZATION IS LINE SEQUENTIAL.
           SELECT REPORT-FILE
               ASSIGN TO "data/SanktionsRapport.txt"
               ORGANIZATION IS LINE SEQUENTIAL.

       DATA DIVISION.
       FILE SECTION.
       FD  SANCTIONS-FILE.
       01  SANCTION-RECORD.
           COPY A12-SANC.

       FD  CUSTOMERS-FILE.
       01  CUSTOMER-RECORD.
           COPY A12-CUST.

       FD  REPORT-FILE.
       01  REPORT-LINE         PIC X(200).

       WORKING-STORAGE SECTION.
       01  SANCTIONS.
       05  SANC-COUNT          PIC 9(5)            VALUE ZEROES.
       05  SANCTION    OCCURS 1 TO 1000 TIMES
                       DEPENDING ON SANC-COUNT
                       INDEXED BY IX.
           COPY A12-SANC.

       01  CUSTOMERS.
       05  CUST-COUNT          PIC 9(5)            VALUE ZEROES.
       05  CUSTOMER    OCCURS 1 TO 1000 TIMES
                       DEPENDING ON CUST-COUNT
                       INDEXED BY IX.
           COPY A12-CUST.

       PROCEDURE DIVISION.
           STOP RUN.
