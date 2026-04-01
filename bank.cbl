       IDENTIFICATION DIVISION.
       PROGRAM-ID. BankSystem.
       AUTHOR. Bazal Khan.

      *> ---------------------------------------------------------------
      *> ENVIRONMENT DIVISION - Defines external files
      *> ---------------------------------------------------------------
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT ACCOUNT-FILE
               ASSIGN TO "accounts.dat"
               ORGANIZATION IS LINE SEQUENTIAL.

           SELECT TRANSACTION-FILE
               ASSIGN TO "transactions.dat"
               ORGANIZATION IS LINE SEQUENTIAL.

           SELECT REPORT-FILE
               ASSIGN TO "report.txt"
               ORGANIZATION IS LINE SEQUENTIAL.

           SELECT TEMP-FILE
               ASSIGN TO "accounts.tmp"
               ORGANIZATION IS LINE SEQUENTIAL.

      *> ---------------------------------------------------------------
      *> DATA DIVISION
      *> ---------------------------------------------------------------
       DATA DIVISION.
       FILE SECTION.

       FD ACCOUNT-FILE.
       01 ACCOUNT-RECORD.
           05 AR-ACCOUNT-NUM     PIC 9(6).
           05 AR-HOLDER-NAME     PIC X(30).
           05 AR-BALANCE         PIC 9(8)V99.
           05 AR-STATUS          PIC X(1).
               88 ACCOUNT-ACTIVE   VALUE 'A'.
               88 ACCOUNT-CLOSED   VALUE 'C'.
           05 AR-PIN             PIC 9(4).

       FD TRANSACTION-FILE.
       01 TRANSACTION-RECORD.
           05 TR-ACCOUNT-NUM     PIC 9(6).
           05 TR-TYPE            PIC X(1).
               88 TR-DEPOSIT       VALUE 'D'.
               88 TR-WITHDRAWAL    VALUE 'W'.
               88 TR-TRANSFER-OUT  VALUE 'T'.
               88 TR-TRANSFER-IN   VALUE 'R'.
           05 TR-AMOUNT          PIC 9(8)V99.
           05 TR-DATE            PIC X(10).

       FD REPORT-FILE.
       01 REPORT-LINE            PIC X(80).

       FD TEMP-FILE.
       01 TEMP-RECORD.
           05 TMP-ACCOUNT-NUM    PIC 9(6).
           05 TMP-HOLDER-NAME    PIC X(30).
           05 TMP-BALANCE        PIC 9(8)V99.
           05 TMP-STATUS         PIC X(1).
           05 TMP-PIN            PIC 9(4).

      *> ---------------------------------------------------------------
      *> WORKING-STORAGE SECTION
      *> ---------------------------------------------------------------
       WORKING-STORAGE SECTION.

       01 WS-CHOICE              PIC 9(2) VALUE 0.
       01 WS-SEARCH-NUM          PIC 9(6) VALUE 0.
       01 WS-DEST-NUM            PIC 9(6) VALUE 0.
       01 WS-FOUND               PIC X VALUE 'N'.
       01 WS-FOUND-DEST          PIC X VALUE 'N'.
       01 WS-NEW-NAME            PIC X(30).
       01 WS-NEW-BALANCE         PIC 9(8)V99 VALUE 0.
       01 WS-AMOUNT              PIC 9(8)V99 VALUE 0.
       01 WS-NEXT-ACCT-NUM       PIC 9(6) VALUE 100001.
       01 WS-EOF                 PIC X VALUE 'N'.
       01 WS-TRANS-TYPE          PIC X VALUE SPACES.
       01 WS-PIN-INPUT           PIC 9(4) VALUE 0.
       01 WS-PIN-CONFIRM         PIC 9(4) VALUE 0.
       01 WS-PIN-OK              PIC X VALUE 'N'.
       01 WS-MONTH-INPUT         PIC X(7) VALUE SPACES.
       01 WS-SRC-BALANCE         PIC 9(8)V99 VALUE 0.
       01 WS-SRC-NAME            PIC X(30).
       01 WS-DST-NAME            PIC X(30).
       01 WS-DISPLAY-BALANCE     PIC $$$,$$$,$$9.99.
       01 WS-DISPLAY-AMOUNT      PIC $$$,$$$,$$9.99.
       01 WS-DISPLAY-TOTAL-BAL   PIC $$$,$$$,$$$,$$9.99.
       01 WS-DATE                PIC X(10) VALUE "2026-03-31".
       01 WS-TOTAL-ACCOUNTS      PIC 9(6) VALUE 0.
       01 WS-TOTAL-BALANCE       PIC 9(12)V99 VALUE 0.
       01 WS-TOTAL-DEPOSITS      PIC 9(6) VALUE 0.
       01 WS-TOTAL-WITHDRAWALS   PIC 9(6) VALUE 0.
       01 WS-TOTAL-TRANSFERS     PIC 9(6) VALUE 0.
       01 WS-TRANS-COUNT         PIC 9(4) VALUE 0.
       01 WS-FILE-STATUS         PIC XX VALUE SPACES.
       01 WS-SEPARATOR-L         PIC X(60) VALUE
           "============================================================".
       01 WS-SEPARATOR-S         PIC X(60) VALUE
           "------------------------------------------------------------".

      *> ---------------------------------------------------------------
      *> PROCEDURE DIVISION
      *> ---------------------------------------------------------------
       PROCEDURE DIVISION.

      *> INIT-FILES: Create data files if they don't exist yet
       INIT-FILES.
           OPEN OUTPUT ACCOUNT-FILE
           CLOSE ACCOUNT-FILE
           OPEN EXTEND ACCOUNT-FILE
           CLOSE ACCOUNT-FILE

           OPEN OUTPUT TRANSACTION-FILE
           CLOSE TRANSACTION-FILE
           OPEN EXTEND TRANSACTION-FILE
           CLOSE TRANSACTION-FILE.

       MAIN-PARA.
           PERFORM INIT-FILES

           PERFORM UNTIL WS-CHOICE = 9
               DISPLAY " "
               DISPLAY WS-SEPARATOR-L
               DISPLAY "      FIRST NATIONAL BANK - ACCOUNT SYSTEM"
               DISPLAY WS-SEPARATOR-L
               DISPLAY "   1.  Create New Account"
               DISPLAY "   2.  Deposit Funds"
               DISPLAY "   3.  Withdraw Funds"
               DISPLAY "   4.  Check Balance"
               DISPLAY "   5.  Transfer Funds"
               DISPLAY "   6.  List All Accounts"
               DISPLAY "   7.  View Transaction History"
               DISPLAY "   8.  Generate Monthly Statement"
               DISPLAY "   9.  Exit"
               DISPLAY WS-SEPARATOR-L
               DISPLAY "   Enter your choice: " WITH NO ADVANCING
               ACCEPT WS-CHOICE

               EVALUATE WS-CHOICE
                   WHEN 1 PERFORM CREATE-ACCOUNT
                   WHEN 2 PERFORM DEPOSIT-FUNDS
                   WHEN 3 PERFORM WITHDRAW-FUNDS
                   WHEN 4 PERFORM CHECK-BALANCE
                   WHEN 5 PERFORM TRANSFER-FUNDS
                   WHEN 6 PERFORM LIST-ALL-ACCOUNTS
                   WHEN 7 PERFORM VIEW-TRANSACTION-HISTORY
                   WHEN 8 PERFORM MONTHLY-STATEMENT
                   WHEN 9 DISPLAY "   Goodbye! Have a great day."
                   WHEN OTHER
                       DISPLAY "   Invalid choice. Enter 1-9."
               END-EVALUATE
           END-PERFORM
           STOP RUN.

      *> CREATE-ACCOUNT: Creates account with PIN setup
       CREATE-ACCOUNT.
           DISPLAY " "
           DISPLAY "--- CREATE NEW ACCOUNT ---"
           DISPLAY "Enter account holder full name: "
               WITH NO ADVANCING
           ACCEPT WS-NEW-NAME
           DISPLAY "Enter opening deposit amount: "
               WITH NO ADVANCING
           ACCEPT WS-NEW-BALANCE

           IF WS-NEW-BALANCE < 0
               DISPLAY "ERROR: Opening balance cannot be negative."
               EXIT PARAGRAPH
           END-IF

           DISPLAY "Set a 4-digit PIN : " WITH NO ADVANCING
           ACCEPT WS-PIN-INPUT
           DISPLAY "Confirm your PIN  : " WITH NO ADVANCING
           ACCEPT WS-PIN-CONFIRM

           IF WS-PIN-INPUT NOT = WS-PIN-CONFIRM
               DISPLAY "ERROR: PINs do not match. Account not created."
               EXIT PARAGRAPH
           END-IF

           MOVE WS-NEXT-ACCT-NUM  TO AR-ACCOUNT-NUM
           MOVE WS-NEW-NAME       TO AR-HOLDER-NAME
           MOVE WS-NEW-BALANCE    TO AR-BALANCE
           MOVE 'A'               TO AR-STATUS
           MOVE WS-PIN-INPUT      TO AR-PIN

           OPEN EXTEND ACCOUNT-FILE
           WRITE ACCOUNT-RECORD
           CLOSE ACCOUNT-FILE

           MOVE WS-NEXT-ACCT-NUM  TO TR-ACCOUNT-NUM
           MOVE 'D'               TO TR-TYPE
           MOVE WS-NEW-BALANCE    TO TR-AMOUNT
           MOVE WS-DATE           TO TR-DATE
           OPEN EXTEND TRANSACTION-FILE
           WRITE TRANSACTION-RECORD
           CLOSE TRANSACTION-FILE

           MOVE WS-NEW-BALANCE TO WS-DISPLAY-BALANCE
           DISPLAY " "
           DISPLAY "Account created successfully!"
           DISPLAY "Account Number : " WS-NEXT-ACCT-NUM
           DISPLAY "Account Holder : " WS-NEW-NAME
           DISPLAY "Opening Balance: " WS-DISPLAY-BALANCE
           DISPLAY "PIN protected  : YES"

           ADD 1 TO WS-NEXT-ACCT-NUM.

      *> VERIFY-PIN: Prompts for PIN, sets WS-PIN-OK
       VERIFY-PIN.
           DISPLAY "Enter PIN for account " AR-ACCOUNT-NUM ": "
               WITH NO ADVANCING
           ACCEPT WS-PIN-INPUT
           IF WS-PIN-INPUT = AR-PIN
               MOVE 'Y' TO WS-PIN-OK
           ELSE
               MOVE 'N' TO WS-PIN-OK
               DISPLAY "ERROR: Incorrect PIN."
           END-IF.

      *> DEPOSIT-FUNDS
       DEPOSIT-FUNDS.
           DISPLAY " "
           DISPLAY "--- DEPOSIT FUNDS ---"
           DISPLAY "Enter account number: " WITH NO ADVANCING
           ACCEPT WS-SEARCH-NUM
           DISPLAY "Enter deposit amount: " WITH NO ADVANCING
           ACCEPT WS-AMOUNT

           IF WS-AMOUNT <= 0
               DISPLAY "ERROR: Amount must be positive."
               EXIT PARAGRAPH
           END-IF

           MOVE 'D' TO WS-TRANS-TYPE
           PERFORM UPDATE-BALANCE.

      *> WITHDRAW-FUNDS
       WITHDRAW-FUNDS.
           DISPLAY " "
           DISPLAY "--- WITHDRAW FUNDS ---"
           DISPLAY "Enter account number: " WITH NO ADVANCING
           ACCEPT WS-SEARCH-NUM
           DISPLAY "Enter withdrawal amount: " WITH NO ADVANCING
           ACCEPT WS-AMOUNT

           IF WS-AMOUNT <= 0
               DISPLAY "ERROR: Amount must be positive."
               EXIT PARAGRAPH
           END-IF

           MOVE 'W' TO WS-TRANS-TYPE
           PERFORM UPDATE-BALANCE.

      *> UPDATE-BALANCE: Rewrite file with updated balance, PIN checked
       UPDATE-BALANCE.
           MOVE 'N' TO WS-FOUND
           MOVE 'N' TO WS-EOF

           OPEN INPUT ACCOUNT-FILE
           OPEN OUTPUT TEMP-FILE

           PERFORM UNTIL WS-EOF = 'Y'
               READ ACCOUNT-FILE INTO ACCOUNT-RECORD
                   AT END
                       MOVE 'Y' TO WS-EOF
                   NOT AT END
                       IF AR-ACCOUNT-NUM = WS-SEARCH-NUM
                           MOVE 'Y' TO WS-FOUND
                           IF ACCOUNT-CLOSED
                               DISPLAY "ERROR: Account is closed."
                           ELSE
                               PERFORM VERIFY-PIN
                               IF WS-PIN-OK = 'Y'
                                   IF WS-TRANS-TYPE = 'D'
                                       ADD WS-AMOUNT TO AR-BALANCE
                                       MOVE AR-BALANCE
                                           TO WS-DISPLAY-BALANCE
                                       DISPLAY "Deposit successful!"
                                       DISPLAY "New Balance: "
                                           WS-DISPLAY-BALANCE
                                   ELSE
                                       IF WS-AMOUNT > AR-BALANCE
                                           DISPLAY
                                           "ERROR: Insufficient funds"
                                       ELSE
                                           SUBTRACT WS-AMOUNT
                                               FROM AR-BALANCE
                                           MOVE AR-BALANCE
                                               TO WS-DISPLAY-BALANCE
                                           DISPLAY
                                           "Withdrawal successful!"
                                           DISPLAY "New Balance: "
                                               WS-DISPLAY-BALANCE
                                       END-IF
                                   END-IF
                                   MOVE AR-ACCOUNT-NUM
                                       TO TR-ACCOUNT-NUM
                                   MOVE WS-TRANS-TYPE TO TR-TYPE
                                   MOVE WS-AMOUNT     TO TR-AMOUNT
                                   MOVE WS-DATE       TO TR-DATE
                                   OPEN EXTEND TRANSACTION-FILE
                                   WRITE TRANSACTION-RECORD
                                   CLOSE TRANSACTION-FILE
                               END-IF
                           END-IF
                       END-IF
                       MOVE AR-ACCOUNT-NUM TO TMP-ACCOUNT-NUM
                       MOVE AR-HOLDER-NAME TO TMP-HOLDER-NAME
                       MOVE AR-BALANCE     TO TMP-BALANCE
                       MOVE AR-STATUS      TO TMP-STATUS
                       MOVE AR-PIN         TO TMP-PIN
                       WRITE TEMP-RECORD
               END-READ
           END-PERFORM

           CLOSE ACCOUNT-FILE
           CLOSE TEMP-FILE

           MOVE 'N' TO WS-EOF
           OPEN INPUT TEMP-FILE
           OPEN OUTPUT ACCOUNT-FILE

           PERFORM UNTIL WS-EOF = 'Y'
               READ TEMP-FILE INTO TEMP-RECORD
                   AT END MOVE 'Y' TO WS-EOF
                   NOT AT END
                       MOVE TMP-ACCOUNT-NUM TO AR-ACCOUNT-NUM
                       MOVE TMP-HOLDER-NAME TO AR-HOLDER-NAME
                       MOVE TMP-BALANCE     TO AR-BALANCE
                       MOVE TMP-STATUS      TO AR-STATUS
                       MOVE TMP-PIN         TO AR-PIN
                       WRITE ACCOUNT-RECORD
               END-READ
           END-PERFORM

           CLOSE TEMP-FILE
           CLOSE ACCOUNT-FILE

           IF WS-FOUND = 'N'
               DISPLAY "ERROR: Account number not found."
           END-IF.

      *> CHECK-BALANCE: PIN protected
       CHECK-BALANCE.
           DISPLAY " "
           DISPLAY "--- CHECK BALANCE ---"
           DISPLAY "Enter account number: " WITH NO ADVANCING
           ACCEPT WS-SEARCH-NUM

           MOVE 'N' TO WS-FOUND
           MOVE 'N' TO WS-EOF

           OPEN INPUT ACCOUNT-FILE
           PERFORM UNTIL WS-EOF = 'Y'
               READ ACCOUNT-FILE INTO ACCOUNT-RECORD
                   AT END MOVE 'Y' TO WS-EOF
                   NOT AT END
                       IF AR-ACCOUNT-NUM = WS-SEARCH-NUM
                           MOVE 'Y' TO WS-FOUND
                           PERFORM VERIFY-PIN
                           IF WS-PIN-OK = 'Y'
                               MOVE AR-BALANCE TO WS-DISPLAY-BALANCE
                               DISPLAY " "
                               DISPLAY WS-SEPARATOR-S
                               DISPLAY "Account Number : "
                                   AR-ACCOUNT-NUM
                               DISPLAY "Account Holder : "
                                   AR-HOLDER-NAME
                               DISPLAY "Balance        : "
                                   WS-DISPLAY-BALANCE
                               IF ACCOUNT-CLOSED
                                   DISPLAY "Status         : CLOSED"
                               ELSE
                                   DISPLAY "Status         : ACTIVE"
                               END-IF
                               DISPLAY WS-SEPARATOR-S
                           END-IF
                           MOVE 'Y' TO WS-EOF
                       END-IF
               END-READ
           END-PERFORM
           CLOSE ACCOUNT-FILE

           IF WS-FOUND = 'N'
               DISPLAY "ERROR: Account not found."
           END-IF.

      *> TRANSFER-FUNDS: PIN-protected transfer between two accounts
       TRANSFER-FUNDS.
           DISPLAY " "
           DISPLAY "--- TRANSFER FUNDS ---"
           DISPLAY "Enter SOURCE account number : " WITH NO ADVANCING
           ACCEPT WS-SEARCH-NUM
           DISPLAY "Enter DESTINATION account   : " WITH NO ADVANCING
           ACCEPT WS-DEST-NUM
           DISPLAY "Enter transfer amount       : " WITH NO ADVANCING
           ACCEPT WS-AMOUNT

           IF WS-AMOUNT <= 0
               DISPLAY "ERROR: Amount must be positive."
               EXIT PARAGRAPH
           END-IF

           IF WS-SEARCH-NUM = WS-DEST-NUM
               DISPLAY "ERROR: Source and destination cannot match."
               EXIT PARAGRAPH
           END-IF

           MOVE 'N' TO WS-FOUND
           MOVE 'N' TO WS-FOUND-DEST
           MOVE 'N' TO WS-EOF
           MOVE 'N' TO WS-PIN-OK

           OPEN INPUT ACCOUNT-FILE
           PERFORM UNTIL WS-EOF = 'Y'
               READ ACCOUNT-FILE INTO ACCOUNT-RECORD
                   AT END MOVE 'Y' TO WS-EOF
                   NOT AT END
                       IF AR-ACCOUNT-NUM = WS-SEARCH-NUM
                           MOVE 'Y' TO WS-FOUND
                           MOVE AR-BALANCE     TO WS-SRC-BALANCE
                           MOVE AR-HOLDER-NAME TO WS-SRC-NAME
                           PERFORM VERIFY-PIN
                       END-IF
                       IF AR-ACCOUNT-NUM = WS-DEST-NUM
                           MOVE 'Y' TO WS-FOUND-DEST
                           MOVE AR-HOLDER-NAME TO WS-DST-NAME
                       END-IF
               END-READ
           END-PERFORM
           CLOSE ACCOUNT-FILE

           IF WS-FOUND = 'N'
               DISPLAY "ERROR: Source account not found."
               EXIT PARAGRAPH
           END-IF
           IF WS-FOUND-DEST = 'N'
               DISPLAY "ERROR: Destination account not found."
               EXIT PARAGRAPH
           END-IF
           IF WS-PIN-OK = 'N'
               EXIT PARAGRAPH
           END-IF
           IF WS-AMOUNT > WS-SRC-BALANCE
               DISPLAY "ERROR: Insufficient funds in source account."
               EXIT PARAGRAPH
           END-IF

           MOVE 'N' TO WS-EOF
           OPEN INPUT ACCOUNT-FILE
           OPEN OUTPUT TEMP-FILE

           PERFORM UNTIL WS-EOF = 'Y'
               READ ACCOUNT-FILE INTO ACCOUNT-RECORD
                   AT END MOVE 'Y' TO WS-EOF
                   NOT AT END
                       IF AR-ACCOUNT-NUM = WS-SEARCH-NUM
                           SUBTRACT WS-AMOUNT FROM AR-BALANCE
                       END-IF
                       IF AR-ACCOUNT-NUM = WS-DEST-NUM
                           ADD WS-AMOUNT TO AR-BALANCE
                       END-IF
                       MOVE AR-ACCOUNT-NUM TO TMP-ACCOUNT-NUM
                       MOVE AR-HOLDER-NAME TO TMP-HOLDER-NAME
                       MOVE AR-BALANCE     TO TMP-BALANCE
                       MOVE AR-STATUS      TO TMP-STATUS
                       MOVE AR-PIN         TO TMP-PIN
                       WRITE TEMP-RECORD
               END-READ
           END-PERFORM
           CLOSE ACCOUNT-FILE
           CLOSE TEMP-FILE

           MOVE 'N' TO WS-EOF
           OPEN INPUT TEMP-FILE
           OPEN OUTPUT ACCOUNT-FILE
           PERFORM UNTIL WS-EOF = 'Y'
               READ TEMP-FILE INTO TEMP-RECORD
                   AT END MOVE 'Y' TO WS-EOF
                   NOT AT END
                       MOVE TMP-ACCOUNT-NUM TO AR-ACCOUNT-NUM
                       MOVE TMP-HOLDER-NAME TO AR-HOLDER-NAME
                       MOVE TMP-BALANCE     TO AR-BALANCE
                       MOVE TMP-STATUS      TO AR-STATUS
                       MOVE TMP-PIN         TO AR-PIN
                       WRITE ACCOUNT-RECORD
               END-READ
           END-PERFORM
           CLOSE TEMP-FILE
           CLOSE ACCOUNT-FILE

           MOVE WS-SEARCH-NUM TO TR-ACCOUNT-NUM
           MOVE 'T'           TO TR-TYPE
           MOVE WS-AMOUNT     TO TR-AMOUNT
           MOVE WS-DATE       TO TR-DATE
           OPEN EXTEND TRANSACTION-FILE
           WRITE TRANSACTION-RECORD
           CLOSE TRANSACTION-FILE

           MOVE WS-DEST-NUM   TO TR-ACCOUNT-NUM
           MOVE 'R'           TO TR-TYPE
           MOVE WS-AMOUNT     TO TR-AMOUNT
           MOVE WS-DATE       TO TR-DATE
           OPEN EXTEND TRANSACTION-FILE
           WRITE TRANSACTION-RECORD
           CLOSE TRANSACTION-FILE

           MOVE WS-AMOUNT TO WS-DISPLAY-AMOUNT
           DISPLAY " "
           DISPLAY "Transfer successful!"
           DISPLAY "From  : " WS-SRC-NAME " (" WS-SEARCH-NUM ")"
           DISPLAY "To    : " WS-DST-NAME " (" WS-DEST-NUM ")"
           DISPLAY "Amount: " WS-DISPLAY-AMOUNT.

      *> LIST-ALL-ACCOUNTS: Formatted table of every account
       LIST-ALL-ACCOUNTS.
           DISPLAY " "
           DISPLAY WS-SEPARATOR-L
           DISPLAY "   ALL ACCOUNTS"
           DISPLAY WS-SEPARATOR-L
           DISPLAY "   ACCT    NAME                            BALANCE"
           DISPLAY "           STATUS"
           DISPLAY WS-SEPARATOR-S

           MOVE 0   TO WS-TOTAL-ACCOUNTS
           MOVE 0   TO WS-TOTAL-BALANCE
           MOVE 'N' TO WS-EOF

           OPEN INPUT ACCOUNT-FILE
           PERFORM UNTIL WS-EOF = 'Y'
               READ ACCOUNT-FILE INTO ACCOUNT-RECORD
                   AT END MOVE 'Y' TO WS-EOF
                   NOT AT END
                       MOVE AR-BALANCE TO WS-DISPLAY-BALANCE
                       IF ACCOUNT-ACTIVE
                           DISPLAY "   " AR-ACCOUNT-NUM "  "
                               AR-HOLDER-NAME "  "
                               WS-DISPLAY-BALANCE "  ACTIVE"
                           ADD 1          TO WS-TOTAL-ACCOUNTS
                           ADD AR-BALANCE TO WS-TOTAL-BALANCE
                       ELSE
                           DISPLAY "   " AR-ACCOUNT-NUM "  "
                               AR-HOLDER-NAME "  "
                               WS-DISPLAY-BALANCE "  CLOSED"
                       END-IF
               END-READ
           END-PERFORM
           CLOSE ACCOUNT-FILE

           MOVE WS-TOTAL-BALANCE TO WS-DISPLAY-TOTAL-BAL
           DISPLAY WS-SEPARATOR-S
           DISPLAY "   Active Accounts   : " WS-TOTAL-ACCOUNTS
           DISPLAY "   Total on Deposit  : " WS-DISPLAY-TOTAL-BAL
           DISPLAY WS-SEPARATOR-L.

      *> VIEW-TRANSACTION-HISTORY
       VIEW-TRANSACTION-HISTORY.
           DISPLAY " "
           DISPLAY "--- TRANSACTION HISTORY ---"
           DISPLAY "Enter account number: " WITH NO ADVANCING
           ACCEPT WS-SEARCH-NUM

           MOVE 0   TO WS-TRANS-COUNT
           MOVE 'N' TO WS-EOF

           DISPLAY " "
           DISPLAY WS-SEPARATOR-L
           DISPLAY "   HISTORY FOR ACCOUNT: " WS-SEARCH-NUM
           DISPLAY WS-SEPARATOR-L
           DISPLAY "   TYPE             AMOUNT           DATE"
           DISPLAY WS-SEPARATOR-S

           OPEN INPUT TRANSACTION-FILE
           PERFORM UNTIL WS-EOF = 'Y'
               READ TRANSACTION-FILE INTO TRANSACTION-RECORD
                   AT END MOVE 'Y' TO WS-EOF
                   NOT AT END
                       IF TR-ACCOUNT-NUM = WS-SEARCH-NUM
                           ADD 1 TO WS-TRANS-COUNT
                           MOVE TR-AMOUNT TO WS-DISPLAY-AMOUNT
                           EVALUATE TRUE
                               WHEN TR-DEPOSIT
                                   DISPLAY "   DEPOSIT          "
                                       WS-DISPLAY-AMOUNT
                                       "   " TR-DATE
                               WHEN TR-WITHDRAWAL
                                   DISPLAY "   WITHDRAWAL       "
                                       WS-DISPLAY-AMOUNT
                                       "   " TR-DATE
                               WHEN TR-TRANSFER-OUT
                                   DISPLAY "   TRANSFER OUT     "
                                       WS-DISPLAY-AMOUNT
                                       "   " TR-DATE
                               WHEN TR-TRANSFER-IN
                                   DISPLAY "   TRANSFER IN      "
                                       WS-DISPLAY-AMOUNT
                                       "   " TR-DATE
                           END-EVALUATE
                       END-IF
               END-READ
           END-PERFORM
           CLOSE TRANSACTION-FILE

           DISPLAY WS-SEPARATOR-S
           IF WS-TRANS-COUNT = 0
               DISPLAY "   No transactions found for this account."
           ELSE
               DISPLAY "   Total transactions: " WS-TRANS-COUNT
           END-IF
           DISPLAY WS-SEPARATOR-L.

      *> MONTHLY-STATEMENT: Filtered statement written to report.txt
       MONTHLY-STATEMENT.
           DISPLAY " "
           DISPLAY "--- MONTHLY STATEMENT ---"
           DISPLAY "Enter account number   : " WITH NO ADVANCING
           ACCEPT WS-SEARCH-NUM
           DISPLAY "Enter month (YYYY-MM)  : " WITH NO ADVANCING
           ACCEPT WS-MONTH-INPUT

           MOVE 'N' TO WS-FOUND
           MOVE 'N' TO WS-EOF

           OPEN INPUT ACCOUNT-FILE
           PERFORM UNTIL WS-EOF = 'Y'
               READ ACCOUNT-FILE INTO ACCOUNT-RECORD
                   AT END MOVE 'Y' TO WS-EOF
                   NOT AT END
                       IF AR-ACCOUNT-NUM = WS-SEARCH-NUM
                           MOVE 'Y' TO WS-FOUND
                           MOVE 'Y' TO WS-EOF
                       END-IF
               END-READ
           END-PERFORM
           CLOSE ACCOUNT-FILE

           IF WS-FOUND = 'N'
               DISPLAY "ERROR: Account not found."
               EXIT PARAGRAPH
           END-IF

           OPEN OUTPUT REPORT-FILE

           MOVE WS-SEPARATOR-L TO REPORT-LINE
           WRITE REPORT-LINE
           MOVE "   FIRST NATIONAL BANK - MONTHLY STATEMENT"
               TO REPORT-LINE
           WRITE REPORT-LINE
           STRING "   Account : " WS-SEARCH-NUM
               DELIMITED SIZE INTO REPORT-LINE
           WRITE REPORT-LINE
           STRING "   Name    : " AR-HOLDER-NAME
               DELIMITED SIZE INTO REPORT-LINE
           WRITE REPORT-LINE
           STRING "   Period  : " WS-MONTH-INPUT
               DELIMITED SIZE INTO REPORT-LINE
           WRITE REPORT-LINE
           MOVE WS-SEPARATOR-L TO REPORT-LINE
           WRITE REPORT-LINE
           MOVE "   TYPE             AMOUNT           DATE"
               TO REPORT-LINE
           WRITE REPORT-LINE
           MOVE WS-SEPARATOR-S TO REPORT-LINE
           WRITE REPORT-LINE

           MOVE 0   TO WS-TRANS-COUNT
           MOVE 0   TO WS-TOTAL-DEPOSITS
           MOVE 0   TO WS-TOTAL-WITHDRAWALS
           MOVE 0   TO WS-TOTAL-TRANSFERS
           MOVE 'N' TO WS-EOF

           OPEN INPUT TRANSACTION-FILE
           PERFORM UNTIL WS-EOF = 'Y'
               READ TRANSACTION-FILE INTO TRANSACTION-RECORD
                   AT END MOVE 'Y' TO WS-EOF
                   NOT AT END
                       IF TR-ACCOUNT-NUM = WS-SEARCH-NUM AND
                          TR-DATE(1:7) = WS-MONTH-INPUT
                           ADD 1 TO WS-TRANS-COUNT
                           MOVE TR-AMOUNT TO WS-DISPLAY-AMOUNT
                           EVALUATE TRUE
                               WHEN TR-DEPOSIT
                                   STRING "   DEPOSIT          "
                                       WS-DISPLAY-AMOUNT
                                       "   " TR-DATE
                                       DELIMITED SIZE
                                       INTO REPORT-LINE
                                   ADD 1 TO WS-TOTAL-DEPOSITS
                               WHEN TR-WITHDRAWAL
                                   STRING "   WITHDRAWAL       "
                                       WS-DISPLAY-AMOUNT
                                       "   " TR-DATE
                                       DELIMITED SIZE
                                       INTO REPORT-LINE
                                   ADD 1 TO WS-TOTAL-WITHDRAWALS
                               WHEN TR-TRANSFER-OUT
                                   STRING "   TRANSFER OUT     "
                                       WS-DISPLAY-AMOUNT
                                       "   " TR-DATE
                                       DELIMITED SIZE
                                       INTO REPORT-LINE
                                   ADD 1 TO WS-TOTAL-TRANSFERS
                               WHEN TR-TRANSFER-IN
                                   STRING "   TRANSFER IN      "
                                       WS-DISPLAY-AMOUNT
                                       "   " TR-DATE
                                       DELIMITED SIZE
                                       INTO REPORT-LINE
                                   ADD 1 TO WS-TOTAL-TRANSFERS
                           END-EVALUATE
                           WRITE REPORT-LINE
                       END-IF
               END-READ
           END-PERFORM
           CLOSE TRANSACTION-FILE

           MOVE WS-SEPARATOR-S TO REPORT-LINE
           WRITE REPORT-LINE
           STRING "   Deposits         : " WS-TOTAL-DEPOSITS
               DELIMITED SIZE INTO REPORT-LINE
           WRITE REPORT-LINE
           STRING "   Withdrawals      : " WS-TOTAL-WITHDRAWALS
               DELIMITED SIZE INTO REPORT-LINE
           WRITE REPORT-LINE
           STRING "   Transfers        : " WS-TOTAL-TRANSFERS
               DELIMITED SIZE INTO REPORT-LINE
           WRITE REPORT-LINE
           STRING "   Total Trans      : " WS-TRANS-COUNT
               DELIMITED SIZE INTO REPORT-LINE
           WRITE REPORT-LINE
           MOVE AR-BALANCE TO WS-DISPLAY-BALANCE
           STRING "   Closing Balance  : " WS-DISPLAY-BALANCE
               DELIMITED SIZE INTO REPORT-LINE
           WRITE REPORT-LINE
           MOVE WS-SEPARATOR-L TO REPORT-LINE
           WRITE REPORT-LINE

           CLOSE REPORT-FILE

           DISPLAY "Statement generated -> report.txt"
           DISPLAY "Transactions found : " WS-TRANS-COUNT.
