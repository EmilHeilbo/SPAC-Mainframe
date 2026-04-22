READIN*    Smart read-into function with lookups and max limits
           MOVE "N" TO EOF-SWITCH
           PERFORM UNTIL EOF
           READ :IN-FILE:
           AT END
           MOVE "Y" TO EOF-SWITCH
           NOT AT END
           *> Check if item already exists
           IF NOT :KEY-VAR: OF :IN-RECORD: = :CURRENT-KEY:
           AND NOT :OUTER-MAX: = :ABSOLUTE-MAX:
           MOVE "N" TO :MATCH-VAR:
           IF :OUTER-MAX: > 0
           SET :OUTER-IX: TO 1
           SEARCH :OUTER-TABLE: VARYING :OUTER-IX:
           WHEN :KEY-VAR: OF :OUTER-TABLE:(:OUTER-IX:, 1)
               = :KEY-VAR: OF :IN-RECORD:
           PERFORM
           MOVE :KEY-VAR: OF :IN-RECORD: TO :CURRENT-KEY:
           MOVE :OUTER-IX: TO CURRENT-IX
           MOVE "Y" TO :MATCH-VAR:
           END-PERFORM
           END-IF
           IF NOT :MATCH-88:
           ADD 1 TO :OUTER-MAX:
           MOVE :OUTER-MAX: TO :OUTER-IX:
           ELSE
           SET :OUTER-IX: TO CURRENT-IX
           END-IF
           MOVE :KEY-VAR: OF :IN-RECORD: TO :CURRENT-KEY:
           END-IF
           IF :INNER-COUNT:(:OUTER-IX:) < :INNER-MAX:
           ADD 1 TO :INNER-COUNT:(:OUTER-IX:)
           MOVE :IN-RECORD: TO :INNER-TABLE:(:OUTER-IX:,
           :INNER-COUNT:(:OUTER-IX:))
           ELSE
           DISPLAY "Skipping :DEST-TABLE: as index is at :OUTER-IX:"
           END-IF
           END-READ
           END-PERFORM.
