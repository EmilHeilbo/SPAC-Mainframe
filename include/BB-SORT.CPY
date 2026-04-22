BUBBLE*    Generic Bubble-sort implementation
           PERFORM VARYING :IX-OUTER: FROM 1 BY 1
               UNTIL :IX-OUTER: > :TABLE-MAX:
           PERFORM VARYING :IX-INNER: FROM 1 BY 1
           UNTIL :IX-INNER: >= :TABLE-MAX: - :IX-OUTER: + 1
           IF (:SORT-FIELD: OF :TABLE-NAME:(:IX-INNER:)
                   < :SORT-FIELD: OF :TABLE-NAME:(:IX-INNER: + 1))
           MOVE :TABLE-NAME:(:IX-INNER:) TO TEMP-ENTRY
           MOVE :TABLE-NAME:(:IX-INNER: + 1) TO :TABLE-NAME:(:IX-INNER:)
           MOVE TEMP-ENTRY TO :TABLE-NAME:(:IX-INNER: + 1)
           END-IF
           END-PERFORM
           END-PERFORM.
